;;;; Bridge between Mesa's WASI virgl winsys and Mezzano's virtio-gpu driver.
;;;;
;;;; Mesa sees a single DRM render node.  Every DRM ioctl is serialized to this
;;;; package as a small integer protocol and implemented directly on top of the
;;;; virtio-gpu supervisor API.  Guest resource memory lives in DMA buffers;
;;;; the wasm side maps a shadow copy of each resource in its linear memory and
;;;; the explicit transfer ioctls synchronize the two.

(defpackage :mezzano-virgl
  (:use :cl :wasm2cl)
  (:local-nicknames (:gpu :mezzano.supervisor.virtio-gpu)
                    (:sup :mezzano.supervisor)
                    (:ext :mezzano.extensions)
                    (:sys.int :mezzano.internals)
                    (:virgl :mezzano.gui.virgl))
  (:export #:|ioctl|
           #:|register_map|
           #:|unregister_map|
           #:|close_buffer|
           #:reset-wasm-bridge
           #:*last-error*
           #:*debug-output*))

(in-package :mezzano-virgl)

(defconstant +eio+ 5)
(defconstant +enomem+ 12)
(defconstant +einval+ 22)
(defconstant +enotsup+ 95)

(defconstant +virgl-wasm-context+ 2
  "Dedicated virtio-gpu context ID for Mesa WASI, isolated from virgl context 1.")

(defparameter *debug-output* nil)
(defparameter *trace* nil)
(defvar *last-error* nil)
(defvar *wasm-context-virgl* nil)
(defvar *execbuffer-scratch* nil)

(defun bridge-error (control &rest args)
  (let ((message (apply #'format nil control args)))
    (setf *last-error* message)
    (when *debug-output*
      (ignore-errors (format *standard-output* "~&mezzano-virgl: ~A~%" message)))
    nil))

(defstruct (bridge-resource (:constructor make-bridge-resource))
  id
  size
  (dma-buffer nil)
  (dma-array nil)
  (memory nil)
  (context nil)
  (wasm-ptr nil)
  (wasm-size 0)
  (mapped-p nil))

(defvar *resources* (make-hash-table))
(defvar *remapped-depth-attachments* (make-hash-table))

(defun bridge-virgl ()
  (virgl:get-virgl))

(defun ensure-wasm-context (virgl)
  "Ensure the dedicated WASI virtio-gpu context exists on VIRGL.
Caller must hold (virgl::virgl-lock virgl)."
  (unless (eq *wasm-context-virgl* virgl)
    ;; Drop any stale resources tracked from a previous virgl/boot instance.
    (when (plusp (hash-table-count *resources*))
      (maphash (lambda (id resource)
                 (declare (ignore id))
                 (let ((dma (bridge-resource-dma-buffer resource)))
                   (when dma
                     (ignore-errors (sup:release-dma-buffer dma)))))
               *resources*)
      (clrhash *resources*))
    (clrhash *remapped-depth-attachments*)
    (let ((gpu (virgl::virgl-gpu virgl)))
      (ignore-errors
       (gpu:virtio-gpu-ctx-destroy gpu :context +virgl-wasm-context+))
      (multiple-value-bind (successp error)
          (gpu:virtio-gpu-ctx-create gpu "mesa wasi context"
                                     :context +virgl-wasm-context+)
        (unless successp
          (bridge-error "ctx-create ~D failed: ~D" +virgl-wasm-context+ error)
          (error "Unable to create Mesa WASI virgl context ~D: ~D"
                 +virgl-wasm-context+ error)))
      (setf *wasm-context-virgl* virgl)))
  t)

(defun reset-wasm-bridge ()
  "Destroy and recreate the dedicated WASI virtio-gpu context and release tracked resources."
  (let ((virgl (bridge-virgl)))
    (sup:with-mutex ((virgl::virgl-lock virgl))
      (let ((gpu (virgl::virgl-gpu virgl))
            (resources (loop for res being the hash-values of *resources*
                             collect res)))
        (dolist (resource resources)
          (destroy-resource virgl resource))
        (clrhash *resources*)
        (clrhash *remapped-depth-attachments*)
        (ignore-errors
         (gpu:virtio-gpu-ctx-destroy gpu :context +virgl-wasm-context+))
        (setf *wasm-context-virgl* nil)
        (ensure-wasm-context virgl))))
  t)

(defun resource-by-handle (handle)
  (gethash handle *resources*))

(defun convert-depth-layout (bytes start count to-host-p)
  ;; Guest bytes are Z0 Z1 Z2 S, host bytes are S Z0 Z1 Z2.
  (loop for i from start below (+ start count -3) by 4
        do (if to-host-p
               (rotatef (aref bytes (+ i 3)) (aref bytes (+ i 2))
                        (aref bytes (+ i 1)) (aref bytes i))
               (rotatef (aref bytes i) (aref bytes (+ i 1))
                        (aref bytes (+ i 2)) (aref bytes (+ i 3))))))

#+(and mezzano x86-64)
(sys.int::define-lap-function %copy-ub8-to-raw-addr ((src src-offset dst-addr count))
  "GC-safe SSE2 copy of COUNT bytes from simple-ub8 vector SRC at SRC-OFFSET to wired/DMA DST-ADDR."
  (:gc :no-frame :layout #*0)
  (mezzano.lap.x86:mov64 :rcx :r11)
  (mezzano.lap.x86:sar64 :rcx #.sys.int::+n-fixnum-bits+)
  (mezzano.lap.x86:test64 :rcx :rcx)
  (mezzano.lap.x86:jle done)
  (mezzano.lap.x86:mov64 :rsi :r9)
  (mezzano.lap.x86:sar64 :rsi #.sys.int::+n-fixnum-bits+)
  (mezzano.lap.x86:mov64 :rdi :r10)
  (mezzano.lap.x86:sar64 :rdi #.sys.int::+n-fixnum-bits+)
 copy16
  (mezzano.lap.x86:cmp64 :rcx 16)
  (mezzano.lap.x86:jb copy4)
  (mezzano.lap.x86:movdqu :xmm0 (:object :r8 0 :rsi 1))
  (mezzano.lap.x86:movdqu (:rdi) :xmm0)
  (mezzano.lap.x86:add64 :rsi 16)
  (mezzano.lap.x86:add64 :rdi 16)
  (mezzano.lap.x86:sub64 :rcx 16)
  (mezzano.lap.x86:jmp copy16)
 copy4
  (mezzano.lap.x86:cmp64 :rcx 4)
  (mezzano.lap.x86:jb copy1)
  (mezzano.lap.x86:mov32 :eax (:object :r8 0 :rsi 1))
  (mezzano.lap.x86:mov32 (:rdi) :eax)
  (mezzano.lap.x86:add64 :rsi 4)
  (mezzano.lap.x86:add64 :rdi 4)
  (mezzano.lap.x86:sub64 :rcx 4)
  (mezzano.lap.x86:jmp copy4)
 copy1
  (mezzano.lap.x86:test64 :rcx :rcx)
  (mezzano.lap.x86:jz done)
  (mezzano.lap.x86:mov8 :al (:object :r8 0 :rsi 1))
  (mezzano.lap.x86:mov8 (:rdi) :al)
  (mezzano.lap.x86:add64 :rsi 1)
  (mezzano.lap.x86:add64 :rdi 1)
  (mezzano.lap.x86:sub64 :rcx 1)
  (mezzano.lap.x86:jmp copy1)
 done
  (mezzano.lap.x86:mov64 :r8 nil)
  (mezzano.lap.x86:mov32 :ecx #.(ash 1 sys.int::+n-fixnum-bits+))
  (mezzano.lap.x86:ret))

#+(and mezzano x86-64)
(sys.int::define-lap-function %copy-raw-addr-to-ub8 ((dst dst-offset src-addr count))
  "GC-safe SSE2 copy of COUNT bytes from wired/DMA SRC-ADDR to simple-ub8 vector DST at DST-OFFSET."
  (:gc :no-frame :layout #*0)
  (mezzano.lap.x86:mov64 :rcx :r11)
  (mezzano.lap.x86:sar64 :rcx #.sys.int::+n-fixnum-bits+)
  (mezzano.lap.x86:test64 :rcx :rcx)
  (mezzano.lap.x86:jle done)
  (mezzano.lap.x86:mov64 :rdi :r9)
  (mezzano.lap.x86:sar64 :rdi #.sys.int::+n-fixnum-bits+)
  (mezzano.lap.x86:mov64 :rsi :r10)
  (mezzano.lap.x86:sar64 :rsi #.sys.int::+n-fixnum-bits+)
 copy16
  (mezzano.lap.x86:cmp64 :rcx 16)
  (mezzano.lap.x86:jb copy4)
  (mezzano.lap.x86:movdqu :xmm0 (:rsi))
  (mezzano.lap.x86:movdqu (:object :r8 0 :rdi 1) :xmm0)
  (mezzano.lap.x86:add64 :rsi 16)
  (mezzano.lap.x86:add64 :rdi 16)
  (mezzano.lap.x86:sub64 :rcx 16)
  (mezzano.lap.x86:jmp copy16)
 copy4
  (mezzano.lap.x86:cmp64 :rcx 4)
  (mezzano.lap.x86:jb copy1)
  (mezzano.lap.x86:mov32 :eax (:rsi))
  (mezzano.lap.x86:mov32 (:object :r8 0 :rdi 1) :eax)
  (mezzano.lap.x86:add64 :rsi 4)
  (mezzano.lap.x86:add64 :rdi 4)
  (mezzano.lap.x86:sub64 :rcx 4)
  (mezzano.lap.x86:jmp copy4)
 copy1
  (mezzano.lap.x86:test64 :rcx :rcx)
  (mezzano.lap.x86:jz done)
  (mezzano.lap.x86:mov8 :al (:rsi))
  (mezzano.lap.x86:mov8 (:object :r8 0 :rdi 1) :al)
  (mezzano.lap.x86:add64 :rsi 1)
  (mezzano.lap.x86:add64 :rdi 1)
  (mezzano.lap.x86:sub64 :rcx 1)
  (mezzano.lap.x86:jmp copy1)
 done
  (mezzano.lap.x86:mov64 :r8 nil)
  (mezzano.lap.x86:mov32 :ecx #.(ash 1 sys.int::+n-fixnum-bits+))
  (mezzano.lap.x86:ret))

(defun copy-shadow-to-dma (resource)
  (when (and resource
             (bridge-resource-mapped-p resource)
             (bridge-resource-dma-array resource)
             (bridge-resource-context resource))
    (let* ((shadow (wasm-context-memory (bridge-resource-context resource)))
           (ptr (bridge-resource-wasm-ptr resource))
           (dma (bridge-resource-dma-buffer resource))
           (dma-array (bridge-resource-dma-array resource))
           (count (min (bridge-resource-wasm-size resource)
                       (length dma-array))))
      (when (plusp count)
        #+(and mezzano x86-64)
        (let ((va (and dma (sup:dma-buffer-virtual-address dma))))
          (if (and (typep shadow '(simple-array (unsigned-byte 8) (*)))
                   (typep va 'fixnum)
                   (<= 0 ptr (+ ptr count) (length shadow)))
              (%copy-ub8-to-raw-addr shadow ptr va count)
              (replace dma-array shadow
                       :start1 0 :start2 ptr :end2 (+ ptr count))))
        #-(and mezzano x86-64)
        (replace dma-array shadow
                 :start1 0 :start2 ptr :end2 (+ ptr count))
        (when (gethash (bridge-resource-id resource) *remapped-depth-attachments*)
          (convert-depth-layout dma-array 0 count t))))))

(defun copy-dma-to-shadow (resource)
  (when (and resource
             (bridge-resource-mapped-p resource)
             (bridge-resource-dma-array resource)
             (bridge-resource-context resource))
    (let* ((shadow (wasm-context-memory (bridge-resource-context resource)))
           (ptr (bridge-resource-wasm-ptr resource))
           (dma (bridge-resource-dma-buffer resource))
           (dma-array (bridge-resource-dma-array resource))
           (count (min (bridge-resource-wasm-size resource)
                       (length dma-array))))
      (when (plusp count)
        #+(and mezzano x86-64)
        (let ((va (and dma (sup:dma-buffer-virtual-address dma))))
          (if (and (typep shadow '(simple-array (unsigned-byte 8) (*)))
                   (typep va 'fixnum)
                   (<= 0 ptr (+ ptr count) (length shadow)))
              (%copy-raw-addr-to-ub8 shadow ptr va count)
              (replace shadow dma-array
                       :start1 ptr :end1 (+ ptr count) :start2 0 :end2 count)))
        #-(and mezzano x86-64)
        (replace shadow dma-array
                 :start1 ptr :end1 (+ ptr count) :start2 0 :end2 count)
        (when (gethash (bridge-resource-id resource) *remapped-depth-attachments*)
          (convert-depth-layout shadow ptr count nil))))))

(defun alloc-dma-buffer (size name)
  (let* ((length (max size 4096))
         (dma (sup:make-dma-buffer length
                                   :name name
                                   :contiguous t
                                   :errorp nil)))
    (when dma
      (let ((va (sup:dma-buffer-virtual-address dma)))
        (sys.int::%fill-words va 0 (ceiling length 8)))
      dma)))

;; The WASI frontend hardcodes Z24_S8 for its render-only depth attachment.
;; Some virgl hosts only implement S8_Z24. The resource and its surface
;; must agree on the host format or the entire framebuffer setup can fail.
(defun use-s8-z24-p (virgl target bind format)
  (let ((caps (virgl::virgl-caps virgl)))
    (and (= target virgl::+pipe-texture-2d+)
         (= bind virgl::+pipe-bind-depth-stencil+)
         (= format virgl::+virgl-format-z24-unorm-s8-uint+)
         caps
         (not (virgl::caps-depthstencil-supported-p caps :z24-unorm-s8-uint))
         (virgl::caps-depthstencil-supported-p caps :s8-uint-z24-unorm))))

(defun create-resource-direct (virgl context arg)
  (let* ((target (i32load context (+ arg 0)))
         (format (i32load context (+ arg 4)))
         (bind (i32load context (+ arg 8)))
         (remap-depth (use-s8-z24-p virgl target bind format))
         (width (i32load context (+ arg 12)))
         (height (i32load context (+ arg 16)))
         (depth (i32load context (+ arg 20)))
         (array-size (i32load context (+ arg 24)))
         (last-level (i32load context (+ arg 28)))
         (nr-samples (i32load context (+ arg 32)))
         (flags (i32load context (+ arg 36)))
         (size (i32load context (+ arg 48)))
         (length (max size 4096))
         (gpu (virgl::virgl-gpu virgl))
         (id (virgl::allocate-resource-id virgl))
         (dma (alloc-dma-buffer size (list 'wasm-resource id))))
    (unless dma
      (return-from create-resource-direct +enomem+))
    (when remap-depth
      (setf format virgl::+virgl-format-s8-uint-z24-unorm+))
    (multiple-value-bind (successp error)
        (gpu:virtio-gpu-resource-create-3d
         gpu id target format bind width height depth
         array-size last-level nr-samples flags)
      (unless successp
        (sup:release-dma-buffer dma)
        (bridge-error "resource-create-3d ~D failed: ~D" id error)
        (return-from create-resource-direct +eio+)))
    (multiple-value-bind (successp error)
        (gpu:virtio-gpu-resource-attach-backing
         gpu id 1
         (sup:dma-buffer-physical-address dma)
         (max size 1))
      (unless successp
        (gpu:virtio-gpu-resource-unref gpu id)
        (sup:release-dma-buffer dma)
        (bridge-error "attach-backing ~D failed: ~D" id error)
        (return-from create-resource-direct +eio+)))
    (multiple-value-bind (successp error)
        (gpu:virtio-gpu-attach-resource
         gpu id :context +virgl-wasm-context+)
      (unless successp
        (gpu:virtio-gpu-resource-unref gpu id)
        (sup:release-dma-buffer dma)
        (bridge-error "attach-resource ~D failed: ~D" id error)
        (return-from create-resource-direct +eio+)))
    (let ((resource (make-bridge-resource
                     :id id
                     :size size
                     :dma-buffer dma
                     :dma-array (make-array length
                                            :element-type '(unsigned-byte 8)
                                            :memory dma))))
      (setf (gethash id *resources*) resource)
      (when remap-depth
        (setf (gethash id *remapped-depth-attachments*) t))
      (setf (gethash id (virgl::virgl-resources virgl)) resource)
      (when *trace*
        (format t "~&bridge: create id=~D target=~D fmt=~D bind=~D ~Dx~Dx~D size=~D~%"
                id target format bind width height depth size))
      (i32store context (+ arg 40) id)
      (i32store context (+ arg 44) id)
      0)))

(defun destroy-resource (virgl resource)
  (let* ((gpu (virgl::virgl-gpu virgl))
         (id (bridge-resource-id resource))
         (dma (bridge-resource-dma-buffer resource)))
    (when id
      (ignore-errors
       (gpu:virtio-gpu-detach-resource gpu id
                                       :context +virgl-wasm-context+))
      (ignore-errors (gpu:virtio-gpu-resource-unref gpu id))
      (remhash id *resources*)
      (remhash id *remapped-depth-attachments*)
      (remhash id (virgl::virgl-resources virgl))
      (when dma
        (sup:release-dma-buffer dma))
      0)))

(defun do-get-param (context arg)
  (let* ((param (ldb (byte 32 0) (i64load context (+ arg 0))))
         (value-ptr (i64load context (+ arg 8)))
         (value (case param
                  (1 1)     ; VIRTGPU_PARAM_3D_FEATURES
                  (2 1)     ; VIRTGPU_PARAM_CAPSET_QUERY_FIX
                  (3 0)     ; VIRTGPU_PARAM_RESOURCE_BLOB
                  (4 0)     ; VIRTGPU_PARAM_HOST_VISIBLE
                  (5 0)     ; VIRTGPU_PARAM_CROSS_DEVICE
                  (6 0)     ; VIRTGPU_PARAM_CONTEXT_INIT
                  (7 6)     ; VIRTGPU_PARAM_SUPPORTED_CAPSET_IDs
                  (8 0)     ; VIRTGPU_PARAM_EXPLICIT_DEBUG_NAME
                  (otherwise :unsupported))))
    (if (eql value :unsupported)
        +einval+
        (progn
          (i64store context value-ptr value)
          0))))

(defun do-transfer (virgl context arg from-host-p)
  (let* ((handle (i32load context (+ arg 0)))
         (x (i32load context (+ arg 4)))
         (y (i32load context (+ arg 8)))
         (z (i32load context (+ arg 12)))
         (w (i32load context (+ arg 16)))
         (h (i32load context (+ arg 20)))
         (d (i32load context (+ arg 24)))
         (level (i32load context (+ arg 28)))
         (offset (i32load context (+ arg 32)))
         (stride (i32load context (+ arg 36)))
         (layer-stride (i32load context (+ arg 40)))
         (resource (resource-by-handle handle))
         (gpu (virgl::virgl-gpu virgl)))
    (unless resource
      (return-from do-transfer +einval+))
    (when *trace*
      (format t "~&bridge: transfer ~A handle=~D box=~D,~D,~D ~Dx~Dx~D off=~D level=~D~%"
              (if from-host-p :from :to) handle x y z w h d offset level))
    (unless from-host-p
      (copy-shadow-to-dma resource))
    (multiple-value-bind (successp error)
        (if from-host-p
            (gpu:virtio-gpu-transfer-from-host-3d
             gpu x y z w h d offset
             (bridge-resource-id resource) level stride layer-stride
             :context +virgl-wasm-context+)
            (gpu:virtio-gpu-transfer-to-host-3d
             gpu x y z w h d offset
             (bridge-resource-id resource) level stride layer-stride
             :context +virgl-wasm-context+))
      (unless successp
        (bridge-error "transfer ~A ~D failed: ~D"
                      (if from-host-p :from :to) handle error)
        (return-from do-transfer +eio+))
      (when from-host-p
        (copy-dma-to-shadow resource)
        (when *trace*
          (let ((dma (bridge-resource-dma-array resource)))
            (format t "~&bridge: from-host bytes at ~D: ~S~%" offset
                    (loop for i from offset below (min (length dma) (+ offset 4))
                          collect (aref dma i)))))))
    0))

(defun fix-depth-surfaces (command &optional (size (length command)))
  ;; Walk packet boundaries in our private copy. The high half of each
  ;; header counts payload dwords, excluding the header itself.
  (loop with surface = (virgl::pack-command virgl::+virgl-ccmd-create-object+
                                            virgl::+virgl-object-surface+ 5)
        with pos = 0
        while (< pos size)
        do (let* ((header (ext:ub32ref/le command pos))
                  (end (+ pos 4 (* 4 (ash header -16)))))
             (when (> end size)
               (error "Truncated virgl command at byte ~D" pos))
             (when (and (= header surface)
                        (= (ext:ub32ref/le command (+ pos 12))
                           virgl::+virgl-format-z24-unorm-s8-uint+)
                        (gethash (ext:ub32ref/le command (+ pos 8))
                                 *remapped-depth-attachments*))
               (setf (ext:ub32ref/le command (+ pos 12))
                     virgl::+virgl-format-s8-uint-z24-unorm+))
             (setf pos end))))

(defun ensure-execbuffer-scratch (size)
  "Return a reusable scratch ub8 buffer of at least SIZE bytes (caller holds virgl-lock)."
  (let ((buf *execbuffer-scratch*))
    (if (and buf (>= (length buf) size))
        buf
        (setf *execbuffer-scratch*
              (make-array (max size 65536) :element-type '(unsigned-byte 8))))))

(defun do-execbuffer (virgl context arg)
  (let* ((size (i32load context (+ arg 4)))
         (command-ptr (ldb (byte 32 0) (i64load context (+ arg 8))))
         (memory (wasm-context-memory context)))
    (when (zerop size)
      (return-from do-execbuffer 0))
    (unless (zerop (mod size 4))
      (return-from do-execbuffer +einval+))
    (let ((command (ensure-execbuffer-scratch size)))
      (replace command memory :start1 0 :end1 size :start2 command-ptr :end2 (+ command-ptr size))
      (when (plusp (hash-table-count *remapped-depth-attachments*))
        (fix-depth-surfaces command size))
      (when *trace*
        (format t "~&bridge: execbuffer size=~D first=~D,~D,~D,~D vec=~A~%"
                size (aref command 0) (aref command 1) (aref command 2) (aref command 3)
                (if (<= size 200)
                    (loop for i below size collect (aref command i))
                    (loop for i below 48 collect (aref command i)))))
      (multiple-value-bind (successp error)
          (gpu:virtio-gpu-submit-3d (virgl::virgl-gpu virgl)
                                    command
                                    :context +virgl-wasm-context+
                                    :size size)
        (unless successp
          (bridge-error "submit-3d failed: ~D" error)
          (return-from do-execbuffer +eio+))
        0))))

(defun do-resource-info (context arg)
  (let* ((handle (i32load context (+ arg 0)))
         (resource (resource-by-handle handle)))
    (if (not resource)
        +einval+
        (progn
          (i32store context (+ arg 4) (bridge-resource-id resource))
          (i32store context (+ arg 8) (bridge-resource-size resource))
          (i32store context (+ arg 12) 0)
          0))))

(defun dispatch-ioctl (context kind arg)
  (let ((virgl (bridge-virgl)))
    (when *trace*
      (format t "~&bridge: ioctl kind=~D arg=~D~%" kind arg))
    (sup:with-mutex ((virgl::virgl-lock virgl))
      (ensure-wasm-context virgl)
      (case kind
        (1 (do-get-param context arg))
        (2 (do-get-caps* virgl context arg))
        (3 0) ; context init
        (4 (create-resource-direct virgl context arg))
        (5 +enotsup+) ; resource create blob
        (6 (do-resource-info context arg))
        (7 (do-transfer virgl context arg nil))
        (8 (do-transfer virgl context arg t))
        (9 (do-execbuffer virgl context arg))
        (10 0) ; wait
        (otherwise +enotsup+)))))

(defun do-get-caps* (virgl context arg)
  (let* ((caps (virgl::virgl-caps virgl))
         (data (and caps (virgl::virgl-caps-data caps)))
         (addr (i64load context (+ arg 8)))
         (size (i32load context (+ arg 16))))
    (if (not data)
        +einval+
        (let* ((memory (wasm-context-memory context))
               (count (min size (length data))))
          (replace memory data :start1 addr :start2 0 :end2 count)
          0))))

(defun |ioctl| (context kind arg)
  (handler-case
      (dispatch-ioctl context kind arg)
    (error (condition)
      (bridge-error "ioctl ~D/~D error: ~A" kind arg condition)
      +eio+)))

(defun |register_map| (context handle ptr size)
  (handler-case
      (let ((virgl (bridge-virgl)))
        (sup:with-mutex ((virgl::virgl-lock virgl))
          (let ((resource (resource-by-handle handle)))
            (if (not resource)
                (progn
                  (bridge-error "register_map unknown handle ~D" handle)
                  +einval+)
                (progn
                  (setf (bridge-resource-memory resource) nil
                        (bridge-resource-context resource) context
                        (bridge-resource-wasm-ptr resource) ptr
                        (bridge-resource-wasm-size resource) size
                        (bridge-resource-mapped-p resource) t)
                  (when *trace*
                    (format t "~&bridge: register_map handle=~D ptr=~D size=~D~%" handle ptr size))
                  ;; Mesa may transfer from the host before it maps the resource
                  ;; (e.g. the first readback of a render target), and mappings
                  ;; must observe the current backing store contents.
                  (copy-dma-to-shadow resource)
                  0)))))
    (error (condition)
      (bridge-error "register_map ~D error: ~A" handle condition)
      +eio+)))

(defun |unregister_map| (context handle)
  (declare (ignore context))
  (handler-case
      (let ((virgl (bridge-virgl)))
        (sup:with-mutex ((virgl::virgl-lock virgl))
          (let ((resource (resource-by-handle handle)))
            (when resource
              (setf (bridge-resource-mapped-p resource) nil
                    (bridge-resource-wasm-ptr resource) nil
                    (bridge-resource-wasm-size resource) 0))
            0)))
    (error (condition)
      (bridge-error "unregister_map ~D error: ~A" handle condition)
      +eio+)))

(defun |close_buffer| (context handle)
  (declare (ignore context))
  (handler-case
      (let ((virgl (bridge-virgl)))
        (sup:with-mutex ((virgl::virgl-lock virgl))
          (let ((resource (resource-by-handle handle)))
            (if resource
                (destroy-resource virgl resource)
                0))))
    (error (condition)
      (bridge-error "close_buffer ~D error: ~A" handle condition)
      +eio+)))

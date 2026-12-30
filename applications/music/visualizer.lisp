;;;; libprojectM visualizer run as a WASI reactor through wasm2cl.
;;;; Mesa renders to a headless virgl surface; a background render thread
;;;; publishes finished frames that the Music window blits without blocking.
(defpackage #:mezzano.music.visualizer
  (:use #:cl)
  (:local-nicknames (#:sup #:mezzano.supervisor)
                    (#:gui #:mezzano.gui))
  (:export #:start #:start-async #:stop #:active-p #:starting-p
           #:set-paused #:paused-p #:virgl-available-p
           #:width #:height #:frame-serial
           #:next-preset #:prev-preset #:random-preset
           #:preset-count #:current-preset-name
           #:render #:blit #:blit-scaled #:pcm-hook #:error-message))

(in-package #:mezzano.music.visualizer)

(defparameter *default-width* 436)
(defparameter *default-height* 160)
(defconstant +pcm-ring-size+ (* 256 1024))
(defparameter *pcm-buffer-size* (* 64 1024))
(defparameter *render-interval* 1/30)

(defvar *lock* (sup:make-mutex "Music visualizer"))
(defvar *render-lock* (sup:make-mutex "Music visualizer render"))
(defvar *publish-lock* (sup:make-mutex "Music visualizer publish"))
(defvar *context* nil)
(defvar *context-boot-id* nil)
(defvar *active* nil)
(defvar *paused* nil)
(defvar *starting* nil)
(defvar *cancel-start* nil)
(defvar *initialized* nil)
(defvar *width* 0)
(defvar *height* 0)
(defvar *pcm-ptr* 0)
(defvar *pixel-ptr* 0)
;; Fixed circular byte ring buffer: zero allocation on the real-time audio mixer thread!
(defvar *pcm-ring* (make-array +pcm-ring-size+ :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *pcm-ring-head* 0)
(defvar *pcm-ring-tail* 0)
(defvar *pcm-ring-count* 0)
(defvar *pcm-drain-buf* (make-array +pcm-ring-size+ :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *error-message* nil)
(defvar *frame-count* 0)
(defvar *frame-surface* nil)
(defvar *scratch-surface* nil)
(defvar *frame-serial* 0)
(defvar *render-thread* nil)
(defvar *scale-xmap* nil)
(defvar *scale-xmap-src-w* 0)
(defvar *scale-xmap-dest-w* 0)
(defvar *cached-preset-name* nil)
(defvar *cached-preset-count* 0)
;; Cached hot projectm-sys function objects (zero find-package/find-symbol/apply per frame).
(defvar *fn-add-pcm* nil)
(defvar *fn-render* nil)
(defvar *fn-read-pixels* nil)

(defun clear-pcm-ring-locked ()
  (setf *pcm-ring-head* 0
        *pcm-ring-tail* 0
        *pcm-ring-count* 0))

(defun error-message () *error-message*)
(defun active-p () (and *active* (not (null *context*))))
(defun starting-p () *starting*)
(defun paused-p () *paused*)
(defun set-paused (paused)
  (sup:with-mutex (*lock*)
    (setf *paused* (not (null paused)))
    (when *paused*
      (clear-pcm-ring-locked)))
  *paused*)
(defun width () *width*)
(defun height () *height*)
(defun frame-serial () *frame-serial*)

(defun virgl-available-p ()
  "Return T if a VirGL 3D GPU is available on the current display, else NIL and reason."
  (let* ((pkg (find-package :mezzano.gui.virgl))
         (fn (and pkg (find-symbol "GET-VIRGL" pkg))))
    (if (and fn (fboundp fn))
        (handler-case
            (progn (funcall fn) (values t nil))
          (error (condition)
            (values nil (format nil "VirGL 3D GPU unavailable: ~A" condition))))
        (values nil "VirGL 3D GPU support is not loaded."))))

(defun pm-package ()
  (find-package :projectm-sys))

(defun package-function-if-present (name)
  (let* ((package (pm-package))
         (symbol (and package (or (find-symbol name package)
                                  (find-symbol (string-upcase name) package)))))
    (when (and symbol (fboundp symbol))
      (symbol-function symbol))))

(defun package-function (name)
  (or (package-function-if-present name)
      (error "projectm-sys is not loaded or missing ~A." name)))

(defun pm-call (name &rest args)
  (apply (package-function name) *context* args))

(defun pm-call-optional (name &rest args)
  (let ((fn (and *context* (package-function-if-present name))))
    (when fn
      (apply fn *context* args))))

(defun write-wasm-string (string)
  (let* ((bytes (babel:string-to-octets string))
         (ptr (pm-call "pm_alloc" (1+ (length bytes))))
         (memory (wasm2cl:wasm-context-memory *context*)))
    (replace memory bytes :start1 ptr)
    (setf (aref memory (+ ptr (length bytes))) 0)
    ptr))

(defun reset-virgl-wasm-bridge ()
  (let* ((pkg (find-package :mezzano-virgl))
         (fn (and pkg (find-symbol "RESET-WASM-BRIDGE" pkg))))
    (when (and fn (fboundp fn))
      (ignore-errors (funcall fn)))))

(defun create-context ()
  (reset-virgl-wasm-bridge)
  (let* ((*default-pathname-defaults* #p"LOCAL:>Games>Music>")
         (personality (wasm2cl-wasip1::make-default-personality :projectm-sys nil)))
    (let ((context (funcall (package-function "wasm2cl-create-context") personality)))
      (funcall (package-function "_initialize") context)
      (setf *context-boot-id* (sup:current-boot-id))
      context)))

(defun teardown-projectm ()
  "Release projectM resources. Caller must hold *render-lock*."
  (let ((same-boot (and *context* (eql *context-boot-id* (sup:current-boot-id)))))
    (when (and *initialized* same-boot)
      (handler-case (pm-call "pm_destroy")
        (error (condition)
          (setf *error-message* (princ-to-string condition)))))
    (when (and same-boot (plusp *pcm-ptr*))
      (ignore-errors (pm-call "pm_free" *pcm-ptr*)))
    (when (and same-boot (plusp *pixel-ptr*))
      (ignore-errors (pm-call "pm_free" *pixel-ptr*)))
    (unless same-boot
      (setf *context* nil
            *context-boot-id* nil))
    (setf *initialized* nil
          *pcm-ptr* 0
          *pixel-ptr* 0
          *fn-add-pcm* nil
          *fn-render* nil
          *fn-read-pixels* nil)
    (clear-pcm-ring-locked)))

(defun claim-start ()
  (sup:with-mutex (*lock*)
    (cond (*active* :active)
          (*starting* :starting)
          (t (setf *starting* t
                   *cancel-start* nil
                   *error-message* nil)
             :claimed))))

(defun finish-start (width height)
  (let ((ok nil))
    (handler-case
        (sup:with-mutex (*render-lock*)
          (unless (sup:with-mutex (*lock*) *cancel-start*)
            (multiple-value-bind (gpu-ok gpu-reason) (virgl-available-p)
              (unless gpu-ok
                (error "~A" (or gpu-reason "No VirGL 3D GPU available on this display."))))
            (unless (pm-package)
              (error "The projectm-sys system is not loaded."))
            (ensure-directories-exist #p"LOCAL:>Games>Music>presets>")
            (when (and *context*
                       (not (eql *context-boot-id* (sup:current-boot-id))))
              (setf *context* nil
                    *context-boot-id* nil
                    *initialized* nil
                    *pcm-ptr* 0
                    *pixel-ptr* 0))
            (let ((context (or *context* (setf *context* (create-context)))))
              (declare (ignore context))
              (let ((preset 0)
                    (data 0)
                    (title-font 0)
                    (menu-font 0))
                (unwind-protect
                     (progn
                       (setf preset (write-wasm-string "presets")
                             data (write-wasm-string "")
                             title-font (write-wasm-string "")
                             menu-font (write-wasm-string ""))
                       (let ((result (pm-call "pm_init" width height
                                              preset data title-font menu-font)))
                         (unless (zerop result)
                           (error "projectM initialization failed (~D)." result))
                         (setf *width* width
                               *height* height
                               *pcm-ptr* (pm-call "pm_alloc" *pcm-buffer-size*)
                               *pixel-ptr* (pm-call "pm_alloc" (* width height 4))
                               *fn-add-pcm* (package-function "pm_add_pcm_i16")
                               *fn-render* (package-function "pm_render")
                               *fn-read-pixels* (package-function "pm_read_pixels_argb")
                               *initialized* t
                               *paused* nil
                               *frame-count* 0
                               *frame-surface* (gui:make-surface width height :format :argb32)
                               *scratch-surface* (gui:make-surface width height :format :argb32)
                               *frame-serial* 0
                               *active* t
                               ok t)
                         (sup:with-mutex (*lock*)
                           (clear-pcm-ring-locked))
                         (refresh-cached-preset-metadata-locked)))
                  (dolist (ptr (list preset data title-font menu-font))
                    (when (plusp ptr)
                      (ignore-errors (pm-call "pm_free" ptr)))))))))
      (error (condition)
        (setf *error-message* (princ-to-string condition)
              *active* nil
              ok nil)))
    (let ((cancelled nil))
      (sup:with-mutex (*lock*)
        (setf *starting* nil)
        (when (and *cancel-start* *active*)
          (setf *active* nil
                *cancel-start* nil
                ok nil
                cancelled t)))
      (unless ok
        (sup:with-mutex (*render-lock*)
          (sup:with-mutex (*lock*)
            (teardown-projectm)
            (unless cancelled
              (setf *cancel-start* nil))))))
    (when (and ok (active-p))
      (sup:with-mutex (*lock*)
        (when (and (active-p) (null *render-thread*))
          (setf *render-thread*
                (sup:make-thread
                 (lambda () (render-loop))
                 :name "Music visualizer render")))))
    (active-p)))

(defun start (&key (width *default-width*) (height *default-height*))
  (case (claim-start)
    (:active t)
    (:starting nil)
    (:claimed (finish-start width height))))

(defun start-async (&key (width *default-width*) (height *default-height*))
  "Begin initializing projectM in the background unless already running."
  (case (claim-start)
    (:active t)
    (:starting nil)
    (:claimed
     (sup:make-thread
      (lambda () (finish-start width height))
      :name "Music visualizer start")
     t)))

(defun render-loop ()
  (let ((timer (sup:make-timer :name "Music visualizer frame"))
        (interval-units (truncate (* *render-interval* internal-time-units-per-second)))
        (next-deadline (get-internal-run-time)))
    (unwind-protect
         (handler-case
             (loop
               (unless (active-p) (return))
               (if *paused*
                   (progn
                     (sup:timer-sleep timer 0.12)
                     (setf next-deadline (get-internal-run-time)))
                   (progn
                     (unless (render) (return))
                     (incf next-deadline interval-units)
                     (let ((now (get-internal-run-time)))
                       (when (< next-deadline now)
                         (setf next-deadline (+ now interval-units)))
                       (sup:timer-arm-absolute next-deadline timer)
                       (sup:timer-wait timer)))))
           (error (condition)
             (sup:with-mutex (*lock*)
               (setf *error-message* (princ-to-string condition)
                     *active* nil))))
      (ignore-errors (sup:timer-disarm-absolute timer))
      (sup:with-mutex (*lock*)
        (when (eq *render-thread* (sup:current-thread))
          (setf *render-thread* nil))))))

(defun stop ()
  (let ((thread nil))
    (sup:with-mutex (*lock*)
      (setf *active* nil
            *paused* nil)
      (when *starting*
        (setf *cancel-start* t))
      (setf thread *render-thread*
            *render-thread* nil))
    (when thread
      (sup:thread-join thread))
    ;; If initialization is still in flight it owns the teardown.
    (unless (starting-p)
      (sup:with-mutex (*render-lock*)
        (sup:with-mutex (*lock*)
          (teardown-projectm))))
    nil))

(defun pcm-hook (data start size)
  "Zero-cons audio-thread PCM ring writer for projectM."
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum start size))
  (when (and *active* (not *paused*) (plusp size))
    (sup:with-mutex (*lock*)
      (when (and *active* (not *paused*))
        (let* ((ring *pcm-ring*)
               (cap +pcm-ring-size+)
               (copy-size (min size cap))
               (src-start (+ start (- size copy-size)))
               (free (- cap *pcm-ring-count*)))
          (declare (type (simple-array (unsigned-byte 8) (*)) ring)
                   (type fixnum cap copy-size src-start free))
          ;; If ring would overflow, advance head (drop oldest audio, keep freshest!).
          (when (> copy-size free)
            (let ((drop (- copy-size free)))
              (declare (type fixnum drop))
              (setf *pcm-ring-head* (mod (+ *pcm-ring-head* drop) cap)
                    *pcm-ring-count* (- *pcm-ring-count* drop))))
          (let* ((tail *pcm-ring-tail*)
                 (first-part (min copy-size (- cap tail))))
            (declare (type fixnum tail first-part))
            (replace ring data
                     :start1 tail :end1 (+ tail first-part)
                     :start2 src-start :end2 (+ src-start first-part))
            (when (< first-part copy-size)
              (let ((rem (- copy-size first-part)))
                (replace ring data
                         :start1 0 :end1 rem
                         :start2 (+ src-start first-part) :end2 (+ src-start copy-size))))
            (setf *pcm-ring-tail* (mod (+ tail copy-size) cap)
                  *pcm-ring-count* (+ *pcm-ring-count* copy-size))))))))

(defun drain-pcm-bytes (buf total-bytes)
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum total-bytes))
  (let ((memory (wasm2cl:wasm-context-memory *context*))
        (fn (or *fn-add-pcm* (package-function "pm_add_pcm_i16")))
        (offset 0))
    (declare (type fixnum offset))
    (loop while (< offset total-bytes)
          for count fixnum = (min (- total-bytes offset) *pcm-buffer-size*)
          for samples fixnum = (ash count -2)
          do (when (zerop samples)
               (return))
             (let ((nbytes (ash samples 2)))
               (replace memory buf :start1 *pcm-ptr*
                        :start2 offset :end2 (+ offset nbytes))
               (funcall fn *context* *pcm-ptr* samples 1)
               (incf offset nbytes)))))

(defun copy-frame-to-surface (surface)
  "Copy the WASM readback buffer into the ARGB32 SURFACE."
  (let* ((pixels (the (simple-array (unsigned-byte 32) (* *))
                      (gui:surface-pixels surface)))
         (memory (the (simple-array (unsigned-byte 8) (*))
                      (wasm2cl:wasm-context-memory *context*)))
         (base (the fixnum *pixel-ptr*))
         (w (the fixnum *width*))
         (h (the fixnum *height*)))
    (declare (optimize (speed 3) (safety 0) (debug 0))
             (type (simple-array (unsigned-byte 32) (* *)) pixels)
             (type (simple-array (unsigned-byte 8) (*)) memory)
             (type fixnum base w h))
    (loop for row fixnum below h
          for src fixnum = (+ base (the fixnum (* row (the fixnum (ash w 2)))))
          do (loop for col fixnum below w
                   for offset fixnum = (+ src (the fixnum (ash col 2)))
                   do (setf (aref pixels row col)
                            #+mezzano (mezzano.internals::%%object-ref-unsigned-byte-32-unscaled memory offset)
                            #-mezzano (nibbles:ub32ref/le memory offset))))))

(defun refresh-cached-preset-metadata-locked ()
  "Update cached preset name/count while caller holds *RENDER-LOCK*."
  (when (and *active* *context*)
    (setf *cached-preset-count* (or (ignore-errors (pm-call-optional "pm_preset_count")) 0))
    (when (package-function-if-present "pm_current_preset_name")
      (ignore-errors
        (let* ((max-len 256)
               (buf (pm-call "pm_alloc" max-len)))
          (unwind-protect
               (let ((len (pm-call "pm_current_preset_name" buf max-len)))
                 (when (and len (plusp len))
                   (let ((memory (wasm2cl:wasm-context-memory *context*)))
                     (setf *cached-preset-name*
                           (babel:octets-to-string memory :start buf :end (+ buf (min len (1- max-len))))))))
            (ignore-errors (pm-call "pm_free" buf))))))))

(defun next-preset (&key (hard-cut t))
  "Switch to the next projectM preset if supported by the loaded reactor."
  (sup:with-mutex (*render-lock*)
    (when (and *active* *context* (package-function-if-present "pm_next_preset"))
      (pm-call "pm_next_preset" (if hard-cut 1 0))
      (refresh-cached-preset-metadata-locked)
      t)))

(defun prev-preset (&key (hard-cut t))
  "Switch to the previous projectM preset if supported by the loaded reactor."
  (sup:with-mutex (*render-lock*)
    (when (and *active* *context* (package-function-if-present "pm_prev_preset"))
      (pm-call "pm_prev_preset" (if hard-cut 1 0))
      (refresh-cached-preset-metadata-locked)
      t)))

(defun random-preset (&key (hard-cut t))
  "Switch to a random projectM preset if supported by the loaded reactor."
  (sup:with-mutex (*render-lock*)
    (when (and *active* *context* (package-function-if-present "pm_random_preset"))
      (pm-call "pm_random_preset" (if hard-cut 1 0))
      (refresh-cached-preset-metadata-locked)
      t)))

(defun preset-count ()
  "Return the cached number of loaded projectM presets (lock-free for UI polling)."
  (if (active-p) *cached-preset-count* 0))

(defun current-preset-name ()
  "Return the cached active projectM preset name (lock-free for UI polling)."
  (when (active-p) *cached-preset-name*))

(defun render ()
  "Render one projectM frame and publish it for the UI. Safe to call from any thread."
  (sup:with-mutex (*render-lock*)
    (let ((pcm-bytes 0)
          (ready nil))
      ;; Lock order matches FINISH-START (*render-lock* -> *lock*) so *PCM-DRAIN-BUF* cannot race.
      (sup:with-mutex (*lock*)
        (when (and *active* *context*)
          (cond ((not (eql *context-boot-id* (sup:current-boot-id)))
                 ;; Stale VirGL context across snapshot/resume — stop cleanly.
                 (setf *active* nil
                       *error-message* "Visualizer paused across reboot; press V to restart."))
                (t
                 (setf ready t)
                 (when (plusp *pcm-ring-count*)
                   (let* ((ring *pcm-ring*)
                          (dst *pcm-drain-buf*)
                          (cap +pcm-ring-size+)
                          (cnt *pcm-ring-count*)
                          (head *pcm-ring-head*)
                          (first-part (min cnt (- cap head))))
                     (replace dst ring :start1 0 :end1 first-part :start2 head :end2 (+ head first-part))
                     (when (< first-part cnt)
                       (replace dst ring :start1 first-part :end1 cnt :start2 0 :end2 (- cnt first-part)))
                     (setf pcm-bytes cnt)
                     (clear-pcm-ring-locked)))))))
      (when (and ready *active* *context* (eql *context-boot-id* (sup:current-boot-id)))
        (when (plusp pcm-bytes)
          (drain-pcm-bytes *pcm-drain-buf* pcm-bytes))
        (let ((result (funcall (or *fn-render* (package-function "pm_render")) *context*)))
          (unless (zerop result)
            (setf *error-message* (format nil "projectM render failed (~D)." result))))
        (let ((result (funcall (or *fn-read-pixels* (package-function "pm_read_pixels_argb"))
                               *context* *pixel-ptr*)))
          (unless (zerop result)
            (setf *error-message* (format nil "projectM readback failed (~D)." result))))
        (when *scratch-surface*
          (copy-frame-to-surface *scratch-surface*))
        (sup:with-mutex (*publish-lock*)
          (rotatef *frame-surface* *scratch-surface*)
          (incf *frame-serial*))
        (incf *frame-count*)
        (when (zerop (mod *frame-count* 75))
          (refresh-cached-preset-metadata-locked)))))
  (active-p))

(defun blit (surface x y)
  "Copy the last published frame into SURFACE at X,Y."
  (when (active-p)
    (sup:with-mutex (*publish-lock*)
      (let ((frame *frame-surface*))
        (when (and frame (= (gui:surface-width frame) *width*)
                   (= (gui:surface-height frame) *height*))
          (gui:bitblt :set *width* *height* frame 0 0 surface x y)))))
  (active-p))

(defun ensure-scale-xmap (src-w dest-w)
  (if (and *scale-xmap*
           (= src-w *scale-xmap-src-w*)
           (= dest-w *scale-xmap-dest-w*))
      *scale-xmap*
      (let ((map (make-array dest-w :element-type 'fixnum)))
        (dotimes (dx dest-w)
          (setf (aref map dx) (min (1- src-w) (truncate (* dx src-w) dest-w))))
        (setf *scale-xmap-src-w* src-w
              *scale-xmap-dest-w* dest-w
              *scale-xmap* map)
        map)))

(defun scale-blit-pixels (sp sh dp x0 y0 x1 y1 dx0 dy0 dest-h xmap)
  (declare (type (simple-array (unsigned-byte 32) (* *)) sp dp)
           (type (simple-array fixnum (*)) xmap)
           (type fixnum sh x0 y0 x1 y1 dx0 dy0 dest-h)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((sh-max (the fixnum (1- sh))))
    (declare (type fixnum sh-max))
    (loop for y fixnum from y0 below y1
          for rel-y fixnum = (- y dy0)
          for sy fixnum = (min sh-max (the fixnum (truncate (* rel-y sh) dest-h)))
          do (loop for x fixnum from x0 below x1
                   for sx fixnum = (aref xmap (the fixnum (- x dx0)))
                   do (setf (aref dp y x) (logior #xFF000000 (aref sp sy sx)))))))

(defun blit-scaled (surface x y dest-w dest-h)
  "Scale-copy the last published projectM frame to fill X,Y,DEST-W,DEST-H on SURFACE."
  (when (and (active-p) (plusp dest-w) (plusp dest-h))
    (sup:with-mutex (*publish-lock*)
      (let ((frame *frame-surface*))
        (when (and frame (plusp *width*) (plusp *height*)
                   (= (gui:surface-width frame) *width*)
                   (= (gui:surface-height frame) *height*))
          (if (and (= dest-w *width*) (= dest-h *height*))
              (gui:bitblt :set *width* *height* frame 0 0 surface x y)
              (let* ((dw (gui:surface-width surface))
                     (dh (gui:surface-height surface))
                     (x0 (max 0 x))
                     (y0 (max 0 y))
                     (x1 (min dw (+ x dest-w)))
                     (y1 (min dh (+ y dest-h))))
                (when (and (< x0 x1) (< y0 y1))
                  (let ((xmap (ensure-scale-xmap *width* dest-w)))
                    (scale-blit-pixels (gui:surface-pixels frame) *height*
                                       (gui:surface-pixels surface)
                                       x0 y0 x1 y1 x y dest-h xmap)))))))))
  (active-p))

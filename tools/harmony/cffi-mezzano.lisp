;;;; WASI preview 1, wasm32. The audio libraries are statically linked together.
(in-package #:cffi-sys)

(pushnew 'flat-namespace *features*)
(pushnew 'no-stdcall *features*)

(defun canonicalize-symbol-name-case (name) (string-upcase name))
(defun native-namestring (path) (namestring path))

(defstruct (foreign-pointer (:constructor make-pointer (address))
                            (:conc-name pointer-) (:predicate pointerp))
  (address 0 :type (unsigned-byte 32) :read-only t))

(defun null-pointer () (make-pointer 0))
(defun null-pointer-p (p) (zerop (pointer-address p)))
(defun pointer-eq (a b) (= (pointer-address a) (pointer-address b)))
(defun inc-pointer (p offset) (make-pointer (+ (pointer-address p) offset)))

(defun %foreign-type-size (type)
  (ecase type
    (:void 0)
    ((:char :unsigned-char) 1)
    ((:short :unsigned-short) 2)
    ((:int :unsigned-int :long :unsigned-long :float :pointer) 4)
    ((:long-long :unsigned-long-long :double) 8)))

(defun %foreign-type-alignment (type) (%foreign-type-size type))

;; WASM calls share the reactor's shadow stack. A callback can reenter Lisp.
(defvar *reactor-lock* (mezzano.supervisor:make-mutex "Audio reactor"))
(defvar *inside-reactor* nil)
(defvar *reactor* nil)
(defvar *function-indices* (make-hash-table :test 'equal))

(defmacro with-reactor (&body forms)
  `(flet ((invoke () ,@forms))
     (if *inside-reactor*
         (invoke)
         (mezzano.supervisor:with-mutex (*reactor-lock*)
           (let ((*inside-reactor* t)) (invoke))))))

(defun reactor ()
  (or *reactor*
      (with-reactor
        (or *reactor*
            (let* ((env (wasm2cl-wasip1::make-default-personality :mezzano-audio-wasm nil))
                   (ctx (mezzano-audio-wasm:wasm2cl-create-context env)))
              (mezzano-audio-wasm:|_initialize| ctx)
              (setf *reactor* ctx))))))

(defun %load-foreign-library (name path)
  (unless (member (string name) '("LIBMIXED" "LIBXMP") :test #'string-equal)
    (error "No WASM library registered for ~S (~S)" name path))
  (reactor)
  name)

(defun %close-foreign-library (handle)
  ;; Static libraries share an address space and live as long as the image.
  (declare (ignore handle))
  t)

(defun wasm-export (name)
  (multiple-value-bind (symbol status) (find-symbol name :mezzano-audio-wasm)
    (and (eq status :external) (fboundp symbol) (symbol-function symbol))))

(defun install-function (name function)
  (with-reactor
    (let* ((ctx (reactor))
           (table (wasm2cl:wasm-context-table ctx))
           (index (gethash name *function-indices*)))
      (cond (index (setf (svref table index) function))
            (t (setf index (length table)
                     (wasm2cl:wasm-context-table ctx) (concatenate 'simple-vector table (vector function))
                     (gethash name *function-indices*) index)))
      (make-pointer index))))

(defun %foreign-symbol-pointer (name library)
  (declare (ignore library))
  (let ((fn (wasm-export name)))
    (when fn (install-function name fn))))

(defun to-wasm (value type)
  (case type
    (:pointer (pointer-address value))
    (:void nil)
    (:float (float value 1f0))
    (:double (float value 1d0))
    ((:long-long :unsigned-long-long) (ldb (byte 64 0) value))
    (t (ldb (byte 32 0) value))))

(defun from-wasm (value type)
  (case type
    (:pointer (make-pointer value))
    (:void (values))
    ((:float :double) value)
    (t (let ((width (* 8 (%foreign-type-size type))))
         (if (member type '(:char :short :int :long :long-long))
             (wasm2cl:sign-extend value width)
             (ldb (byte width 0) value))))))

(defun %mem-ref (ptr type &optional (offset 0))
  (let ((ctx (reactor)) (p (+ (pointer-address ptr) offset)))
    (case type
      (:float (wasm2cl:f32load ctx p))
      (:double (wasm2cl:f64load ctx p))
      (t (from-wasm (ecase (%foreign-type-size type)
                      (1 (wasm2cl:i32load8u ctx p))
                      (2 (wasm2cl:i32load16u ctx p))
                      (4 (wasm2cl:i32load ctx p))
                      (8 (wasm2cl:i64load ctx p)))
                    type)))))

(defun %mem-set (value ptr type &optional (offset 0))
  (let ((ctx (reactor)) (p (+ (pointer-address ptr) offset)) (v (to-wasm value type)))
    (case type
      (:float (wasm2cl:f32store ctx p v))
      (:double (wasm2cl:f64store ctx p v))
      (t (ecase (%foreign-type-size type)
           (1 (wasm2cl:i32store8 ctx p v))
           (2 (wasm2cl:i32store16 ctx p v))
           (4 (wasm2cl:i32store ctx p v))
           (8 (wasm2cl:i64store ctx p v))))))
  value)

(defun %foreign-alloc (size)
  (with-reactor
    (let ((p (mezzano-audio-wasm:|malloc| (reactor) (max 1 size))))
      (when (zerop p) (error "Cannot allocate ~D bytes in WASM memory." size))
      (make-pointer p))))

(defun foreign-free (pointer)
  (with-reactor (mezzano-audio-wasm:|free| (reactor) (pointer-address pointer))))

(defmacro with-foreign-pointer ((var size &optional (size-var (gensym))) &body body)
  `(let* ((,size-var ,size) (,var (%foreign-alloc ,size-var)))
     (unwind-protect (locally ,@body) (foreign-free ,var))))

(defun make-shareable-byte-vector (size)
  (make-array size :element-type '(unsigned-byte 8)))

(defmacro with-pointer-to-vector-data ((ptr vector) &body body)
  (with-gensyms (v pos)
    `(let ((,v ,vector))
       (check-type ,v (vector (unsigned-byte 8)))
       (with-foreign-pointer (,ptr (length ,v))
         (let ((,pos (pointer-address ,ptr)))
           (replace (wasm2cl:wasm-context-memory (reactor)) ,v :start1 ,pos)
           (unwind-protect (locally ,@body)
             (replace ,v (wasm2cl:wasm-context-memory (reactor)) :start2 ,pos)))))))

(defun wasm-call-form (target args)
  (let ((values (loop for (type value) on args by #'cddr
                      repeat (floor (length args) 2) collect `(to-wasm ,value ,type)))
        (result (if (oddp (length args)) (car (last args)) :void)))
    `(with-reactor (from-wasm (funcall ,target (reactor) ,@values) ,result))))

(defmacro %foreign-funcall (name args &key library convention)
  (declare (ignore library convention))
  (wasm-call-form `(or (wasm-export ,name) (error "Missing WASM export ~S" ,name)) args))

(defmacro %foreign-funcall-pointer (ptr args &key convention)
  (declare (ignore convention))
  (wasm-call-form `(svref (wasm2cl:wasm-context-table (reactor)) (pointer-address ,ptr)) args))

(defmacro %defcallback (name rettype names types body &key convention)
  (declare (ignore convention))
  (let ((raw (make-gensym-list (length names))))
    `(install-function ',name
       (lambda (ctx ,@raw)
         (declare (ignore ctx))
         (let ,(loop for n in names for r in raw for ty in types collect `(,n (from-wasm ,r ,ty)))
           (to-wasm ,body ,rettype))))))

(defun %callback (name)
  (make-pointer (or (gethash name *function-indices*) (error "Unknown callback ~S" name))))

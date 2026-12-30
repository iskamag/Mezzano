;;;; Top-level compiler driver

(in-package :mezzano.compiler)

(defvar *should-inline-functions* t)

(defparameter *perform-tce* nil
  "When true, attempt to eliminate tail calls.")

(defparameter *trace-asm* nil)

(defvar *jump-table-size-min* 4)
(defvar *jump-table-size-max* 64)

(defvar *load-time-value-hook*)

(defvar *optimize-restrictions* '())
(defvar *optimize-policy* '(safety 3 debug 3 speed 1))

(defparameter *the-checks-types* nil
  "When true, THE forms will check types at SAFETY 3.
Currently disabled by default as it has a severe performance impact.")

(defun compiler-state-bindings ()
  (let ((symbols '(*should-inline-functions*
                   *perform-tce*
                   *trace-asm*
                   *jump-table-size-min*
                   *jump-table-size-max*
                   *load-time-value-hook*
                   *optimize-restrictions*
                   *optimize-policy*
                   mezzano.compiler.frontend::*optimization-passes*
                   mezzano.compiler.frontend::*verify-special-stack*
                   mezzano.compiler.frontend::*constprop-lambda-copy-limit*
                   *the-checks-types*
                   mezzano.compiler.frontend::*max-optimizer-iterations*)))
    (loop
       for sym in symbols
       collect (list sym (symbol-value sym)))))

(defvar *compilation-unit-active* nil)

(defun call-with-compilation-unit (thunk &key override)
  (if (and (not override) *compilation-unit-active*)
      (funcall thunk)
      (let ((*compilation-unit-active* t))
        (funcall thunk))))

(defmacro with-compilation-unit ((&whole keys &key override) &body body)
  (declare (ignore override))
  `(call-with-compilation-unit (lambda () (progn ,@body)) ,@keys))

(defclass target () ())
(defclass x86-64-target (target) ())
(defclass arm64-target (target) ())

(defun canonicalize-target (target)
  (when (typep target 'target)
    (return-from canonicalize-target
      target))
  (ecase (default-architecture target)
    (:x86-64 (make-instance 'x86-64-target))
    (:arm64 (make-instance 'arm64-target))))

(defun default-architecture (architecture)
  (or architecture
      #+x86-64 :x86-64
      #+arm64 :arm64))

(defun compile-lambda (lambda &optional env target-architecture)
  (let ((*print-readably* nil))
    (let ((target (canonicalize-target target-architecture)))
      (codegen-lambda (mezzano.compiler.frontend::compile-lambda-1 lambda env target) target))))

(defun compile-ast (ast &optional target-architecture)
  (let ((target (canonicalize-target target-architecture)))
    (codegen-lambda (mezzano.compiler.frontend::compile-lambda-2 ast target) target)))

(defun codegen-lambda (lambda &optional target-architecture)
  (mezzano.compiler.backend:compile-backend-function
   (mezzano.compiler.backend.ast-convert:convert lambda)
   (canonicalize-target target-architecture)))

(defun eval-load-time-value (form read-only-p)
  (declare (ignore read-only-p))
  `(quote ,(eval form)))

(defun compile (name &optional definition)
  (with-compilation-unit ()
    (unless definition
      (setf definition (or (when (symbolp name) (macro-function name))
                           (fdefinition name))))
    (when (functionp definition)
      (when (or (compiled-function-p definition)
                ;; ###: Should generic functions be compiled functions?
                (typep definition 'generic-function))
        (return-from compile
          (values definition nil nil)))
      (multiple-value-bind (lambda-expression env)
          (function-lambda-expression definition)
        (when (null lambda-expression)
          (error "No source information available for ~S." definition))
        (when env
          (error "TODO: cannot compile functions defined outside the null lexical environment."))
        (setf definition lambda-expression)))
    (with-compilation-unit ()
      (multiple-value-bind (fn warnings-p errors-p)
          (let ((*load-time-value-hook* 'eval-load-time-value)
                (*gensym-counter* 0))
            (compile-lambda definition))
        (cond (name
               (if (and (symbolp name) (macro-function name))
                   (setf (macro-function name) fn)
                   (setf (fdefinition name) fn))
               (values name warnings-p errors-p))
              (t (values fn warnings-p errors-p)))))))

(defun fixnump (object)
  (typep object '(signed-byte 63)))

(defun error-program-error (format-control &rest format-arguments)
  (error 'sys.int::simple-program-error
         :format-control format-control
         :format-arguments format-arguments))

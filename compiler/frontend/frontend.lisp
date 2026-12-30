;;;; Compiler frontend. AST-based optimization.

(in-package :mezzano.compiler.frontend)

(defvar *current-lambda* nil
  "A lambda-information struct for the lambda currently being translated.")

(defvar *change-count* nil
  "Number of changes made by the optimizer passes.")

(defun change-made ()
  (when (and (boundp '*change-count*)
             *change-count*)
    (incf *change-count*)))

(defun optimize-quality-1 (qualities quality)
  (max (getf c::*optimize-restrictions* quality 0)
       (or (getf qualities quality nil)
           (getf c::*optimize-policy* quality 0))))

(defun optimize-quality (ast-node quality)
  (optimize-quality-1 (ast-optimize ast-node) quality))

(defvar *max-optimizer-iterations* 20)

(defvar *optimization-passes*
  ;; DX conversion should come early before variables get optimized away & declarations lost.
  '(convert-dynamic-extent
    ;; Inlining must be run before lifting.
    inline-functions
    lambda-lift
    ;; Key arg conversion must be performed after lambda-lifting, so as not to
    ;; complicate the lift code.
    lower-keyword-arguments
    constprop
    simplify
    kill-temporaries
    value-aware-lowering
    simplify-control-flow
    blexit
    apply-transforms))

(defparameter *report-after-optimize-passes* nil)

(defun run-optimizers (form target-architecture)
  (setf target-architecture (c::canonicalize-target target-architecture))
  (when *report-after-optimize-passes*
    (let ((*report-after-optimize-passes* nil))
      (format t "Before optimizations:~%")
      (write (unparse-compiler-form form) :pretty t)
      (terpri)))
  (dotimes (i *max-optimizer-iterations*
            (progn (warn 'sys.int::simple-style-warning
                         :format-control "Possible optimizer infinite loop."
                         :format-arguments '())
                   form))
    (let ((*change-count* 0))
      (dolist (pass *optimization-passes*)
        (setf form (funcall pass form target-architecture))
        (when *report-after-optimize-passes*
          (let ((*report-after-optimize-passes* nil))
            (format t "After optimize pass ~S:~%" pass)
            (write (unparse-compiler-form form) :pretty t)
            (terpri))))
      (when (eql *change-count* 0)
        (return form)))))

(defun compile-lambda-1 (lambda &optional env target-architecture)
  (let ((target (c::canonicalize-target target-architecture)))
    (compile-lambda-2 (pass1-lambda lambda env) target)))

;; Parse lambda and optimize, but do not do codegen.
(defun compile-lambda-2 (form &optional target-architecture)
  ;; Don't optimize at (compiliation-speed 3).
  (let ((run-optimizations (not (eql (optimize-quality form 'compilation-speed) 3)))
        (final-simplify (member 'simplify *optimization-passes*))
        (target (c::canonicalize-target target-architecture)))
    (when c::*the-checks-types*
      (setf form (insert-type-checks form target)))
    (when run-optimizations
      (setf form (run-optimizers form target)))
    (unless run-optimizations
      (setf form (lower-keyword-arguments form target)))
    ;; Lower complex lambda lists.
    (setf form (lower-arguments form))
    ;; Lower closed-over variables.
    (setf form (lower-environment form))
    (when (and run-optimizations final-simplify)
      ;; Run a final simplify pass to kill off any useless bindings.
      (let ((*prohibit-tagbody-fusion* t))
        (declare (special *prohibit-tagbody-fusion*))
        (setf form (simplify form target))))
    ;; Make the dynamic environment explicit.
    (setf form (lower-special-bindings form))
    (when (and run-optimizations final-simplify)
      (let ((*prohibit-tagbody-fusion* t))
        (declare (special *prohibit-tagbody-fusion*))
        (setf form (simplify form target))))
    ;; Lower the complicated DX list functions.
    (setf form (lower-dynamic-extent-list form))
    form))

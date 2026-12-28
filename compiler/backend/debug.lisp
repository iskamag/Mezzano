;;;; Debug instruction related functions.

(in-package :mezzano.compiler.backend)

(defun unbox-debug-values (backend-function)
  "Replace (debug-bind var (box type value)) with (debug-bind var value type)"
  (multiple-value-bind (uses defs)
      (build-use/def-maps backend-function)
    (declare (ignore uses))
    (let ((total 0))
      (do-instructions (inst backend-function)
        (when (and (typep inst '(or
                                 debug-bind-variable-instruction
                                 debug-update-variable-instruction))
                   (typep (first (gethash (debug-value inst) defs)) 'box-instruction))
          (let ((box (first (gethash (debug-value inst) defs))))
            (incf total)
            (setf (debug-value inst) (box-source box)
                  (debug-representation inst) (box-type box)))))
      total)))

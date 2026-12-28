;;;; Basic IR analysis passes.

(in-package :mezzano.compiler.backend)

(defun set-equal (list-1 list-2)
  (and (dolist (elt list-1 t)
         (when (not (member elt list-2))
           (return nil)))
       (dolist (elt list-2 t)
         (when (not (member elt list-1))
           (return nil)))))

(defun build-use/def-maps (backend-function)
  (let ((uses (make-hash-table :test 'eq))
        (defs (make-hash-table :test 'eq)))
    (flet ((record (vreg inst table)
             ;; Each instruction is visited once, so a repeated vreg operand
             ;; within the same instruction is already at the head of the list.
             (let ((current (gethash vreg table)))
               (unless (eq (first current) inst)
                 (setf (gethash vreg table) (cons inst current))))))
      (do-instructions (inst backend-function)
        (dolist (use (instruction-inputs inst))
          (when (typep use 'virtual-register)
            (record use inst uses)))
        (dolist (def (instruction-outputs inst))
          (when (typep def 'virtual-register)
            (record def inst defs)))))
    (values uses defs)))

(defun dynamic-contours (function)
  (let ((contour (make-hash-table :test 'eq))
        (worklist (list (cons (first-instruction function) '()))))
    (loop
       (when (endp worklist)
         (return))
       (let* ((entry (pop worklist))
              (inst (car entry))
              (stack (cdr entry)))
         (setf (gethash inst contour) stack)
         (typecase inst
           (begin-nlx-instruction
            (push inst stack))
           (finish-nlx-instruction
            (assert (eql (nlx-region inst) (first stack)))
            (pop stack))
           (save-multiple-instruction
            (push inst stack))
           (restore-multiple-instruction
            (assert (eql (restore-multiple-context inst) (first stack)))
            (pop stack))
           (forget-multiple-instruction
            (assert (eql (forget-multiple-context inst) (first stack)))
            (pop stack))
           (bind-local-instruction
            (push inst stack))
           (unbind-local-instruction
            (assert (eql (unbind-local-local inst)
                         (first stack)))
            (pop stack))
           (load-local-instruction
            (assert (member (load-local-local inst) stack)))
           (store-local-instruction
            (assert (member (store-local-local inst) stack)))
           (debug-bind-variable-instruction
            (assert (not (member (debug-variable inst) stack)))
            (push (debug-variable inst) stack))
           (debug-update-variable-instruction
            (assert (member (debug-variable inst) stack)))
           (debug-unbind-variable-instruction
            (assert (eql (debug-variable inst) (first stack)))
            (pop stack)))
         (dolist (next (successors function inst))
           (multiple-value-bind (next-stack visitedp)
               (gethash next contour)
             (cond
               (visitedp
                (assert (eql stack next-stack)))
               (t
                (push (cons next stack) worklist)))))))
    contour))

;;;; SSA-related functions.

(in-package :mezzano.compiler.backend)

(defun check-jump-phis (inst)
  (let ((values (jump-values inst))
        (phis (label-phis (jump-target inst))))
    (assert (= (length values) (length phis))
            (inst)
            "Jump ~S supplies ~D value~:P for ~D phi~:P."
            inst (length values) (length phis))
    (loop for value in values
          for phi in phis
          do (assert (eql (virtual-register-kind value) (virtual-register-kind phi))
                     (inst value phi)
                     "Jump ~S passes ~S to phi ~S of a different kind." inst value phi))))

(defun check-definitions-dominate-uses (backend-function)
  "Check that all virtual-register uses are dominated by their definitions.
This only works on functions in SSA form."
  (let ((dom (mezzano.compiler.backend.dominance:compute-dominance backend-function))
        (defined (make-hash-table :test 'eq))
        (stack (make-array 128 :fill-pointer 0 :adjustable t)))
    (vector-push-extend :enter stack)
    (vector-push-extend (first-instruction backend-function) stack)
    (loop
       (when (eql (length stack) 0)
         (return))
       (let ((item (vector-pop stack))
             (tag (vector-pop stack)))
         (ecase tag
           (:exit
            (dolist (v item)
              (remhash v defined)))
           (:enter
            (let ((bb-defs '()))
              (do ((inst item (next-instruction backend-function inst)))
                  ((null inst))
                (dolist (input (instruction-inputs inst))
                  (when (typep input 'virtual-register)
                    (assert (gethash input defined) (inst)
                            "Instruction ~S uses ~S before definition."
                            inst input)))
                (dolist (output (instruction-outputs inst))
                  (when (typep output 'virtual-register)
                    (unless (gethash output defined)
                      (setf (gethash output defined) t)
                      (push output bb-defs))))
                (when (typep inst 'terminator-instruction)
                  (when (typep inst 'jump-instruction)
                    (check-jump-phis inst))
                  (return)))
              (vector-push-extend :exit stack)
              (vector-push-extend bb-defs stack)
              (dolist (child (mezzano.compiler.backend.dominance:dominator-tree-children dom item))
                (vector-push-extend :enter stack)
                (vector-push-extend child stack)))))))))

(defun check-ssa (backend-function)
  "Verify that BACKEND-FUNCTION is in SSA form.
Virtual registers must be defined exactly once.
Phi input kinds must be consistent with phi kind."
  (multiple-value-bind (uses defs)
      (build-use/def-maps backend-function)
    (declare (ignore uses))
    (maphash (lambda (def insts)
               (assert (not (endp insts)) (def)
                       "Virtual register ~S has no definitions?" def)
               (assert (endp (rest insts)) (def insts)
                       "Virtual register ~S defined by multiple instructions ~S"
                       def insts))
             defs))
  (check-definitions-dominate-uses backend-function))

(defun discover-ssa-conversion-candidates (backend-function)
  (let ((simple-transforms '())
        (full-transforms '())
        (rejected-transforms '()))
    ;; Locals that are not stored into can be trivially converted by replacing
    ;; loads with the original binding.
    ;; Locals that are stored into must undergo the full SSA conversion
    ;; algorithm. Additionally, these locals will not be transformed if
    ;; they are live over an NLX region. Phi nodes are not permitted i
    ;; NLX thunks.
    (do-instructions (inst backend-function)
      (when (typep inst 'bind-local-instruction)
        (push inst simple-transforms))
      (when (and (typep inst 'store-local-instruction)
                 (member (store-local-local inst) simple-transforms))
        (setf simple-transforms (remove (store-local-local inst)
                                        simple-transforms))
        (push (store-local-local inst) full-transforms)))
    (when (not (endp full-transforms))
      ;; Bail if there are any NLX regions in the function at all.
      (do-instructions (inst backend-function)
        (when (typep inst 'begin-nlx-instruction)
          (setf rejected-transforms full-transforms
                full-transforms '())
          (return)))
      ;; Build dynamic contours and eliminate variables live during NLX regions.
      ;; FIXME: The CFG doesn't quite represent NLX regions correctly, with
      ;; nlx-begin instructions being treated as branches to NLX targets.
      ;; Instead all call instructions within an NLX region should be treated
      ;; as branches to live NLX targets.
      #+(or)
      (let ((contours (dynamic-contours backend-function)))
        (do-instructions (inst backend-function)
          (when (typep inst 'begin-nlx-instruction)
            (let ((reject (intersection (gethash inst contours)
                                        full-transforms)))
              (setf rejected-transforms (append reject rejected-transforms)))
            (setf full-transforms (set-difference full-transforms (gethash inst contours)))))))
    (values simple-transforms
            full-transforms
            rejected-transforms)))

(defun ssa-convert-simple-locals (backend-function candidates debugp)
  "Each candidate has one definition. All loads are replaced with the bound value."
  (let ((remove-me '())
        (n-simple-loads-converted 0))
    (multiple-value-bind (uses defs)
        (build-use/def-maps backend-function)
      (declare (ignore defs))
      (do-instructions (inst backend-function)
        (cond ((and (typep inst 'load-local-instruction)
                   (member (load-local-local inst) candidates))
               (dolist (u (gethash (load-local-destination inst) uses))
                 (replace-all-registers u
                                        (lambda (reg)
                                          (cond ((eql reg (load-local-destination inst))
                                                 (bind-local-value (load-local-local inst)))
                                                (t reg)))))
               (push inst remove-me)
               (incf n-simple-loads-converted))
              ((and (typep inst 'bind-local-instruction)
                    (member inst candidates))
               (when debugp
                 (insert-before backend-function inst
                                (make-instance 'debug-bind-variable-instruction
                                               :variable (bind-local-ast inst)
                                               :value (bind-local-value inst))))
               (push inst remove-me))
              ((and (typep inst 'unbind-local-instruction)
                    (member (unbind-local-local inst) candidates))
               (when debugp
                 (insert-before backend-function inst
                                (make-instance 'debug-unbind-variable-instruction
                                               :variable (bind-local-ast (unbind-local-local inst)))))
               (push inst remove-me)))))
    (dolist (inst remove-me)
      (remove-instruction backend-function inst))
    (when (not *shut-up*)
      (format t "Converted ~D simple loads.~%" n-simple-loads-converted))
    n-simple-loads-converted))

(defun ssa-convert-locals-locate-defs (backend-function candidate-set n-candidates n-blocks)
  (let ((def-sites-map (make-hash-table :test 'eq :size (max 8 (* n-candidates 2))))
        (binding-bb-map (make-hash-table :test 'eq :size (max 8 (* n-candidates 2))))
        (bb-terminators (make-hash-table :test 'eq :size (max 8 (* n-blocks 2)))))
    ;; Locate basic blocks containing bindings, stores, and block terminators.
    (do* ((inst (first-instruction backend-function)
                (next-instruction backend-function inst))
          (current-bb inst))
         ((null inst))
      (let ((local (cond ((and (typep inst 'store-local-instruction)
                               (gethash (store-local-local inst) candidate-set))
                          (store-local-local inst))
                         ((gethash inst candidate-set)
                          (setf (gethash inst binding-bb-map) current-bb)
                          inst))))
        (when local
          ;; current-bb advances monotonically, so duplicates are always at the head.
          (unless (eq (first (gethash local def-sites-map)) current-bb)
            (push current-bb (gethash local def-sites-map)))))
      (when (typep inst 'terminator-instruction)
        (setf (gethash current-bb bb-terminators) inst
              current-bb (next-instruction backend-function inst))))
    (values binding-bb-map def-sites-map bb-terminators)))

(defun ssa-convert-one-local-phi-sites (candidate binding-bb def-sites visited phi-site-set dom dynamic-contour)
  (when (not *shut-up*)
    (format t "Def sites for ~S: ~:S~%" candidate def-sites))
  (assert binding-bb)
  (dolist (bb def-sites)
    (setf (gethash bb visited) candidate))
  (let ((phi-sites '()))
    (loop
       (when (endp def-sites)
         (return))
       (dolist (frontier (mezzano.compiler.backend.dominance:dominance-frontier dom (pop def-sites)))
         (when (and (not (eq (gethash frontier phi-site-set) candidate))
                    ;; Only care about blocks dominated by the binding.
                    (mezzano.compiler.backend.dominance:dominatep dom binding-bb frontier)
                    ;; And blocks where the variable is live on entry.
                    (member candidate (gethash frontier dynamic-contour)))
           (setf (gethash frontier phi-site-set) candidate)
           (push frontier phi-sites)
           (when (not (eq (gethash frontier visited) candidate))
             (setf (gethash frontier visited) candidate)
             (push frontier def-sites)))))
    phi-sites))

(defun ssa-convert-one-local-insert-phi-nodes (backend-function candidate bb-preds bb-terminators phi-sites)
  ;; Insert phi nodes.
  (dolist (bb phi-sites)
    (let ((phi (make-instance 'virtual-register :name `(:phi ,candidate))))
      (push phi (label-phis bb))
      ;; Update each predecessor jump.
      (dolist (pred (gethash bb bb-preds))
        (let ((term (gethash pred bb-terminators))
              (tmp (make-instance 'virtual-register)))
          (insert-before backend-function term
                         (make-instance 'load-local-instruction
                                        :local candidate
                                        :destination tmp))
          (push tmp (jump-values term))))
      ;; And insert stores after each phi.
      (insert-after backend-function bb
                    (make-instance 'store-local-instruction
                                   :local candidate
                                   :value phi)))))

(defun ssa-convert-locals-rename-values (backend-function converted-set n-converted dom debugp)
  ;; Walk the dominator tree iteratively to rename all converted locals together.
  (let ((uses (build-use/def-maps backend-function))
        (current-values (make-hash-table :test 'eq :size (max 8 (* n-converted 2))))
        (replacements (make-hash-table :test 'eq))
        (touched-instructions (make-hash-table :test 'eq))
        (remove-me '())
        (stack (list (first-instruction backend-function))))
    (flet ((rename-block (bb)
             (let ((saved '()))
               (do ((inst bb (next-instruction backend-function inst)))
                   (nil)
                 (typecase inst
                   (bind-local-instruction
                    (when (gethash inst converted-set)
                      (when debugp
                        (let ((dbg (make-instance 'debug-bind-variable-instruction
                                                  :variable (bind-local-ast inst)
                                                  :value (bind-local-value inst))))
                          (insert-after backend-function inst dbg)
                          (setf (gethash dbg touched-instructions) t)))
                      (push (cons inst (gethash inst current-values)) saved)
                      (setf (gethash inst current-values) (bind-local-value inst))
                      (push inst remove-me)))
                   (load-local-instruction
                    (let ((local (load-local-local inst)))
                      (when (gethash local converted-set)
                        (let ((new-value (gethash local current-values))
                              (load-value (load-local-destination inst)))
                          (assert new-value (local inst)
                                  "Missing SSA value for ~S at ~S" local inst)
                          (setf (gethash load-value replacements) new-value)
                          (dolist (u (gethash load-value uses))
                            (setf (gethash u touched-instructions) t))
                          (push inst remove-me)))))
                   (store-local-instruction
                    (let ((local (store-local-local inst)))
                      (when (gethash local converted-set)
                        (when debugp
                          (let ((dbg (make-instance 'debug-update-variable-instruction
                                                    :variable (bind-local-ast local)
                                                    :value (store-local-value inst))))
                            (insert-after backend-function inst dbg)
                            (setf (gethash dbg touched-instructions) t)))
                        (push (cons local (gethash local current-values)) saved)
                        (setf (gethash local current-values) (store-local-value inst))
                        (push inst remove-me))))
                   (unbind-local-instruction
                    (let ((local (unbind-local-local inst)))
                      (when (gethash local converted-set)
                        (when debugp
                          (insert-after backend-function inst
                                        (make-instance 'debug-unbind-variable-instruction
                                                       :variable (bind-local-ast local))))
                        (push (cons local (gethash local current-values)) saved)
                        (remhash local current-values)
                        (push inst remove-me)))))
                 (when (typep inst 'terminator-instruction)
                   (return)))
               (when saved
                 (push saved stack))
               (dolist (child (mezzano.compiler.backend.dominance:dominator-tree-children dom bb))
                 (push child stack)))))
      (loop while stack
            for item = (pop stack)
            do (cond ((consp item)
                      ;; Restore shadowed values on exit from a basic block.
                      (dolist (entry item)
                        (if (cdr entry)
                            (setf (gethash (car entry) current-values) (cdr entry))
                            (remhash (car entry) current-values))))
                     (t
                      (rename-block item)))))
    ;; Rewrite each affected instruction once. Jump instructions carry one
    ;; value per phi, so replacing uses separately for every load is O(N^2).
    (flet ((resolve (reg)
             (loop for next = (gethash reg replacements)
                   while next
                   do (setf reg next))
             reg))
      (maphash (lambda (inst value)
                 (declare (ignore value))
                 (replace-all-registers inst #'resolve))
               touched-instructions))
    (dolist (inst remove-me)
      (remove-instruction backend-function inst))))

(defun ssa-convert-one-local-phi-sites-valid-p (candidate phi-sites bb-preds bb-terminators)
  ;; FIXME: Critical edges will prevent phi insertion, need to break them.
  ;; Work around this by bailing out whenever a phi site's predecessor is
  ;; terminated by a non-jump.
  (dolist (bb phi-sites t)
    (check-type bb label)
    (dolist (pred (gethash bb bb-preds))
      (let ((term (gethash pred bb-terminators)))
        (when (not (typep term 'jump-instruction))
          (when (not *shut-up*)
            (format t "Bailing out of conversion for ~S due to non-jump ~S.~%"
                    candidate term))
          (return-from ssa-convert-one-local-phi-sites-valid-p nil))))))

(defun ssa-convert-locals (backend-function candidates debugp)
  (multiple-value-bind (basic-blocks bb-preds bb-succs)
      (build-cfg backend-function)
    (declare (ignore bb-succs))
    (let* ((dom (mezzano.compiler.backend.dominance:compute-dominance backend-function))
           (dynamic-contour (dynamic-contours backend-function))
           (n-candidates (length candidates))
           (n-blocks (length basic-blocks))
           (candidate-set (make-hash-table :test 'eq :size (max 8 (* n-candidates 2))))
           (converted-set (make-hash-table :test 'eq :size (max 8 (* n-candidates 2))))
           (visited (make-hash-table :test 'eq :size (max 8 n-blocks)))
           (phi-site-set (make-hash-table :test 'eq :size (max 8 n-blocks)))
           (n-converted 0))
      (dolist (candidate candidates)
        (setf (gethash candidate candidate-set) t))
      (multiple-value-bind (binding-bb-map def-sites-map bb-terminators)
          (ssa-convert-locals-locate-defs backend-function candidate-set n-candidates n-blocks)
        (dolist (candidate candidates)
          (let ((phi-sites (ssa-convert-one-local-phi-sites
                            candidate
                            (gethash candidate binding-bb-map)
                            (gethash candidate def-sites-map)
                            visited
                            phi-site-set
                            dom
                            dynamic-contour)))
            (when (not *shut-up*)
              (format t "Phi sites for ~S: ~:S~%" candidate phi-sites))
            (when (ssa-convert-one-local-phi-sites-valid-p
                   candidate phi-sites bb-preds bb-terminators)
              (ssa-convert-one-local-insert-phi-nodes
               backend-function candidate bb-preds bb-terminators phi-sites)
              (setf (gethash candidate converted-set) t)
              (incf n-converted)))))
      (when (plusp n-converted)
        (ssa-convert-locals-rename-values backend-function converted-set n-converted dom debugp))
      n-converted)))

(defun construct-ssa (backend-function)
  "Convert locals to SSA registers."
  (multiple-value-bind (simple-transforms full-transforms rejected-transforms)
      (discover-ssa-conversion-candidates backend-function)
    (when (not *shut-up*)
      (format t "Directly converting ~:S~%" simple-transforms)
      (format t "Fully converting ~:S~%" full-transforms)
      (format t "Rejected converting ~:S~%" rejected-transforms))
    (let ((debugp (emit-debug-variables-p backend-function)))
      (when (not (endp simple-transforms))
        (ssa-convert-simple-locals backend-function simple-transforms debugp))
      (when (not (endp full-transforms))
        (ssa-convert-locals backend-function full-transforms debugp)))))

(defun remove-unused-phis (backend-function)
  (multiple-value-bind (basic-blocks bb-preds bb-succs)
      (build-cfg backend-function)
    (declare (ignore basic-blocks bb-succs))
    (let ((n-removed 0)
          (use-count (make-hash-table :test 'eq))
          (labels-list '())
          (terminators (make-hash-table :test 'eq)))
      ;; Count operand occurrences exactly; repeated values in a jump's phi
      ;; vector must each count toward liveness of the defining phi.
      (do-instructions (inst backend-function)
        (dolist (input (instruction-inputs inst))
          (when (typep input 'virtual-register)
            (incf (gethash input use-count 0)))))
        ;; Collect labels and map each basic block to its terminator once.
        (do-instructions (inst backend-function)
          (when (typep inst 'label)
            (push inst labels-list))
          (when (typep inst 'terminator-instruction)
            (let ((bb inst))
              (loop
                 until (typep bb '(or label argument-setup-instruction))
                 do (setf bb (prev-instruction backend-function bb)))
              (setf (gethash bb terminators) inst))))
        ;; Remove all currently-unused phis per label in batch, repeating
        ;; until closure; removing one phi at a time is quadratic in the
        ;; number of phis attached to each edge.
        (loop
           (let ((changed nil))
             (dolist (label labels-list)
               (let ((phis (label-phis label)))
                 (when phis
                   (let ((keep-positions '())
                         (keep-phis '()))
                     (loop for phi in phis
                           for index from 0
                           do (if (plusp (gethash phi use-count 0))
                                  (progn (push index keep-positions)
                                         (push phi keep-phis))
                                  (setf changed t)))
                     (let ((removed (- (length phis) (length keep-phis))))
                       (when (plusp removed)
                         (incf n-removed removed)
                         (setf (label-phis label) (nreverse keep-phis))
                         (let* ((keep (coerce (nreverse keep-positions) 'simple-vector))
                                (keep-count (length keep)))
                           (dolist (pred (gethash label bb-preds))
                             (let* ((term (gethash pred terminators))
                                    (values (jump-values term))
                                    (new-values '())
                                    (keep-index 0)
                                    (index 0))
                               (dolist (value values)
                                 (if (and (< keep-index keep-count)
                                          (= index (svref keep keep-index)))
                                     (progn
                                       (push value new-values)
                                       (incf keep-index))
                                     (when (typep value 'virtual-register)
                                       (decf (gethash value use-count 0))))
                                 (incf index))
                               (setf (jump-values term) (nreverse new-values)))))))))))
             (unless changed
               (return))))
        n-removed)))

(defun compute-phi-webs (backend-function)
  (let ((phi-values (make-hash-table))
        (results (make-hash-table))
        (defs (nth-value 1 (build-use/def-maps backend-function))))
    (do-instructions (inst backend-function)
      (when (typep inst 'jump-instruction)
        (loop
           for value in (jump-values inst)
           for phi in (label-phis (jump-target inst))
           do
             (pushnew value (gethash phi phi-values)))))
    (loop
       for phi being the hash-keys of phi-values
       do
         (let ((visited '())
               (worklist (list phi)))
           (setf (gethash phi results) '())
           (loop
              (when (endp worklist)
                (return))
              (let ((other-phi (pop worklist)))
                (when (not (member other-phi visited))
                  (push other-phi visited)
                  (dolist (value (gethash other-phi phi-values))
                    (cond ((typep (first (gethash value defs)) 'label)
                           ;; Another phi.
                           (push value worklist))
                          (t
                           (pushnew value (gethash phi results))))))))))
    results))

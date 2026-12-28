;;;; Register allocation directly from SSA.

(in-package :mezzano.compiler.backend.register-allocator)

(deftype physical-register ()
  'keyword)

(defgeneric target-argument-registers (target))
(defgeneric target-return-register (target))
(defgeneric target-funcall-register (target))
(defgeneric target-count-register (target))

(defgeneric valid-physical-registers-for-kind (kind architecture))

(defgeneric instruction-clobbers (instruction architecture)
  (:method (i a) '()))

(defgeneric instruction-inputs-read-before-outputs-written-p (instruction architecture)
  (:method (i a) nil)
  (:method ((i ir:move-instruction) a) t)
  (:documentation "Can input and output registers share the same physical register?"))

(defgeneric adjust-register-for-vreg-width (kind physical architecture)
  (:method (k p a)
    p))

;;; Keep the phis until we know where each value lives. Walk backwards
;;; from uses to definitions to find the live inputs of each block.
;;; Within a block, collect next uses backwards, then assign registers
;;; and rewrite instructions forwards. The first incoming edge chooses
;;; the entry locations. Each edge supplies them with a parallel copy.
;;; Defer edge copies that write to the stack until we know which
;;; virtual registers share a spill slot.

(defgeneric tied-input-index (instruction)
  (:method (instruction) nil)
  (:documentation "Return the zero-based index of the input that must share the
output register, or NIL if the instruction has no such constraint."))

(defgeneric lower-tied-instruction (instruction)
  (:documentation "Rewrite INSTRUCTION in place after register allocation has
copied the tied input into the output register or reused its register."))

(defgeneric register-unit (register target)
  (:method (register target) register)
  (:documentation "Return the common physical register used to track aliases
of REGISTER, for example RCX for CL. Keep the operand width on the instruction."))

(defgeneric scalar-save-kind (target)
  (:documentation "Return the spill kind for preserving a scratch register
during a scalar floating-point stack copy. Its upper lanes may hold live
vector data."))

(defgeneric efficient-swap-instruction-p (kind target)
  (:method (kind target) nil)
  (:documentation "Return true to prefer a swap over moves through a spare
register of KIND. The allocator can always use a swap if no register is free."))

(defgeneric callee-saved-value-registers (target)
  (:method (target) '())
  (:documentation "Return the list of :VALUE registers that retain their contents
across ordinary calls, VALUES and MULTIPLE-VALUE-BIND. Functions with a non-local
exit cannot rely on these registers surviving a call."))

(defun canonicalize-nlx-values (backend-function target)
  (let ((return-reg (target-return-register target)))
    (ir:do-instructions (inst backend-function)
      (when (typep inst 'ir:nlx-entry-instruction)
        (ir:insert-after backend-function inst
                         (make-instance 'ir:move-instruction
                                        :destination (ir:nlx-entry-value inst)
                                        :source return-reg))
        (setf (ir:nlx-entry-value inst) return-reg))
      (when (typep inst 'ir:invoke-nlx-instruction)
        (ir:insert-before backend-function inst
                          (make-instance 'ir:move-instruction
                                         :destination return-reg
                                         :source (ir:invoke-nlx-value inst)))
        (setf (ir:invoke-nlx-value inst) return-reg)))))

(defstruct (ssa-value (:constructor make-ssa-value (vreg)))
  vreg
  definition
  readers
  ;; Number of the first other block with a non-debug use, in code order.
  first-external-use
  crosses-call
  ;; Local state, valid during the forward walk of one block.
  uses
  ;; Set to the current block when a successor needs this value.
  through
  register
  ;; Keep the input register even if a late output evicts this value.
  operand
  ;; A valid stack copy can coexist with a register copy.
  saved
  hint)

;; Values and blocks refer to one another. Keep diagnostics bounded even
;; when an assertion prints its arguments with *PRINT-CIRCLE* disabled.
(defmethod print-object ((object ssa-value) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (ssa-value-vreg object) stream)))

(defstruct (ssa-op (:constructor make-ssa-op (instruction inputs outputs)))
  instruction
  inputs
  outputs
  ;; Fixed inputs live on entry, including any outstanding multiple values.
  reserved
  ;; Fixed registers live on exit, and those written later in this block.
  fixed-after
  fixed-later
  next-call
  ;; Stack slots that can be reused after this instruction.
  deaths
  bindings)

(defstruct (ssa-block (:constructor make-ssa-block ()))
  number
  last-back-edge
  ops
  predecessors
  successors
  phis
  live-in
  ;; T during block ordering, then the last value traced through this block.
  visited
  multiple
  bindings
  ;; Each entry is (value location saved). An assigned entry can be empty.
  entry
  assigned
  contains-call)

(defmethod print-object ((object ssa-block) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (ssa-block-number object) stream)))

(defstruct (ssa-allocator (:constructor make-ssa-allocator (function target)))
  function
  target
  (values (make-hash-table :test 'eq))
  order
  (debug-map (make-hash-table :test 'eq))
  (spill-locations (make-hash-table :test 'eq))
  (stack-layout (make-array 8 :adjustable t :fill-pointer 0))
  pinned
  nlx
  callee-saved
  pending-edges
  scratch-slots
  block
  residents
  bindings
  layout
  instruction)

(defun ssa-operand (allocator operand)
  (typecase operand
    (ir:virtual-register
     (let ((table (ssa-allocator-values allocator)))
       (or (gethash operand table)
           (let ((value (make-ssa-value operand)))
             ;; Keep slot and edge copy order independent of hash order.
             (push value (ssa-allocator-order allocator))
             (setf (gethash operand table) value)))))
    (t operand)))

(defun ssa-value-kind (value)
  (ir:virtual-register-kind (ssa-value-vreg value)))

(defun ssa-registers (allocator value)
  (valid-physical-registers-for-kind (ssa-value-kind value) (ssa-allocator-target allocator)))

(defun collect-ssa-blocks (allocator)
  (let ((function (ssa-allocator-function allocator))
        (labels (make-hash-table :test 'eq))
        (blocks '())
        (number 0)
        (after-nlx nil)
        (block nil))
    (flet ((operand (x)
             (ssa-operand allocator x)))
      (ir:do-instructions (inst function)
        (let ((inputs (mapcar #'operand (ir:instruction-inputs inst)))
              (outputs (mapcar #'operand (ir:instruction-outputs inst))))
          ;; End the allocator's block at BEGIN-NLX. The normal path
          ;; continues at the next instruction, even without a label.
          (when (or after-nlx (typep inst '(or ir:label ir:argument-setup-instruction)))
            (setf block (make-ssa-block))
            (setf (ssa-block-number block) (incf number))
            (setf (gethash inst labels) block)
            (push block blocks)
            (when (typep inst 'ir:label)
              (setf (ssa-block-phis block) outputs)))
          (setf after-nlx (typep inst 'ir:begin-nlx-instruction))
          (when after-nlx
            (setf (ssa-allocator-nlx allocator) t))
          (when (typep inst '(or ir::base-call-instruction ir:values-instruction))
            (setf (ssa-block-contains-call block) t))
          (dolist (in inputs)
            (when (and (ssa-value-p in)
                       (not (eql (ssa-value-definition in) block)))
              (unless (or (ssa-value-first-external-use in)
                          (typep inst 'ir:debug-instruction))
                (setf (ssa-value-first-external-use in) (ssa-block-number block)))
              (unless (eql (first (ssa-value-readers in)) block)
                (push block (ssa-value-readers in)))))
          ;; Inputs precede outputs, including on the defining instruction.
          ;; A use before a local definition recorded this block as a reader.
          (dolist (out outputs)
            (when (ssa-value-p out)
              (when (ssa-value-definition out)
                (error "Multiple definitions of ~S at ~S. First defined in block ~D."
                       (ssa-value-vreg out) inst
                       (ssa-block-number (ssa-value-definition out))))
              (assert (not (eql (first (ssa-value-readers out)) block))
                      (inst out)
                      "Use of ~S before its definition at ~S."
                      (ssa-value-vreg out) inst)
              (setf (ssa-value-definition out) block)))
          (push (make-ssa-op inst inputs outputs) (ssa-block-ops block)))))
    (dolist (bb blocks)
      (let ((term (ssa-op-instruction (first (ssa-block-ops bb)))))
        (dolist (succ (ir:successors function term))
          (let ((target (gethash succ labels)))
            ;; Blocks are still in reverse instruction order. The first
            ;; backwards edge to a label is the last one in the code.
            (when (and (>= (ssa-block-number bb) (ssa-block-number target))
                       (not (ssa-block-last-back-edge target)))
              (setf (ssa-block-last-back-edge target) (ssa-block-number bb)))
            (pushnew target (ssa-block-successors bb))
            (pushnew bb (ssa-block-predecessors target)))))
      (setf (ssa-block-ops bb) (nreverse (ssa-block-ops bb))))
    ;; A call in a function with a non-local exit can clobber even the
    ;; callee-saved registers.
    (unless (ssa-allocator-nlx allocator)
      (setf (ssa-allocator-callee-saved allocator)
            (callee-saved-value-registers (ssa-allocator-target allocator))))
    (nreverse blocks)))

;;; Lexical bindings are uses independent of the computational uses. They
;;; carry the source variable and representation along with the SSA value.

(defun update-ssa-binding (bindings op)
  (let* ((inst (ssa-op-instruction op))
         (var (ir:debug-variable inst)))
    (etypecase inst
      (ir:debug-unbind-variable-instruction
       (assert (eql var (caar bindings)))
       (rest bindings))
      (ir:debug-bind-variable-instruction
       (cons (list var (first (ssa-op-inputs op)) (ir::debug-representation inst))
             bindings))
      (ir:debug-update-variable-instruction
       (loop for entry in bindings
             collect (if (eql (first entry) var)
                         (list var (first (ssa-op-inputs op)) (ir::debug-representation inst))
                         entry))))))

(defun ssa-entry-bindings (block incoming)
  ;; A variable updated by a phi has a different incoming value on each
  ;; edge. The label itself must describe the result of the parallel copy.
  (loop for op in (rest (ssa-block-ops block))
        while (typep (ssa-op-instruction op) 'ir:debug-update-variable-instruction)
        when (member (first (ssa-op-inputs op)) (ssa-block-phis block))
          do (setf incoming (update-ssa-binding incoming op)))
  incoming)

(defun order-ssa-blocks (blocks target)
  "Visit blocks from the entry using a stack. Push each block only once.
Each block follows its dominators, but a join can precede some of its
predecessors. The first incoming edge fixes the entry locations during
allocation. Later edges must supply the values in those locations."
  ;; Carry lexical bindings and multiple values together. This avoids a
  ;; separate instruction walk and a hash entry per instruction.
  (let ((pending (list (first blocks)))
        (registers (cons (target-count-register target) (target-argument-registers target)))
        (order '()))
    (setf (ssa-block-visited (first blocks)) t)
    (loop while pending
          for block = (pop pending)
          for bindings = (ssa-block-bindings block)
          for multiple = (ssa-block-multiple block)
          do (push block order)
             (dolist (entry bindings)
               (let ((value (second entry)))
                 (when (and (ssa-value-p value)
                            (not (eql (ssa-value-definition value) block)))
                   (push block (ssa-value-readers value)))))
             (dolist (op (ssa-block-ops block))
               (let ((inst (ssa-op-instruction op)))
                 (when (typep inst 'ir:debug-instruction)
                   (setf bindings (update-ssa-binding bindings op))
                   (setf (ssa-op-bindings op) bindings))
                 (when multiple
                   (setf (ssa-op-reserved op) registers))
                 (cond ((ir:consumes-multiple-p inst)
                        (assert multiple)
                        (setf multiple (ir:produces-multiple-p inst)))
                       (multiple
                        (assert (ir::multiple-value-safe-p inst target)))
                       (t
                        (setf multiple (ir:produces-multiple-p inst))))))
             (dolist (succ (ssa-block-successors block))
               (let ((incoming (ssa-entry-bindings succ bindings)))
                 (cond ((ssa-block-visited succ)
                        (assert (eql (ssa-block-multiple succ) multiple))
                        (assert (equal (ssa-block-bindings succ) incoming)))
                       (t
                        (setf (ssa-block-multiple succ) multiple)
                        (setf (ssa-block-bindings succ) incoming)
                        (setf (ssa-block-visited succ) t)
                        (push succ pending))))))
    (assert (= (length order) (length blocks)))
    (nreverse order)))

(defun compute-ssa-live-ins (allocator)
  ;; Every value has a unique definition. Propagate each use backwards
  ;; only as far as that definition. Jump arguments are reads in the
  ;; predecessor. Label parameters are definitions in the successor.
  (loop for value in (ssa-allocator-order allocator)
        for definition = (ssa-value-definition value)
        for pending = (ssa-value-readers value)
        do (assert definition (value)
                   "No definition for ~S." (ssa-value-vreg value))
           (loop while pending
                 for block = (pop pending)
                 unless (or (eql block definition)
                            (eql (ssa-block-visited block) value))
                   ;; If any path bypasses the definition, this walk
                   ;; reaches the function entry. This checks dominance
                   ;; without building a separate dominator tree.
                   do (assert (ssa-block-predecessors block) (value)
                              "Definition of ~S does not dominate all uses."
                              (ssa-value-vreg value))
                      (setf (ssa-block-visited block) value)
                      (push value (ssa-block-live-in block))
                      (dolist (pred (ssa-block-predecessors block))
                        ;; The value is live on both sides of every call
                        ;; in this predecessor, unless it starts here.
                        (when (and (ssa-block-contains-call pred)
                                   (not (eql pred definition)))
                          (setf (ssa-value-crosses-call value) t))
                        (push pred pending)))))

(defun ssa-fixed-inputs (inst target)
  (typecase inst
    (ir:return-instruction
     (list (target-return-register target)))
    ((or ir:funcall-instruction ir:funcall-multiple-instruction ir:tail-funcall-instruction)
     (cons (target-funcall-register target) (target-argument-registers target)))
    ((or ir:multiple-value-funcall-instruction ir:multiple-value-funcall-multiple-instruction)
     (list (target-funcall-register target)))
    (t
     (target-argument-registers target))))

(defun hint-ssa-inputs (op block target)
  ;; Propagate fixed uses back through a chain of tied operations.
  ;; A jump to a previously assigned header also supplies preferences
  ;; for the next iteration of a loop.
  (let ((inst (ssa-op-instruction op))
        (inputs (ssa-op-inputs op)))
    (flet ((hint (value reg)
             (when (and (ssa-value-p value) (keywordp reg))
               (setf (ssa-value-hint value) reg))))
      (typecase inst
        ((or ir::base-call-instruction ir:return-instruction ir:values-instruction)
         (loop for value in inputs
               for reg in (ssa-fixed-inputs inst target)
               do (hint value reg)))
        (ir:jump-instruction
         (let ((succ (first (ssa-block-successors block))))
           (when (and inputs (ssa-block-assigned succ))
             (loop for (phi location) in (ssa-block-entry succ)
                   when (eql (ssa-value-definition phi) succ)
                     do (hint (pop inputs) location)))))
        (t
         (let ((index (if (typep inst 'ir:move-instruction) 0 (tied-input-index inst)))
               (out (first (ssa-op-outputs op))))
           (when index
             (hint (nth index inputs) (if (ssa-value-p out) (ssa-value-hint out) out)))))))))

(defun prepare-ssa-block (allocator block)
  ;; Positions count down to the terminator. A larger number means an
  ;; earlier use. Track fixed inputs back to their physical definitions.
  (let* ((target (ssa-allocator-target allocator))
         (fixed '())
         (later '())
         (next-call nil)
         (ops (nreverse (ssa-block-ops block))))
    (dolist (succ (ssa-block-successors block))
      (dolist (value (ssa-block-live-in succ))
        (setf (ssa-value-through value) block)))
    (loop for op in ops
          for position from 0
          for inst = (ssa-op-instruction op)
          do (setf (ssa-op-fixed-after op) fixed)
             (setf (ssa-op-fixed-later op) later)
             (setf (ssa-op-next-call op) next-call)
             (typecase inst
               ((or ir::base-call-instruction ir:values-instruction)
                (setf next-call position)))
             (dolist (out (ssa-op-outputs op))
               (when (keywordp out)
                 (let ((reg (register-unit out target)))
                   (pushnew reg later)
                   (setf fixed (remove reg fixed)))))
             (dolist (in (ssa-op-inputs op))
               (cond ((ssa-value-p in)
                      (unless (ssa-value-uses in)
                        (setf (ssa-value-hint in) nil))
                      (push position (ssa-value-uses in)))
                     ((keywordp in)
                      (pushnew (register-unit in target) fixed))))
             (hint-ssa-inputs op block target)
             (setf (ssa-op-reserved op)
                   (if (ssa-op-reserved op)
                       (append fixed (ssa-op-reserved op))
                       fixed)))
    (setf (ssa-block-ops block) (nreverse ops))))

;;; Physical locations and the debugger.

(defun ssa-location (value)
  (or (ssa-value-register value)
      (progn
        (assert (ssa-value-saved value))
        (ssa-value-vreg value))))

(defun ssa-slot (allocator vreg)
  ;; Keep the virtual register as the slot name until all spills are known.
  (setf (gethash vreg (ssa-allocator-spill-locations allocator)) :pending)
  vreg)

(defun extend-ssa-frame (allocator kind)
  (let ((layout (ssa-allocator-stack-layout allocator)))
    (when (member kind '(:sse :advsimd))
      (vector-push-extend :pad layout))
    (vector-push-extend kind layout)))

(defun assign-ssa-slots (allocator blocks)
  ;; Blocks are visited after their dominators. On entry only the live
  ;; imports need to retain their slots. Assign the remaining slots to
  ;; definitions in this block, keeping raw data separate from roots.
  (let* ((slots (ssa-allocator-spill-locations allocator))
         (layout (ssa-allocator-stack-layout allocator)))
    ;; A call can leave the region without executing any of the normal
    ;; successors. Never reuse slots visible to the non-local exit.
    (dolist (vreg (ssa-allocator-pinned allocator))
      (setf (gethash vreg slots) (extend-ssa-frame allocator (ir:virtual-register-kind vreg))))
    (unless (zerop (hash-table-count slots))
      (let ((owners (make-array (* 2 (hash-table-count slots)) :initial-element nil))
            (start (length layout)))
        (dolist (block blocks)
          (dolist (value (ssa-block-live-in block))
            (let ((index (gethash (ssa-value-vreg value) slots)))
              (when index
                (assert (not (eql (aref owners index) block)))
                (setf (aref owners index) block))))
          (dolist (op (ssa-block-ops block))
            (dolist (value (ssa-op-outputs op))
              (when (and (ssa-value-p value)
                         (eql (gethash (ssa-value-vreg value) slots) :pending))
                (let* ((kind (ssa-value-kind value))
                       (index (or (loop for i from start below (length layout)
                                        when (and (eql kind (aref layout i))
                                                  (not (eql (aref owners i) block)))
                                          return i)
                                  (extend-ssa-frame allocator kind))))
                  (setf (gethash (ssa-value-vreg value) slots) index)
                  (setf (aref owners index) block))))
            ;; Release slots after this instruction. In particular, an
            ;; outgoing stack argument must survive through the call.
            (dolist (value (ssa-op-deaths op))
              (setf (aref owners (gethash (ssa-value-vreg value) slots)) nil))))))))

(defun make-ssa-debug-layout (bindings &optional entry)
  ;; The debugger and the delta encoder expect outermost bindings first.
  ;; Prefer the stable stack copy over a temporary register on reload.
  (let ((layout '()))
    (loop for (variable value repr) in bindings
          for incoming = (and entry (assoc value entry))
          for saved = (and (ssa-value-p value)
                           (if entry (third incoming) (ssa-value-saved value)))
          for location = (cond ((typep value 'ir:virtual-register) value)
                               (saved (ssa-value-vreg value))
                               (incoming (second incoming))
                               (t (ssa-location value)))
          do (push (list variable location repr) layout))
    layout))

(defun ssa-debug-layout (allocator)
  (or (ssa-allocator-layout allocator)
      (setf (ssa-allocator-layout allocator)
            (make-ssa-debug-layout (ssa-allocator-bindings allocator)))))

(defun record-ssa-layout (allocator inst &optional (layout (ssa-debug-layout allocator)))
  (when layout
    (setf (gethash inst (ssa-allocator-debug-map allocator)) layout)))

(defun ssa-debug-use-p (allocator value)
  (find value (ssa-allocator-bindings allocator) :key #'second))

(defun invalidate-ssa-debug-layout (allocator value)
  ;; Only search the bindings if we have a cached layout to invalidate.
  (when (and (ssa-allocator-layout allocator)
             (ssa-debug-use-p allocator value))
    (setf (ssa-allocator-layout allocator) nil)))

(defun ssa-live-p (allocator value)
  (or (ssa-value-uses value)
      (eql (ssa-value-through value) (ssa-allocator-block allocator))
      (ssa-debug-use-p allocator value)))

(defun ssa-copy-instruction (source destination)
  (cond ((typep source 'ir:virtual-register)
         (assert (keywordp destination))
         (make-instance 'ir:fill-instruction
                        :source source
                        :destination destination))
        ((typep destination 'ir:virtual-register)
         (make-instance 'ir:spill-instruction
                        :source source
                        :destination destination))
        (t
         (make-instance 'ir:move-instruction
                        :source source
                        :destination destination))))

(defun emit-ssa-copy (allocator source destination)
  (unless (eql source destination)
    (let ((move (ssa-copy-instruction source destination)))
      (record-ssa-layout allocator move)
      (ir:insert-before (ssa-allocator-function allocator)
                        (ssa-allocator-instruction allocator)
                        move))))

(defun save-ssa-value (allocator value)
  (unless (ssa-value-saved value)
    (emit-ssa-copy allocator (ssa-value-register value)
                   (ssa-slot allocator (ssa-value-vreg value)))
    (setf (ssa-value-saved value) t)
    (invalidate-ssa-debug-layout allocator value)))

(defun release-ssa-register (allocator value)
  (when (ssa-value-register value)
    (setf (ssa-allocator-residents allocator)
          (delete value (ssa-allocator-residents allocator)))
    (setf (ssa-value-register value) nil)
    (unless (ssa-value-saved value)
      (invalidate-ssa-debug-layout allocator value))))

(defun occupy-ssa-register (allocator value register)
  (setf (ssa-value-register value) register)
  (push value (ssa-allocator-residents allocator))
  (unless (ssa-value-saved value)
    (invalidate-ssa-debug-layout allocator value)))

(defun ssa-occupant (allocator register)
  (find register (ssa-allocator-residents allocator) :key #'ssa-value-register))

(defun evict-ssa-value (allocator value)
  (when (ssa-live-p allocator value)
    (save-ssa-value allocator value))
  (release-ssa-register allocator value))

(defun make-room-for-ssa-constant (allocator reg reserved)
  ;; Place outgoing arguments in their preferred registers before loading
  ;; a constant. This avoids a cycle of swaps just before a call.
  (let ((other (ssa-occupant allocator reg)))
    (or (not other)
        (let ((hint (ssa-value-hint other)))
          (when (and hint
                     (not (eql hint reg))
                     (not (member hint reserved))
                     (member hint (ssa-registers allocator other))
                     (make-room-for-ssa-constant allocator hint (cons reg reserved)))
            (emit-ssa-copy allocator reg hint)
            (setf (ssa-value-register other) hint)
            (setf (ssa-allocator-layout allocator) nil)
            t)))))

(defun ssa-used-across-call-p (allocator op value)
  ;; A call in a transit block, or a call before our next local use.
  ;; Positions count down to zero at the end of the block.
  (let ((call (ssa-op-next-call op)))
    (or (ssa-value-crosses-call value)
        (and call
             (or (and (ssa-value-uses value)
                      (< (first (ssa-value-uses value)) call))
                 (and (ssa-value-first-external-use value)
                      (eql (ssa-value-through value) (ssa-allocator-block allocator))))))))

(defun choose-ssa-register (allocator op value reserved)
  (let ((registers (ssa-registers allocator value))
        (hint (ssa-value-hint value))
        (free nil)
        (victim nil))
    (when (and (ssa-allocator-callee-saved allocator)
               (eql (ssa-value-kind value) :value)
               (ssa-used-across-call-p allocator op value))
      (dolist (reg (ssa-allocator-callee-saved allocator))
        (unless (or (member reg reserved)
                    (ssa-occupant allocator reg))
          (return-from choose-ssa-register reg))))
    (when (and hint (member hint registers) (not (member hint reserved)))
      (let ((other (ssa-occupant allocator hint)))
        (when (or (not other)
                  ;; An occupant needed only after a call will have to
                  ;; be spilled anyway. Use its register for the argument.
                  (and (ssa-op-next-call op)
                       (< (or (first (ssa-value-uses other)) -1)
                          (ssa-op-next-call op)))
                  (and (not (ssa-value-uses other))
                       (or (ssa-value-saved other)
                           (not (eql (ssa-value-through other) (ssa-allocator-block allocator))))))
          (when other
            (evict-ssa-value allocator other))
          (return-from choose-ssa-register hint))
        (when (and (typep (ssa-allocator-instruction allocator) 'ir:constant-instruction)
                   (make-room-for-ssa-constant allocator hint reserved))
          (return-from choose-ssa-register hint))))
    (dolist (reg registers)
      (unless (member reg reserved)
        (let ((other (ssa-occupant allocator reg)))
          ;; Avoid a later fixed definition, e.g. the shift count in RCX.
          ;; Use the register if the alternative would be to spill.
          (unless other
            (unless (member reg (ssa-op-fixed-later op))
              (return-from choose-ssa-register reg))
            (setf free reg))
          ;; Prefer a free eviction. Within each group keep the value
          ;; used soonest. Local use positions count down to zero.
          (when (and (not free)
                     (or (not victim)
                         (if (eql (ssa-value-saved other) (ssa-value-saved victim))
                             (< (or (first (ssa-value-uses other)) -1)
                                (or (first (ssa-value-uses victim)) -1))
                             (ssa-value-saved other))))
            (setf victim other)))))
    (when free
      (return-from choose-ssa-register free))
    (assert victim)
    (prog1 (ssa-value-register victim)
      (evict-ssa-value allocator victim))))

;;; A parallel copy is a list of (destination . source) pairs. Locations
;;; are physical registers or virtual registers naming stack slots.

(defun ssa-layout-before-copy (layout destination source swap)
  (if (or (find destination layout :key #'second)
          (and swap (find source layout :key #'second)))
      (loop for entry in layout
            for (variable location repr) = entry
            collect (cond ((eql location destination)
                           (list variable source repr))
                          ((and swap (eql location source))
                           (list variable destination repr))
                          (t entry)))
      layout))

(defun ssa-cycle-register (allocator destination reserved entry layout)
  ;; Use the kind of the value we are saving. DESTINATION is the final
  ;; destination of that value after the cycle has been resolved.
  ;; Without a block entry all register destinations are :VALUE arguments
  ;; or preserved values. RESERVED includes arguments already in place.
  (let* ((target (ssa-allocator-target allocator))
         (kind (if entry
                   (ssa-value-kind (first (find destination entry :key #'second)))
                   :value)))
    (unless (efficient-swap-instruction-p kind target)
      ;; All remaining sources are also destinations. Protect the full
      ;; destination state, including registers that needed no move.
      ;; Avoid introducing a callee save just to break a cycle.
      (loop with callee-saved = (callee-saved-value-registers target)
            for reg in (valid-physical-registers-for-kind kind target)
            unless (or (member reg reserved)
                       (member reg callee-saved)
                       (find reg entry :key #'second)
                       (find reg layout :key #'second))
              return reg))))

(defun resolve-ssa-copies (allocator copies layout reserved &optional entry)
  ;; Build in reverse order so that the layout at the destination can
  ;; be followed back over each move, including a temporary in a cycle.
  (let ((edits '()))
    (labels ((copy-one (src dst)
               (push (list (ssa-copy-instruction src dst) dst src) edits))
             (temporary (kind)
               (let ((tmp (make-instance 'ir:virtual-register :kind kind)))
                 (setf (gethash tmp (ssa-allocator-spill-locations allocator))
                       (extend-ssa-frame allocator kind))
                 tmp))
             (scratch-slot (kind)
               ;; These saves are local to one transfer. A cycle can
               ;; need a separate temporary while the scratch is live.
               (or (getf (ssa-allocator-scratch-slots allocator) kind)
                   (setf (getf (ssa-allocator-scratch-slots allocator) kind)
                         (temporary kind))))
             (transfer (src dst)
               (cond ((and (typep src 'ir:virtual-register)
                           (typep dst 'ir:virtual-register))
                      ;; Preserve the scratch register, including all
                      ;; lanes if a scalar and a vector share a bank.
                      (let* ((kind (ir:virtual-register-kind src))
                             (target (ssa-allocator-target allocator))
                             ;; The result count and arguments may still
                             ;; hold multiple values on this edge.
                             (scratch (find-if-not
                                       (lambda (reg)
                                         (or (eql reg (target-count-register target))
                                             (member reg (target-argument-registers target))))
                                       (valid-physical-registers-for-kind kind target)))
                             (save (scratch-slot (if (member kind '(:single-float :double-float))
                                                     (scalar-save-kind target)
                                                     kind))))
                        (copy-one scratch save)
                        (copy-one src scratch)
                        (copy-one scratch dst)
                        (copy-one save scratch)))
                     (t
                      (copy-one src dst)))))
      (loop while copies
            for ready = (find-if (lambda (copy)
                                   (not (find (car copy) copies :key #'cdr)))
                                 copies)
            do (cond (ready
                      (transfer (cdr ready) (car ready))
                      (setf copies (delete ready copies)))
                     (t
                      ;; Only disjoint cycles remain. Break a stack cycle
                      ;; at a slot so we know the width of the saved value.
                      (let* ((copy (or (find-if-not #'keywordp copies :key #'car)
                                       (first copies)))
                             (dst (car copy))
                             (src (cdr copy))
                             (reader (rassoc dst copies))
                             (temp (if (keywordp dst)
                                       (ssa-cycle-register allocator (car reader) reserved entry layout)
                                       (temporary (ir:virtual-register-kind dst)))))
                        (setf copies (delete copy copies))
                        (cond (temp
                               (transfer dst temp)
                               (transfer src dst))
                              (t
                               (push (list (make-instance 'ir:swap-instruction
                                                          :lhs dst
                                                          :rhs src)
                                           dst src t)
                                     edits)))
                        ;; Exactly one remaining copy needs the old contents
                        ;; of DST. A swap may have put them in place already.
                        (setf (cdr reader) (or temp src))
                        (when (eql (car reader) (cdr reader))
                          (setf copies (delete reader copies)))))))
      (let ((next (ssa-allocator-instruction allocator)))
        (loop for (inst dst src swap) in edits
              do (setf layout (ssa-layout-before-copy layout dst src swap))
                 (record-ssa-layout allocator inst layout)
                 (ir:insert-before (ssa-allocator-function allocator) next inst)
                 (setf next inst))))))

;;; Assign a single register state to each block. A branch has no
;;; critical edges here. Only a jump can need reconciliation.

(defun assign-ssa-entry (allocator block arguments reserved)
  (let* ((entry '())
         (used reserved)
         (end (ssa-block-last-back-edge block))
         (pressure (if end
                       (+ (length (ssa-block-live-in block))
                          (length (ssa-block-phis block)))
                       0))
         (join (rest (ssa-block-predecessors block)))
         (across-call (some #'ssa-block-contains-call (ssa-block-predecessors block))))
    (dolist (value (ssa-block-live-in block))
      ;; Across a call the incoming value is already in memory. Keep it
      ;; there at the join instead of filling it just to spill it again.
      ;; Give values kept only for debugging a stable location too.
      ;; If a live input also seeds a phi, let the phi inherit the
      ;; register. The original value can keep its slot on back edges.
      (let ((reg (ssa-value-register value))
            (saved (ssa-value-saved value)))
        (cond ((and reg
                    (ssa-value-first-external-use value)
                    (not (and join
                              (or saved
                                  ;; A value first read after a busy loop can
                                  ;; stay on the stack for all iterations.
                                  (and end
                                       (> (ssa-value-first-external-use value) end)
                                       (>= pressure (length (ssa-registers allocator value))))
                                  (and (or across-call (ssa-value-crosses-call value))
                                       (not (member reg (ssa-allocator-callee-saved allocator))))
                                  (member value arguments)))))
               (push reg used)
               (push (list value reg saved) entry))
              (t
               (unless saved
                 ;; A jump includes this spill in its parallel copy.
                 (if (typep (ssa-allocator-instruction allocator) 'ir:jump-instruction)
                     (ssa-slot allocator (ssa-value-vreg value))
                     (save-ssa-value allocator value)))
               (push (list value (ssa-value-vreg value) t) entry)))))
    (loop for phi in (ssa-block-phis block)
          for arg in arguments
          for source = (ssa-value-register arg)
          for preferred = (and (ssa-allocator-callee-saved allocator)
                               (eql (ssa-value-kind phi) :value)
                               (or across-call
                                   (ssa-block-contains-call block)
                                   (ssa-value-crosses-call phi))
                               (find-if-not (lambda (reg) (member reg used))
                                            (ssa-allocator-callee-saved allocator)))
          for reg = (or preferred
                        (and source (not (member source used)) source)
                        (find-if-not (lambda (r) (member r used))
                                     (ssa-registers allocator phi)))
          do (when reg
               (push reg used))
             (push (list phi (or reg (ssa-slot allocator (ssa-value-vreg phi))) (not reg))
                   entry))
    (setf (ssa-block-entry block) (nreverse entry))
    (setf (ssa-block-assigned block) t)))

(defun finish-ssa-edge (allocator block op)
  (let* ((inst (ssa-op-instruction op))
         (jump (typep inst 'ir:jump-instruction))
         (arguments (and jump (ssa-op-inputs op))))
    (assert (or jump (null (rest (ssa-block-predecessors block)))))
    (unless (ssa-block-assigned block)
      (assign-ssa-entry allocator block arguments (ssa-op-reserved op)))
    (when jump
      (let ((entry (ssa-block-entry block))
            (copies '()))
        (loop for (value dst) in entry
              for source = (if (eql (ssa-value-definition value) block)
                               (pop arguments)
                               value)
              for src = (ssa-location source)
              unless (or (eql dst src)
                         (and (eql dst (ssa-value-vreg source))
                              (ssa-value-saved source)))
                do (push (cons dst src) copies))
        (assert (endp arguments))
        (let ((layout (make-ssa-debug-layout (ssa-block-bindings block) entry)))
          (cond ((some (lambda (edge) (typep (car edge) 'ir:virtual-register)) copies)
                 ;; Distinct slot names can alias after frame allocation.
                 (push (list inst copies layout (ssa-op-reserved op) entry)
                       (ssa-allocator-pending-edges allocator)))
                (copies
                 (resolve-ssa-copies allocator copies layout (ssa-op-reserved op) entry)))
          (record-ssa-layout allocator inst layout)))
      (setf (ir::jump-values inst) nil))))

(defun resolve-ssa-stack-edges (allocator)
  ;; Give each physical stack slot a single name for the parallel copy.
  (when (ssa-allocator-pending-edges allocator)
    (let ((slots (ssa-allocator-spill-locations allocator))
          (names (make-array (length (ssa-allocator-stack-layout allocator))
                             :initial-element nil)))
      (flet ((location (loc)
               (if (typep loc 'ir:virtual-register)
                   (let ((i (gethash loc slots)))
                     (or (aref names i) (setf (aref names i) loc)))
                   loc)))
        (loop for (inst copies layout reserved entry) in (ssa-allocator-pending-edges allocator)
              do (setf (ssa-allocator-instruction allocator) inst)
                 (resolve-ssa-copies
                  allocator
                  (loop for (dst . src) in copies
                        for to = (location dst)
                        for from = (location src)
                        unless (eql to from)
                          collect (cons to from))
                  (loop for (var loc repr) in layout
                        collect (list var (location loc) repr))
                  reserved entry))))))

(defun enter-ssa-block (allocator block)
  (setf (ssa-allocator-block allocator) block)
  (setf (ssa-allocator-residents allocator) nil)
  (setf (ssa-allocator-bindings allocator) (ssa-block-bindings block))
  (setf (ssa-allocator-layout allocator) nil)
  (loop for (value location saved) in (ssa-block-entry block)
        do (setf (ssa-value-saved value) saved)
           (setf (ssa-value-register value) nil)
           (when (keywordp location)
             (occupy-ssa-register allocator value location))))

;;; Handle arguments and results as fixed operands, without creating
;;; intermediate virtual moves. Return the destination that the prologue
;;; must initialize. Keep NIL placeholders for discarded stack arguments
;;; so that the arguments that follow still have the right offsets.

(defun assign-ssa-arguments (allocator op)
  (let* ((inst (ssa-op-instruction op))
         (target (ssa-allocator-target allocator))
         (regs (target-argument-registers target)))
    (flet ((assign (vreg reg)
             (let ((value (ssa-operand allocator vreg)))
               (cond (reg
                      (when (ssa-live-p allocator value)
                        (occupy-ssa-register allocator value reg))
                      reg)
                     ((or (ssa-live-p allocator value)
                          (typep inst 'ir:multiple-value-bind-instruction))
                      (setf (ssa-value-saved value) t)
                      (ssa-slot allocator vreg))))))
      (typecase inst
        (ir:argument-setup-instruction
         (setf (ir:argument-setup-closure inst)
               (assign (ir:argument-setup-closure inst) (target-funcall-register target)))
         (setf (ir:argument-setup-count inst)
               (assign (ir:argument-setup-count inst) nil))
         (setf (ir:argument-setup-required inst)
               (loop for v in (ir:argument-setup-required inst) collect (assign v (pop regs))))
         (setf (ir:argument-setup-optional inst)
               (loop for v in (ir:argument-setup-optional inst) collect (assign v (pop regs))))
         (when (ir:argument-setup-rest inst)
           (setf (ir:argument-setup-rest inst)
                 (assign (ir:argument-setup-rest inst) nil))))
        (ir:multiple-value-bind-instruction
         (dolist (value (ssa-allocator-residents allocator))
           (unless (member (ssa-value-register value)
                           (ssa-allocator-callee-saved allocator))
             (evict-ssa-value allocator value)))
         (record-ssa-layout allocator inst)
         (setf (ir:multiple-value-bind-values inst)
               (loop for v in (ir:multiple-value-bind-values inst) collect (assign v (pop regs)))))))))

(defun map-argument-setup (function instruction target)
  "Call FUNCTION for each positional argument that needs code in the prologue.
Pass the destination, the caller's stack index (NIL for a register) and
the argument number to check against the count (NIL for a required argument)."
  (let ((registers (target-argument-registers target))
        (stack-index 0))
    (flet ((setup (destination optional-index)
             (cond (registers
                    (let ((reg (pop registers)))
                      (assert (eql destination reg)))
                    (when optional-index
                      (funcall function destination nil optional-index)))
                   (t
                    (when destination
                      (check-type destination ir:virtual-register)
                      (funcall function destination stack-index optional-index))
                    (incf stack-index)))))
      (dolist (arg (ir:argument-setup-required instruction))
        (setup arg nil))
      (loop for arg in (ir:argument-setup-optional instruction)
            for i from (length (ir:argument-setup-required instruction))
            do (setup arg i)))))

(defun preserve-ssa-values (allocator)
  ;; First keep values already in callee-saved registers. Use remaining
  ;; registers for live values that would otherwise require a spill.
  (let ((free (ssa-allocator-callee-saved allocator))
        (keep '()))
    (when free
      (dolist (value (ssa-allocator-residents allocator))
        (let ((reg (ssa-value-register value)))
          (when (and (member reg free)
                     (ssa-live-p allocator value))
            (push (cons value reg) keep)
            (setf free (remove reg free)))))
      (loop for value in (ssa-allocator-residents allocator)
            while free
            when (and (eql (ssa-value-kind value) :value)
                      (not (ssa-value-saved value))
                      (not (assoc value keep))
                      (or (ssa-value-uses value)
                          (and (ssa-value-first-external-use value)
                               (eql (ssa-value-through value) (ssa-allocator-block allocator)))))
              do (push (cons value (pop free)) keep)))
    keep))

(defun assign-ssa-call (allocator op)
  ;; Only callee-saved registers can keep live values across a call or VALUES.
  ;; A return or a tail jump only needs the shuffle and the count.
  ;; A tail call with stack arguments still emits a real call.
  (let* ((inst (ssa-op-instruction op))
         (target (ssa-allocator-target allocator))
         (regs (ssa-fixed-inputs inst target))
         (copies '())
         (args '()))
    (loop for value in (ssa-op-inputs op)
          for dst = (pop regs)
          for src = (ssa-location value)
          do (cond (dst
                    (unless (eql dst src)
                      (push (cons dst src) copies))
                    (push dst args))
                   (t
                    (save-ssa-value allocator value)
                    (push (ssa-value-vreg value) args))))
    (let* ((exit (and (typep inst 'ir:terminator-instruction)
                      (every #'keywordp args)))
           (keep (if (typep inst 'ir:terminator-instruction)
                     nil
                     (preserve-ssa-values allocator))))
      (dolist (value (ssa-allocator-residents allocator))
        (let ((reg (ssa-value-register value)))
          (when (and (not (assoc value keep))
                     (or (not exit)
                         (eql reg (target-count-register target))
                         (assoc reg copies)))
            (when (ssa-live-p allocator value)
              (save-ssa-value allocator value))
            (setf (ssa-value-register value) nil))))
      ;; The argument shuffle may read a callee-saved register or replace
      ;; a register that still holds the source of a save.
      (setf (ssa-allocator-residents allocator) nil)
      (loop for (value . dst) in keep
            for src = (ssa-value-register value)
            unless (eql src dst)
              do (push (cons dst src) copies)
            do (occupy-ssa-register allocator value dst)))
    (setf (ssa-allocator-layout allocator) nil)
    (when copies
      (resolve-ssa-copies allocator copies (ssa-debug-layout allocator)
                          (append (ssa-op-reserved op) args)))
    (record-ssa-layout allocator inst)
    (setf args (nreverse args))
    (typecase inst
      (ir:return-instruction
       (setf (ir:return-value inst) (first args)))
      (ir:values-instruction
       (setf (ir:values-values inst) args))
      (ir::base-call-instruction
       (setf (ir::call-involved-in-nlx inst) (ssa-allocator-nlx allocator))
       (when (typep inst '(or ir:funcall-instruction
                           ir:funcall-multiple-instruction
                           ir:tail-funcall-instruction
                           ir:multiple-value-funcall-instruction
                           ir:multiple-value-funcall-multiple-instruction))
         (setf (ir:call-function inst) (pop args)))
       (unless (typep inst '(or ir:multiple-value-funcall-instruction
                             ir:multiple-value-funcall-multiple-instruction))
         (setf (ir:call-arguments inst) args))
       (when (ssa-op-outputs op)
         (let ((result (first (ssa-op-outputs op)))
               (reg (target-return-register target)))
           (setf (ir:call-result inst) reg)
           (when (ssa-live-p allocator result)
             (occupy-ssa-register allocator result reg))))))))

;;; Allocate ordinary instructions. Keep the register of each dying
;;; input until its last instruction has been rewritten.

(defun forget-dead-ssa-inputs (allocator inputs)
  (dolist (value inputs)
    (when (and (ssa-value-p value)
               (ssa-value-register value)
               (not (ssa-live-p allocator value)))
      (setf (ssa-allocator-residents allocator)
            (delete value (ssa-allocator-residents allocator))))))

(defun assign-ssa-debug (allocator op)
  (let* ((inst (ssa-op-instruction op))
         (old (second (assoc (ir:debug-variable inst) (ssa-allocator-bindings allocator)))))
    (ir:remove-instruction (ssa-allocator-function allocator) inst)
    (setf (ssa-allocator-bindings allocator) (ssa-op-bindings op))
    (setf (ssa-allocator-layout allocator) nil)
    (when (and (ssa-value-p old)
               (not (ssa-live-p allocator old)))
      (when (ssa-value-saved old)
        (push old (ssa-op-deaths op)))
      (release-ssa-register allocator old))))

(defun overwritten-debug-value (allocator next)
  ;; At a source assignment the old value is still visible on entry
  ;; to the instruction. The next debugger location names the result.
  (when (and next
             (typep (ssa-op-instruction next) '(or ir:debug-update-variable-instruction
                                                ir:debug-unbind-variable-instruction)))
    (let* ((var (ir:debug-variable (ssa-op-instruction next)))
           (value (second (assoc var (ssa-allocator-bindings allocator)))))
      (when (and (ssa-value-p value)
                 (ssa-value-register value)
                 (null (ssa-value-uses value))
                 (not (eql (ssa-value-through value) (ssa-allocator-block allocator)))
                 (not (find value (ssa-op-bindings next) :key #'second)))
        value))))

(defun rewrite-ssa-instruction (allocator op source tied)
  (let* ((inst (ssa-op-instruction op))
         (target (ssa-allocator-target allocator))
         (move (typep inst 'ir:move-instruction))
         (lhs (first (ssa-op-inputs op)))
         (dst (first (ssa-op-outputs op)))
         ;; An in-bank move copies the whole register, including a cast
         ;; from a scalar float to a vector. Other instructions use the
         ;; operand width, e.g. S0 or D0 in place of Q0 on ARM64.
         (copy (and move
                    (if (ssa-value-p dst)
                        (member source (ssa-registers allocator dst))
                        (and (ssa-value-p lhs)
                             (member dst (ssa-registers allocator lhs)))))))
    (ir:replace-all-registers
     inst
     (lambda (reg)
       (let ((value (and (typep reg 'ir:virtual-register)
                         (gethash reg (ssa-allocator-values allocator)))))
         (cond ((ssa-value-p value)
                (let ((operand (or (ssa-value-operand value)
                                   (error "Missing register for ~S in ~S" reg inst))))
                  (if copy
                      operand
                      (adjust-register-for-vreg-width (ssa-value-kind value) operand target))))
               (t reg)))))
    (when tied
      (lower-tied-instruction inst))
    (when move
      (cond ((typep lhs 'ir:virtual-register)
             (change-class inst 'ir:fill-instruction))
            ((typep dst 'ir:virtual-register)
             (change-class inst 'ir:spill-instruction))))
    (cond ((and (typep inst 'ir:move-instruction)
                (eql (ir:move-source inst) (ir:move-destination inst)))
           (ir:remove-instruction (ssa-allocator-function allocator) inst))
          (t
           (record-ssa-layout allocator inst)))))

(defun assign-ssa-instruction (allocator op next)
  (let* ((inst (ssa-op-instruction op))
         (target (ssa-allocator-target allocator))
         (inputs (ssa-op-inputs op))
         (outputs (ssa-op-outputs op))
         (move (typep inst 'ir:move-instruction))
         (tied (tied-input-index inst))
         (late (instruction-inputs-read-before-outputs-written-p inst target))
         ;; A write to part of a physical register destroys its old
         ;; value. Keep the original width on the instruction itself.
         (clobbers (loop for reg in (instruction-clobbers inst target)
                         collect (register-unit reg target)))
         (reserved (ssa-op-reserved op))
         (fixed-outputs (loop for out in outputs
                              when (keywordp out)
                                collect (register-unit out target)))
         (written (append clobbers fixed-outputs))
         (avoid (if reserved
                    (append written reserved)
                    written)))
    ;; Fixed results and scratch registers can displace a live value.
    ;; A move into the register already holding its source needs no code.
    (dolist (reg written)
      (let ((value (ssa-occupant allocator reg)))
        (when value
          (cond ((and move (eql value (first inputs)))
                 (when (ssa-live-p allocator value)
                   (save-ssa-value allocator value)))
                ;; A dying input can stay in a late output register.
                ;; For example, MUL64 can read RDX before writing it.
                ((or (not late)
                     (member reg clobbers)
                     (not (member value inputs))
                     (ssa-live-p allocator value))
                 (when (member value inputs)
                   (save-ssa-value allocator value))
                 (evict-ssa-value allocator value))))))
    ;; Reserve all resident inputs before loading the missing ones.
    (let ((locked avoid))
      (dolist (in inputs)
        (when (and (ssa-value-p in) (ssa-value-register in))
          (push (ssa-value-register in) locked)))
      (dolist (in inputs)
        (when (and (ssa-value-p in) (not (ssa-value-register in)))
          ;; Reload a move's source directly into its fixed destination
          ;; when both sides use the same register bank.
          (let ((reg (if (and move
                              (member (first fixed-outputs) (ssa-registers allocator in)))
                         (first fixed-outputs)
                         (choose-ssa-register allocator op in locked))))
            (emit-ssa-copy allocator (ssa-location in) reg)
            (occupy-ssa-register allocator in reg)
            (push reg locked))))
      (let* ((lhs (cond (move (first inputs))
                        (tied (nth tied inputs))))
             (source (if (ssa-value-p lhs) (ssa-value-register lhs) lhs))
             (dying (and late outputs (overwritten-debug-value allocator next)))
             (can-reuse (and late
                             source
                             (not (member source (ssa-op-fixed-after op)))
                             (or (eql lhs dying)
                                 (not (ssa-value-p lhs))
                                 (not (ssa-live-p allocator lhs)))))
             ;; Preparing a tied output can write its register before
             ;; the instruction reads the other inputs. Keep them locked.
             (unavailable (cond ((or (not late) tied) locked)
                                (t avoid))))
        ;; A late result may evict a live input. That writes its spill
        ;; slot before the instruction, without changing the input bits.
        (dolist (value inputs)
          (when (ssa-value-p value)
            (setf (ssa-value-operand value) (ssa-value-register value))))
        (when late
          (forget-dead-ssa-inputs allocator inputs)
          ;; Let the result use this register, while keeping the old
          ;; location for the input debug map. A tied copy before the
          ;; instruction must leave that location intact.
          (when (and dying
                     (or (not tied)
                         (and can-reuse (eql dying lhs))))
            (setf (ssa-allocator-residents allocator)
                  (delete dying (ssa-allocator-residents allocator)))))
        (dolist (out outputs)
          (when (ssa-value-p out)
            (let ((reg (if (and can-reuse
                                (member source (ssa-registers allocator out))
                                (not (member source clobbers)))
                           source
                           (choose-ssa-register allocator op out unavailable))))
              (occupy-ssa-register allocator out reg)
              (setf (ssa-value-operand out) reg)
              (push reg unavailable)
              (when tied
                (emit-ssa-copy allocator source reg)))))
        (unless late
          (forget-dead-ssa-inputs allocator inputs))
        (rewrite-ssa-instruction allocator op source tied)
        (when (and move fixed-outputs (ssa-value-p lhs)
                   (eql source (first fixed-outputs)))
          (release-ssa-register allocator lhs))
        (forget-dead-ssa-inputs allocator outputs)))))

(defun finish-ssa-nlx (allocator block inst)
  ;; The entry thunk runs before restoring the original frame. It cannot
  ;; run a parallel copy or reload a value from that frame. Save immutable
  ;; inputs once, immediately after setting up the context. Mutable locals
  ;; already use their own slots on every store.
  (let ((next (ir:next-instruction (ssa-allocator-function allocator) inst)))
    (setf (ssa-allocator-instruction allocator) next)
    (dolist (succ (ssa-block-successors block))
      (cond ((eql (ssa-op-instruction (first (ssa-block-ops succ))) next)
             (assign-ssa-entry allocator succ nil nil))
            (t
             (assert (not (ssa-block-phis succ)))
             (dolist (value (ssa-block-live-in succ))
               (save-ssa-value allocator value)
               (pushnew (ssa-value-vreg value) (ssa-allocator-pinned allocator))
               (push (list value (ssa-value-vreg value) t) (ssa-block-entry succ)))
             (setf (ssa-block-assigned succ) t))))))

(defun save-ssa-branch-values (allocator block)
  ;; Give values that cross a call a common stack location before the
  ;; paths split. This avoids saving the same value on every path and
  ;; reloading it on a back edge just to save it again.
  (dolist (value (ssa-allocator-residents allocator))
    (when (and (not (ssa-value-saved value))
               (ssa-value-crosses-call value)
               (eql (ssa-value-through value) block)
               (not (member (ssa-value-register value) (ssa-allocator-callee-saved allocator))))
      (save-ssa-value allocator value))))

(defun allocate-ssa-block (allocator block)
  (enter-ssa-block allocator block)
  (prepare-ssa-block allocator block)
  (loop for (op next) on (ssa-block-ops block)
        for inst = (ssa-op-instruction op)
        do (setf (ssa-allocator-instruction allocator) inst)
           (when (and (typep inst 'ir:terminator-instruction)
                      (rest (ssa-block-successors block)))
             (save-ssa-branch-values allocator block))
           (dolist (value (ssa-op-inputs op))
             (when (ssa-value-p value)
               (pop (ssa-value-uses value))))
           (typecase inst
             (ir:label
              (record-ssa-layout allocator inst)
              (setf (ir:label-phis inst) nil))
             (ir:debug-instruction
              (assign-ssa-debug allocator op))
             ((or ir:argument-setup-instruction ir:multiple-value-bind-instruction)
              (assign-ssa-arguments allocator op))
             ((or ir::base-call-instruction ir:values-instruction ir:return-instruction)
              (assign-ssa-call allocator op))
             ((or ir:nlx-entry-instruction ir:nlx-entry-multiple-instruction ir:finish-nlx-instruction)
              ;; The context is only a dependency. These instructions
              ;; do not need a register to access it.
              (setf (ir:nlx-context inst) (ssa-location (first (ssa-op-inputs op))))
              (record-ssa-layout allocator inst)
              (forget-dead-ssa-inputs allocator (ssa-op-inputs op)))
             (ir:begin-nlx-instruction
              (assign-ssa-instruction allocator op nil)
              (finish-ssa-nlx allocator block inst))
             (ir:jump-instruction)
             (t
              (assign-ssa-instruction allocator op next)))
           (when (typep inst 'ir:terminator-instruction)
             (dolist (succ (ssa-block-successors block))
               (finish-ssa-edge allocator succ op)))
           (dolist (value (ssa-op-inputs op))
             (when (and (ssa-value-p value)
                        (ssa-value-saved value)
                        (not (ssa-live-p allocator value)))
               (push value (ssa-op-deaths op))))))

(defun allocate-ssa-registers (function target locals)
  (let ((allocator (make-ssa-allocator function target)))
    ;; A mutable local names a stack slot, never an SSA value. Keep
    ;; the slot as the debugger's location throughout its scope.
    (setf (ssa-allocator-pinned allocator) locals)
    (dolist (local locals)
      (setf (gethash local (ssa-allocator-values allocator)) local))
    (let ((blocks (order-ssa-blocks (collect-ssa-blocks allocator) target)))
      (compute-ssa-live-ins allocator)
      (dolist (block blocks)
        (allocate-ssa-block allocator block))
      (assign-ssa-slots allocator blocks)
      (resolve-ssa-stack-edges allocator))
    (values (ssa-allocator-debug-map allocator)
            (ssa-allocator-spill-locations allocator)
            (ssa-allocator-stack-layout allocator))))

;;;; NVMe controller driver.
;;;;
;;;; Register and doorbell MMIO are mapped uncached through the PCI BAR
;;;; mapping API. Submission/completion queues, PRP lists, and data buffers
;;;; are write-back DMA buffers. When the controller exposes a Controller
;;;; Memory Buffer, it is mapped write-combining and used for the I/O
;;;; submission queue if the controller supports submission queues in CMB.

(defpackage :mezzano.supervisor.nvme
  (:use :cl)
  (:local-nicknames (:sup :mezzano.supervisor)
                    (:pci :mezzano.supervisor.pci)
                    (:sys.int :mezzano.internals)))

(in-package :mezzano.supervisor.nvme)

;;; Controller registers.
(defconstant +nvme-reg-cap+ #x00)
(defconstant +nvme-reg-vs+ #x08)
(defconstant +nvme-reg-intms+ #x0C)
(defconstant +nvme-reg-intmc+ #x10)
(defconstant +nvme-reg-cc+ #x14)
(defconstant +nvme-reg-csts+ #x1C)
(defconstant +nvme-reg-nssr+ #x20)
(defconstant +nvme-reg-aqa+ #x24)
(defconstant +nvme-reg-asq+ #x28)
(defconstant +nvme-reg-acq+ #x30)
(defconstant +nvme-reg-cmbloc+ #x38)
(defconstant +nvme-reg-cmbsz+ #x3C)
(defconstant +nvme-reg-cmbmsc+ #x50)
(defconstant +nvme-reg-doorbell+ #x1000)

(defconstant +nvme-cc-enable+ (ash 1 0))
(defconstant +nvme-cc-iosqes+ (ash 6 16))
(defconstant +nvme-cc-iocqes+ (ash 4 20))
(defconstant +nvme-csts-rdy+ (ash 1 0))
(defconstant +nvme-csts-cfs+ (ash 1 1))

(defconstant +nvme-cap-dstrd-shift+ 32)
(defconstant +nvme-cap-mpsmin-shift+ 48)
(defconstant +nvme-cap-cmbs+ (ash 1 57))

(defconstant +nvme-cmbloc-bir-mask+ #x7)
(defconstant +nvme-cmbloc-ofst-shift+ 12)
(defconstant +nvme-cmbsz-sz-shift+ 12)
(defconstant +nvme-cmbsz-sz-mask+ #xFFFFF)
(defconstant +nvme-cmbsz-szu-shift+ 8)
(defconstant +nvme-cmbsz-szu-mask+ #xF)
(defconstant +nvme-cmbsz-sqs+ (ash 1 0))
(defconstant +nvme-cmbmsc-cre+ (ash 1 0))
(defconstant +nvme-cmbmsc-cmse+ (ash 1 1))

;;; Admin command opcodes.
(defconstant +nvme-admin-create-sq+ #x01)
(defconstant +nvme-admin-create-cq+ #x05)
(defconstant +nvme-admin-identify+ #x06)
(defconstant +nvme-admin-set-features+ #x09)

;;; Identify CNS values.
(defconstant +nvme-identify-ns+ #x00)
(defconstant +nvme-identify-ctrl+ #x01)
(defconstant +nvme-identify-ns-list+ #x02)

;;; Features.
(defconstant +nvme-feat-num-queues+ #x07)

;;; I/O command opcodes.
(defconstant +nvme-io-flush+ #x00)
(defconstant +nvme-io-write+ #x01)
(defconstant +nvme-io-read+ #x02)

(defconstant +nvme-queue-depth-limit+ 64)

(defconstant +nvme-max-transfer-cap+ (* 128 1024)
  "Upper bound on a single I/O transfer, in bytes.
One PRP list page can describe a little over 2 MiB; this cap is well below
that and bounds the per-controller transfer size from Identify Controller.")

(defconstant +nvme-prp-list-entries+ 512
  "Number of 8-byte entries in one PRP list page.")

(defconstant +nvme-poll-limit+ 100000000
  "Iteration bound for early-boot MMIO polling loops.")

(sys.int::defglobal *nvme-controllers*)

(defstruct (nvme-cmb
             (:area :wired))
  region
  physical-address
  virtual-address
  size
  sqs-p
  (owns-enable-p nil))

(defstruct (nvme-queue
             (:area :wired))
  qid
  depth
  ;; NIL when the submission queue lives in the CMB (not owned).
  sq-buffer
  sq-virt
  sq-phys
  (sq-cache-mode :write-back)
  cq-buffer
  cq-virt
  cq-phys
  (sq-tail 0)
  (cq-head 0)
  (cq-phase 1)
  (cid 0)
  ;; At most one command may be in flight per queue.
  (in-flight-p nil))

(defstruct (nvme-controller
             (:area :wired))
  pci-device
  regs
  doorbells
  (doorbell-stride 4)
  admin-queue
  io-queue
  prp-list
  prp-list-virt
  prp-list-phys
  identify-buffer
  ns-list-buffer
  msix
  irq
  irq-vector
  irq-event
  (max-transfer 4096)
  cmb
  (enabled-p nil))

(defstruct (nvme-namespace
             (:area :wired))
  controller
  nsid
  n-sectors
  sector-size)

(defun pci::nvme-initialize ()
  "Called each boot from INITIALIZE-PCI."
  (setf *nvme-controllers* '()))

(defun nvme-zero-pages (virtual-address length)
  "Zero all pages covered by [VIRTUAL-ADDRESS, VIRTUAL-ADDRESS + LENGTH).
VIRTUAL-ADDRESS must be page aligned; the last page is zeroed in full."
  (loop for offset from 0 below length by #x1000
        do (sup::zeroize-page (+ virtual-address offset))))

(defun nvme-allocate-dma-buffer (length name)
  "Allocate and zero a contiguous write-back DMA buffer, or return NIL."
  (let ((buffer (sup:make-dma-buffer length
                                     :name name
                                     :contiguous t
                                     :errorp nil)))
    (when buffer
      (nvme-zero-pages (sup:dma-buffer-virtual-address buffer) length)
      (sup:write-fence))
    buffer))

(defun nvme-log-completion-error (context status)
  (sup:debug-print-line "NVMe " context " failed: status " status
                        " SC " (ldb (byte 8 0) status)
                        " SCT " (ldb (byte 3 8) status)))

;;; MMIO helpers.

(defun nvme-reg/32 (nvme offset)
  (pci:pci-io-region/32 (nvme-controller-regs nvme) offset))

(defun (setf nvme-reg/32) (value nvme offset)
  (setf (pci:pci-io-region/32 (nvme-controller-regs nvme) offset) value))

(defun nvme-reg/64 (nvme offset)
  (pci:pci-io-region/64 (nvme-controller-regs nvme) offset))

(defun (setf nvme-reg/64) (value nvme offset)
  (setf (pci:pci-io-region/64 (nvme-controller-regs nvme) offset) value)
  value)

(defun nvme-ring-sq-doorbell (nvme queue tail)
  (setf (pci:pci-io-region/32 (nvme-controller-doorbells nvme)
                              (* (* 2 (nvme-queue-qid queue))
                                 (nvme-controller-doorbell-stride nvme)))
        tail))

(defun nvme-ring-cq-doorbell (nvme queue head)
  (setf (pci:pci-io-region/32 (nvme-controller-doorbells nvme)
                              (* (1+ (* 2 (nvme-queue-qid queue)))
                                 (nvme-controller-doorbell-stride nvme)))
        head))

;;; Queue helpers.

(defun nvme-fill-sqe (sq-virt slot opcode cid nsid prp1 prp2 cdw10 cdw11 cdw12)
  (let ((sqe (+ sq-virt (* slot 64))))
    (dotimes (i 8)
      (setf (sys.int::memref-unsigned-byte-64 (+ sqe (* i 8)) 0) 0))
    (setf (sys.int::memref-unsigned-byte-32 sqe 0)
          (logior (logand opcode #xFF) (ash (logand cid #xFFFF) 16))
          (sys.int::memref-unsigned-byte-32 (+ sqe 4) 0) (or nsid 0)
          (sys.int::memref-unsigned-byte-64 (+ sqe 24) 0) (or prp1 0)
          (sys.int::memref-unsigned-byte-64 (+ sqe 32) 0) (or prp2 0)
          (sys.int::memref-unsigned-byte-32 (+ sqe 40) 0) (or cdw10 0)
          (sys.int::memref-unsigned-byte-32 (+ sqe 44) 0) (or cdw11 0)
          (sys.int::memref-unsigned-byte-32 (+ sqe 48) 0) (or cdw12 0))))

(defun nvme-destroy-queue (queue)
  (when (nvme-queue-sq-buffer queue)
    (sup:release-dma-buffer (nvme-queue-sq-buffer queue))
    (setf (nvme-queue-sq-buffer queue) nil))
  (when (nvme-queue-cq-buffer queue)
    (sup:release-dma-buffer (nvme-queue-cq-buffer queue))
    (setf (nvme-queue-cq-buffer queue) nil))
  (values))

(defun nvme-create-queue (qid depth cmb)
  "Create queue QID with DEPTH entries.
If CMB is non-NIL and its submission queue is usable, place the submission
queue in the CMB with write-combining attributes; otherwise allocate a
write-back DMA buffer. Completion queues always use DMA buffers."
  (let* ((sq-bytes (* depth 64))
         (use-cmb (and cmb
                       (nvme-cmb-sqs-p cmb)
                       (>= (nvme-cmb-size cmb)
                           (sup::align-up sq-bytes #x1000))))
         (queue (make-nvme-queue :qid qid :depth depth)))
    (if use-cmb
        (progn
          (nvme-zero-pages (nvme-cmb-virtual-address cmb) sq-bytes)
          (sup:write-combining-fence)
          (setf (nvme-queue-sq-virt queue) (nvme-cmb-virtual-address cmb)
                (nvme-queue-sq-phys queue) (nvme-cmb-physical-address cmb)
                (nvme-queue-sq-cache-mode queue) :write-combining))
        (let ((sq (nvme-allocate-dma-buffer sq-bytes
                                            (if (zerop qid)
                                                "NVMe admin SQ"
                                                "NVMe IO SQ"))))
          (when (not sq)
            (return-from nvme-create-queue nil))
          (setf (nvme-queue-sq-buffer queue) sq
                (nvme-queue-sq-virt queue)
                (sup:dma-buffer-virtual-address sq)
                (nvme-queue-sq-phys queue)
                (sup:dma-buffer-physical-address sq)
                (nvme-queue-sq-cache-mode queue) :write-back)))
    (let ((cq (nvme-allocate-dma-buffer (* depth 16)
                                        (if (zerop qid)
                                            "NVMe admin CQ"
                                            "NVMe IO CQ"))))
      (when (not cq)
        (nvme-destroy-queue queue)
        (return-from nvme-create-queue nil))
      (setf (nvme-queue-cq-buffer queue) cq
            (nvme-queue-cq-virt queue)
            (sup:dma-buffer-virtual-address cq)
            (nvme-queue-cq-phys queue)
            (sup:dma-buffer-physical-address cq)))
    queue))

(defun nvme-queue-cq-pending-p (queue)
  (let* ((entry (+ (nvme-queue-cq-virt queue)
                   (* (nvme-queue-cq-head queue) 16)))
         (status-word (sys.int::memref-unsigned-byte-16 (+ entry 14) 0)))
    (eql (logand status-word 1) (nvme-queue-cq-phase queue))))

(defun nvme-queue-pop-completion (nvme queue)
  (let* ((head (nvme-queue-cq-head queue))
         (phase (nvme-queue-cq-phase queue))
         (entry (+ (nvme-queue-cq-virt queue) (* head 16)))
         (result (sys.int::memref-unsigned-byte-32 entry 0))
         (cid (sys.int::memref-unsigned-byte-16 (+ entry 12) 0))
         (status-word (sys.int::memref-unsigned-byte-16 (+ entry 14) 0))
         (status (ash status-word -1))
         (next (1+ head)))
    (when (>= next (nvme-queue-depth queue))
      (setf next 0
            phase (logxor phase 1)))
    (setf (nvme-queue-cq-head queue) next
          (nvme-queue-cq-phase queue) phase
          (nvme-queue-in-flight-p queue) nil)
    (nvme-ring-cq-doorbell nvme queue next)
    (values cid result status)))

(defun nvme-queue-submit (nvme queue opcode
                          &key (nsid 0) (prp1 0) (prp2 0)
                               (cdw10 0) (cdw11 0) (cdw12 0))
  "Submit one command to QUEUE and return its command identifier.
Each queue supports one command in flight at a time."
  (when (nvme-queue-in-flight-p queue)
    (error "NVMe queue ~D already has a command in flight."
           (nvme-queue-qid queue)))
  (let* ((slot (nvme-queue-sq-tail queue))
         (cid (logand (1+ (nvme-queue-cid queue)) #xFFFF))
         (new-tail (1+ slot)))
    (when (>= new-tail (nvme-queue-depth queue))
      (setf new-tail 0))
    (nvme-fill-sqe (nvme-queue-sq-virt queue) slot opcode cid nsid
                   prp1 prp2 cdw10 cdw11 cdw12)
    (setf (nvme-queue-cid queue) cid
          (nvme-queue-sq-tail queue) new-tail
          (nvme-queue-in-flight-p queue) t)
    (case (nvme-queue-sq-cache-mode queue)
      (:write-combining (sup:write-combining-fence))
      (t (sup:write-fence)))
    (nvme-ring-sq-doorbell nvme queue new-tail)
    cid))

(defun nvme-queue-complete (nvme queue cid &optional event)
  "Wait for the completion of CID on QUEUE.
Returns (VALUES OK RESULT status-field). When EVENT is non-NIL, wait for
interrupts on it instead of polling. The event is only a wakeup hint; the
completion queue entry is always the source of truth."
  (let ((spin 0))
    (loop
       (when (nvme-queue-cq-pending-p queue)
         (multiple-value-bind (completed-cid result status)
             (nvme-queue-pop-completion nvme queue)
           (when (not (eql completed-cid cid))
             (sup:debug-print-line "NVMe: completion CID mismatch on queue "
                                   (nvme-queue-qid queue)
                                   ": expected " cid " got " completed-cid)
             (return (values nil nil status)))
           (return (values (zerop status) result status))))
       (if event
           (sup:event-wait event)
           (progn
             (incf spin)
             (when (> spin +nvme-poll-limit+)
               (sup:debug-print-line "NVMe: command timeout on queue "
                                     (nvme-queue-qid queue) " cid " cid)
               (return (values nil nil 0))))))))

(defun nvme-admin-command (nvme opcode &key (nsid 0) (prp1 0) (prp2 0)
                                       (cdw10 0) (cdw11 0) (cdw12 0))
  "Submit an admin command and poll for its completion.
Returns (VALUES OK RESULT-DWORD STATUS-FIELD)."
  (let* ((queue (nvme-controller-admin-queue nvme))
         (cid (nvme-queue-submit nvme queue opcode
                                 :nsid nsid :prp1 prp1 :prp2 prp2
                                 :cdw10 cdw10 :cdw11 cdw11 :cdw12 cdw12)))
    (nvme-queue-complete nvme queue cid)))

(defun nvme-io-command (nvme opcode nsid prp1 prp2 cdw10 cdw11 cdw12)
  "Submit a command on the I/O queue and wait for completion.
Returns (VALUES OK RESULT-DWORD STATUS-FIELD)."
  (let* ((queue (nvme-controller-io-queue nvme))
         (event (and (nvme-controller-msix nvme)
                     (nvme-controller-irq-event nvme))))
    (when event
      (setf (sup:event-state event) nil))
    (let ((cid (nvme-queue-submit nvme queue opcode
                                  :nsid nsid :prp1 prp1 :prp2 prp2
                                  :cdw10 cdw10 :cdw11 cdw11 :cdw12 cdw12)))
      (nvme-queue-complete nvme queue cid event))))

;;; Namespace I/O.

(defun nvme-setup-prps (nvme phys length)
  "Return (VALUES PRP1 PRP2) describing the contiguous physical buffer
[PHYS, PHYS+LENGTH). The PRP list page is shared by the single in-flight
I/O command."
  (when (zerop length)
    (return-from nvme-setup-prps (values 0 0)))
  (let* ((first-len (min length (- 4096 (logand phys #xFFF))))
         (remaining (- length first-len))
         (next-phys (logand (+ phys first-len) (lognot #xFFF))))
    (when (zerop remaining)
      (return-from nvme-setup-prps (values phys 0)))
    (when (<= remaining 4096)
      (return-from nvme-setup-prps (values phys next-phys)))
    (let ((prp-virt (nvme-controller-prp-list-virt nvme))
          (cursor next-phys)
          (index 0))
      (loop while (plusp remaining)
            do (when (>= index +nvme-prp-list-entries+)
                 (ensure nil "NVMe transfer exceeds one PRP list page."))
               (setf (sys.int::memref-unsigned-byte-64 (+ prp-virt (* index 8)) 0)
                     cursor)
               (incf index)
               (incf cursor 4096)
               (decf remaining 4096))
      (values phys (nvme-controller-prp-list-phys nvme)))))

(defun nvme-namespace-rw (ns lba count buffer rw)
  (when (zerop count)
    (return-from nvme-namespace-rw (values t :no-error)))
  (let* ((nvme (nvme-namespace-controller ns))
         (nbytes (* count (nvme-namespace-sector-size ns)))
         (phys (- buffer sup::+physical-map-base+)))
    (multiple-value-bind (prp1 prp2)
        (nvme-setup-prps nvme phys nbytes)
      (multiple-value-bind (ok result status)
          (nvme-io-command nvme
                           (if (eql rw :read) +nvme-io-read+ +nvme-io-write+)
                           (nvme-namespace-nsid ns)
                           prp1 prp2
                           (ldb (byte 32 0) lba)
                           (ldb (byte 32 32) lba)
                           (1- count))
        (declare (ignore result))
        (if ok
            (values t :no-error)
            (progn
              (nvme-log-completion-error
               (if (eql rw :read) "namespace read" "namespace write")
               status)
              (values nil :io-error)))))))

(defun nvme-namespace-read (ns lba count buffer)
  (nvme-namespace-rw ns lba count buffer :read))

(defun nvme-namespace-write (ns lba count buffer)
  (nvme-namespace-rw ns lba count buffer :write))

(defun nvme-namespace-flush (ns)
  (let ((nvme (nvme-namespace-controller ns)))
    (multiple-value-bind (ok result status)
        (nvme-io-command nvme +nvme-io-flush+ (nvme-namespace-nsid ns)
                         0 0 0 0 0)
      (declare (ignore result))
      (if ok
          (values t :no-error)
          (progn
            (nvme-log-completion-error "namespace flush" status)
            (values nil :io-error))))))

;;; Controller initialization.

(defun nvme-wait-csts (nvme want-rdy)
  (loop with spin fixnum = 0
        for csts = (nvme-reg/32 nvme +nvme-reg-csts+)
        do (cond ((logbitp 1 csts) ; CFS
                  (return nil))
                 ((eql (logbitp 0 csts) want-rdy)
                  (return t))
                 ((> (incf spin) +nvme-poll-limit+)
                  (return nil)))))

(defun nvme-disable-controller (nvme)
  "Disable the controller and wait for CSTS.RDY to clear."
  (when (nvme-controller-regs nvme)
    (setf (nvme-reg/32 nvme +nvme-reg-cc+) 0)
    (let ((ok (nvme-wait-csts nvme nil)))
      (when ok
        (setf (nvme-controller-enabled-p nvme) nil))
      ok)))

(defun nvme-identify-controller (nvme)
  (let ((ident (nvme-controller-identify-buffer nvme)))
    (multiple-value-bind (ok result status)
        (nvme-admin-command nvme +nvme-admin-identify+
                            :prp1 (sup:dma-buffer-physical-address ident)
                            :cdw10 +nvme-identify-ctrl+)
      (declare (ignore result))
      (when (not ok)
        (nvme-log-completion-error "Identify Controller" status)
        (return-from nvme-identify-controller nil))
      (let* ((ident-virt (sup:dma-buffer-virtual-address ident))
             (mdts (sys.int::memref-unsigned-byte-8 (+ ident-virt 77) 0))
             (max-transfer (if (zerop mdts)
                               +nvme-max-transfer-cap+
                               (min +nvme-max-transfer-cap+ (ash 4096 mdts)))))
        (setf (nvme-controller-max-transfer nvme) max-transfer)
        t))))

(defun nvme-write-cmbmsc (nvme value)
  "Write the 64-bit CMBMSC register, high dword first.
Writing the high dword first lets the controller evaluate CMSE and CBA
with the complete address when only 32-bit MMIO accesses reach it."
  (setf (nvme-reg/32 nvme (+ +nvme-reg-cmbmsc+ 4)) (ldb (byte 32 32) value)
        (nvme-reg/32 nvme +nvme-reg-cmbmsc+) (ldb (byte 32 0) value)))

(defun nvme-cmb-mappable-p (physical length)
  "Return true if [PHYSICAL, PHYSICAL + LENGTH) has no conflicting direct-map
cache mode."
  (let ((type (sup:effective-memory-type :write-combining)))
    (loop for offset from 0 below length by #x1000
          for existing = (sup:physical-address-memory-type (+ physical offset))
          when (and existing (not (eql existing type)))
            do (return nil)
          finally (return t))))

(defun nvme-cmb-abort (nvme owns-enable-p bir offset size bar-size bar-base)
  (sup:debug-print-line "NVMe CMB: unusable BIR=" bir
                        " offset=" offset " size=" size
                        " bar-size=" bar-size " bar-base=" bar-base)
  (when owns-enable-p
    (nvme-write-cmbmsc nvme 0))
  nil)

(defun nvme-map-cmb (nvme)
  "Map the Controller Memory Buffer, if present, with write-combining.
Returns an NVME-CMB on success, NIL otherwise."
  (let* ((cap (nvme-reg/64 nvme +nvme-reg-cap+))
         (has-cmbs (logtest cap +nvme-cap-cmbs+))
         (cmbsz (nvme-reg/32 nvme +nvme-reg-cmbsz+))
         (wrote-cre-p nil))
    ;; NVMe 1.4 leaves CMBSZ/CMBLOC cleared until CRE is written.
    (when (and (zerop cmbsz) has-cmbs)
      (nvme-write-cmbmsc nvme +nvme-cmbmsc-cre+)
      (setf wrote-cre-p t
            cmbsz (nvme-reg/32 nvme +nvme-reg-cmbsz+)))
    (when (zerop cmbsz)
      (when wrote-cre-p
        (nvme-write-cmbmsc nvme 0))
      (when has-cmbs
        (sup:debug-print-line "NVMe CMB: CMBSZ is zero"))
      (return-from nvme-map-cmb nil))
    (let* ((szu (ldb (byte 4 +nvme-cmbsz-szu-shift+) cmbsz))
           (unit (ash 1 (+ 12 (* 4 szu))))
           (size (* unit (ldb (byte 20 +nvme-cmbsz-sz-shift+) cmbsz)))
           (cmbloc (nvme-reg/32 nvme +nvme-reg-cmbloc+))
           (bir (logand cmbloc +nvme-cmbloc-bir-mask+))
           (offset (* unit (ldb (byte 20 +nvme-cmbloc-ofst-shift+) cmbloc)))
           (bar-base (logand (pci:pci-bar (nvme-controller-pci-device nvme) bir)
                             (lognot #xF)))
           (bar-size (pci:pci-bar-size (nvme-controller-pci-device nvme) bir)))
      (when (or (zerop size)
                (zerop bar-base)
                (not bar-size)
                (> offset bar-size))
        (return-from nvme-map-cmb
          (nvme-cmb-abort nvme wrote-cre-p bir offset size bar-size bar-base)))
      (setf size (min size (- bar-size offset)))
      (when (or (zerop size)
                (not (zerop (logand size #xFFF)))
                (not (zerop (logand offset #xFFF))))
        (return-from nvme-map-cmb
          (nvme-cmb-abort nvme wrote-cre-p bir offset size bar-size bar-base)))
      (let ((physical (+ bar-base offset))
            (owns-enable-p nil))
        (when has-cmbs
          (nvme-write-cmbmsc nvme (logior +nvme-cmbmsc-cre+
                                          +nvme-cmbmsc-cmse+
                                          physical))
          (setf owns-enable-p t))
        (when (not (nvme-cmb-mappable-p physical size))
          (when owns-enable-p
            (nvme-write-cmbmsc nvme 0))
          (sup:debug-print-line "NVMe CMB: physical range conflicts with direct map")
          (return-from nvme-map-cmb nil))
        (let ((region (sup:map-physical-region physical size "NVMe CMB"
                                               :write-combining)))
          (make-nvme-cmb :region region
                         :physical-address physical
                         :virtual-address (sup:physical-region-virtual-address region)
                         :size size
                         :sqs-p (logtest cmbsz +nvme-cmbsz-sqs+)
                         :owns-enable-p owns-enable-p))))))

(defun nvme-enable-interrupts (nvme)
  (declare (mezzano.compiler::closure-allocation :wired))
  (let* ((dev (nvme-controller-pci-device nvme))
         (msix (pci:pci-enable-msix dev)))
    (when (not msix)
      (return-from nvme-enable-interrupts nil))
    (let* ((event (sup:make-event :name "NVMe IRQ"))
           (handler (lambda (interrupt-frame irq)
                      (declare (ignore interrupt-frame irq))
                      (setf (sup:event-state event) t)
                      :completed)))
      (multiple-value-bind (attachment irq vector)
          (pci:pci-configure-msix-vector msix 0 handler nvme)
        (when (not attachment)
          (pci:pci-disable-msix msix)
          (return-from nvme-enable-interrupts nil))
        (setf (nvme-controller-msix nvme) msix
              (nvme-controller-irq-event nvme) event
              (nvme-controller-irq nvme) irq
              (nvme-controller-irq-vector nvme) vector)
        t))))

(defun nvme-create-io-queue (nvme depth)
  "Create the I/O queue and configure it with the controller."
  (let ((queue (nvme-create-queue 1 depth (nvme-controller-cmb nvme))))
    (when (not queue)
      (return-from nvme-create-io-queue nil))
    (setf (nvme-controller-io-queue nvme) queue)
    ;; Request one I/O queue.
    (multiple-value-bind (ok result status)
        (nvme-admin-command nvme +nvme-admin-set-features+
                            :cdw10 +nvme-feat-num-queues+
                            :cdw11 0)
      (declare (ignore result))
      (when (not ok)
        (nvme-log-completion-error "Set Features" status)
        (return-from nvme-create-io-queue nil)))
    ;; Create I/O completion queue, qid 1, PC=1, IEN=1, vector 0.
    (multiple-value-bind (ok result status)
        (nvme-admin-command nvme +nvme-admin-create-cq+
                            :prp1 (nvme-queue-cq-phys queue)
                            :cdw10 (logior 1 (ash (1- depth) 16))
                            :cdw11 (logior 1 2))
      (declare (ignore result))
      (when (not ok)
        (nvme-log-completion-error "Create I/O CQ" status)
        (return-from nvme-create-io-queue nil)))
    ;; Create I/O submission queue, qid 1, PC=1, CQID=1.
    (multiple-value-bind (ok result status)
        (nvme-admin-command nvme +nvme-admin-create-sq+
                            :prp1 (nvme-queue-sq-phys queue)
                            :cdw10 (logior 1 (ash (1- depth) 16))
                            :cdw11 (logior 1 (ash 1 16)))
      (declare (ignore result))
      (when (not ok)
        (nvme-log-completion-error "Create I/O SQ" status)
        (return-from nvme-create-io-queue nil)))
    t))

(defun nvme-register-namespaces (nvme)
  "Identify and register all active namespaces.
Returns the number of registered namespaces, or NIL if the active namespace
list could not be identified."
  (let ((ident (nvme-controller-identify-buffer nvme))
        (ns-list (nvme-controller-ns-list-buffer nvme)))
    (multiple-value-bind (ok result status)
        (nvme-admin-command nvme +nvme-admin-identify+
                            :prp1 (sup:dma-buffer-physical-address ns-list)
                            :cdw10 +nvme-identify-ns-list+)
      (declare (ignore result))
      (when (not ok)
        (nvme-log-completion-error "Identify Namespace List" status)
        (return-from nvme-register-namespaces nil)))
    (let ((ns-list-virt (sup:dma-buffer-virtual-address ns-list))
          (ident-virt (sup:dma-buffer-virtual-address ident))
          (ident-phys (sup:dma-buffer-physical-address ident))
          (registered 0))
      (dotimes (i 1024)
        (let ((nsid (sys.int::memref-unsigned-byte-32 (+ ns-list-virt (* i 4)) 0)))
          (when (zerop nsid)
            (return))
          (multiple-value-bind (ok result)
              (nvme-admin-command nvme +nvme-admin-identify+
                                  :nsid nsid
                                  :prp1 ident-phys
                                  :cdw10 +nvme-identify-ns+)
            (declare (ignore result))
            (when ok
              (let* ((nsze (sys.int::memref-unsigned-byte-64 ident-virt 0))
                     (flbas (sys.int::memref-unsigned-byte-8 (+ ident-virt 26) 0))
                     (fmt (logand flbas #xF))
                     (lbaf (+ ident-virt 128 (* fmt 4)))
                     (ms (sys.int::memref-unsigned-byte-16 lbaf 0))
                     (lbads (sys.int::memref-unsigned-byte-8 (+ lbaf 2) 0))
                     (sector-size (ash 1 lbads)))
                (when (and (plusp nsze)
                           (zerop ms)
                           (<= 512 sector-size 4096))
                  (let ((ns (make-nvme-namespace :controller nvme
                                                 :nsid nsid
                                                 :n-sectors nsze
                                                 :sector-size sector-size)))
                    (sup:register-disk ns
                                       t
                                       nsze
                                       sector-size
                                       (max 1 (truncate (nvme-controller-max-transfer nvme)
                                                        sector-size))
                                       #'nvme-namespace-read
                                       #'nvme-namespace-write
                                       #'nvme-namespace-flush
                                       nil)
                    (incf registered))))))))
      registered)))

(defun nvme-destroy-controller (nvme)
  "Best-effort teardown of a partially initialized controller."
  (when (nvme-controller-msix nvme)
    (pci:pci-disable-msix (nvme-controller-msix nvme))
    (setf (nvme-controller-msix nvme) nil))
  (when (nvme-controller-enabled-p nvme)
    (nvme-disable-controller nvme))
  (let ((cmb (nvme-controller-cmb nvme)))
    (when cmb
      (when (and (nvme-cmb-owns-enable-p cmb)
                 (nvme-controller-regs nvme))
        (nvme-write-cmbmsc nvme 0))
      (sup:unmap-physical-region (nvme-cmb-region cmb))
      (setf (nvme-controller-cmb nvme) nil)))
  (when (nvme-controller-pci-device nvme)
    (setf (pci:pci-bus-master-enabled (nvme-controller-pci-device nvme)) nil))
  (when (nvme-controller-admin-queue nvme)
    (nvme-destroy-queue (nvme-controller-admin-queue nvme))
    (setf (nvme-controller-admin-queue nvme) nil))
  (when (nvme-controller-io-queue nvme)
    (nvme-destroy-queue (nvme-controller-io-queue nvme))
    (setf (nvme-controller-io-queue nvme) nil))
  (when (nvme-controller-prp-list nvme)
    (sup:release-dma-buffer (nvme-controller-prp-list nvme))
    (setf (nvme-controller-prp-list nvme) nil))
  (when (nvme-controller-identify-buffer nvme)
    (sup:release-dma-buffer (nvme-controller-identify-buffer nvme))
    (setf (nvme-controller-identify-buffer nvme) nil))
  (when (nvme-controller-ns-list-buffer nvme)
    (sup:release-dma-buffer (nvme-controller-ns-list-buffer nvme))
    (setf (nvme-controller-ns-list-buffer nvme) nil))
  (values))

(defun nvme-probe-controller (device)
  "Probe DEVICE and return a ready NVME-CONTROLLER, or NIL."
  (let ((nvme (make-nvme-controller))
        (successp nil))
    (setf (nvme-controller-pci-device nvme) device)
    (unwind-protect
         (block probe
           (when (logbitp 0 (pci:pci-bar device 0))
             ;; BAR0 must be MMIO.
             (return-from probe nil))
           (let ((bar-size (pci:pci-bar-size device 0)))
             (when (or (not bar-size) (< bar-size #x2000))
               (return-from probe nil)))
           ;; Map the controller register page and the doorbell page uncached.
           (setf (nvme-controller-regs nvme)
                 (pci:pci-map-bar-region device 0 0 #x1000
                                         :cache-mode :uncached
                                         :name "NVMe registers")
                 (nvme-controller-doorbells nvme)
                 (pci:pci-map-bar-region device 0 #x1000 #x1000
                                         :cache-mode :uncached
                                         :name "NVMe doorbells"))
           (pci::pci-update-command device
                                    (logior (ash 1 pci:+pci-command-bus-master+)
                                            (ash 1 pci:+pci-command-interrupt-disable+))
                                    t)
           ;; Disable the controller before configuring the admin queue.
           (when (logbitp 0 (nvme-reg/32 nvme +nvme-reg-cc+))
             (setf (nvme-controller-enabled-p nvme) t))
           (when (not (nvme-disable-controller nvme))
             (sup:debug-print-line "NVMe: controller did not become ready for initialization")
             (return-from probe nil))
           (let* ((cap (nvme-reg/64 nvme +nvme-reg-cap+))
                  (mqes (logand cap #xFFFF))
                  (dstrd (ldb (byte 4 +nvme-cap-dstrd-shift+) cap))
                  (mpsmin (ldb (byte 4 +nvme-cap-mpsmin-shift+) cap))
                  (depth (max 2 (min +nvme-queue-depth-limit+ (1+ mqes)))))
             (when (not (zerop mpsmin))
               (sup:debug-print-line "NVMe: unsupported minimum memory page size " mpsmin)
               (return-from probe nil))
             (setf (nvme-controller-doorbell-stride nvme) (ash 4 dstrd))
             (let ((admin (nvme-create-queue 0 depth nil)))
               (when (not admin)
                 (return-from probe nil))
               (setf (nvme-controller-admin-queue nvme) admin))
             (let ((ident (nvme-allocate-dma-buffer 4096 "NVMe identify")))
               (when (not ident)
                 (return-from probe nil))
               (setf (nvme-controller-identify-buffer nvme) ident))
             (let ((ns-list (nvme-allocate-dma-buffer 4096 "NVMe namespace list")))
               (when (not ns-list)
                 (return-from probe nil))
               (setf (nvme-controller-ns-list-buffer nvme) ns-list))
             ;; Admin queue attributes and base addresses.
             (setf (nvme-reg/32 nvme +nvme-reg-aqa+)
                   (logior (1- depth) (ash (1- depth) 16)))
             (setf (nvme-reg/64 nvme +nvme-reg-asq+)
                   (nvme-queue-sq-phys (nvme-controller-admin-queue nvme))
                   (nvme-reg/64 nvme +nvme-reg-acq+)
                   (nvme-queue-cq-phys (nvme-controller-admin-queue nvme)))
             ;; Enable the controller with 64-byte SQEs and 16-byte CQEs.
             (setf (nvme-reg/32 nvme +nvme-reg-cc+)
                   (logior +nvme-cc-enable+ +nvme-cc-iosqes+ +nvme-cc-iocqes+))
             (setf (nvme-controller-enabled-p nvme) t)
             (when (not (nvme-wait-csts nvme t))
               (sup:debug-print-line "NVMe: controller did not become ready")
               (return-from probe nil))
             (when (not (nvme-identify-controller nvme))
               (return-from probe nil))
             ;; PRP list page for multi-page transfers.
             (let ((prp-list (nvme-allocate-dma-buffer 4096 "NVMe PRP list")))
               (when (not prp-list)
                 (return-from probe nil))
               (setf (nvme-controller-prp-list nvme) prp-list
                     (nvme-controller-prp-list-virt nvme)
                     (sup:dma-buffer-virtual-address prp-list)
                     (nvme-controller-prp-list-phys nvme)
                     (sup:dma-buffer-physical-address prp-list)))
             ;; Enable MSI-X and wire up the interrupt handler before creating
             ;; the I/O queues so their completion queue can use vector 0.
             (when (not (nvme-enable-interrupts nvme))
               (sup:debug-print-line "NVMe: MSI-X unavailable, polling I/O completions"))
             (setf (nvme-controller-cmb nvme) (nvme-map-cmb nvme))
             (when (not (nvme-create-io-queue nvme depth))
               (return-from probe nil))
             (when (not (nvme-register-namespaces nvme))
               (return-from probe nil))
             (sup:debug-print-line "NVMe controller ready, queue depth "
                                   (nvme-queue-depth (nvme-controller-admin-queue nvme))
                                   (cond ((eql (nvme-queue-sq-cache-mode
                                                (nvme-controller-io-queue nvme))
                                               :write-combining)
                                          " CMB SQS")
                                         ((nvme-controller-cmb nvme)
                                          " CMB mapped")
                                         (t " CMB unavailable")))
             (setf *nvme-controllers*
                   (sys.int::cons-in-area nvme *nvme-controllers* :wired))
             (setf successp t)
             nvme))
      (when (not successp)
        (nvme-destroy-controller nvme)))))

(defun pci::nvme-pci-register (device)
  "Probe and initialize an NVMe controller."
  (declare (mezzano.compiler::closure-allocation :wired))
  (nvme-probe-controller device))

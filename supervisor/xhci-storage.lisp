;;;; USB mass storage, SCSI transparent command set, Bulk-Only Transport.
;;;; LUN 0, direct access media. The supervisor disk thread serializes I/O.

(in-package :mezzano.driver.usb.xhci)

(defconstant +cbw+ +wrappers+)
(defconstant +csw+ (+ +wrappers+ 64))

(defun bulk (ep offset length)
  ;; Every buffer is contained in a single page. Block event interrupts
  ;; for synchronous transfers, but still request a completion TRB.
  (let ((slot (endpoint-slot ep)))
    (submit (slot-hc slot) (slot-id slot) (endpoint-dci ep)
            (enqueue (endpoint-ring ep) (phys (slot-dma slot) offset)
                     length (logior (ash 1 10) #x224)))))

(defun clear-stall (ep)
  ;; BOT permits a STALL on the data or status phase. Clear the device's
  ;; halt, reset the xHC endpoint and skip the failed single-TRB TD.
  (let* ((slot (endpoint-slot ep))
         (hc (slot-hc slot))
         (id (slot-id slot))
         (dci (endpoint-dci ep))
         (ring (endpoint-ring ep))
         (address (logior (ash dci -1) (if (oddp dci) #x80 0))))
    (control-request slot (logior #x0102 (ash address 32)))
    (command hc 14 id 0 (ash dci 16))
    (command hc 16 id (logior (+ (ring-phys ring) (* 16 (ring-tail ring)))
                              (ring-cycle ring))
             (ash dci 16))))

(defun receive-status (ep)
  (let ((result (bulk ep +csw+ 13)))
    (when (eq result :stall)
      (clear-stall ep)
      (setf result (bulk ep +csw+ 13)))
    (when (not (eql result 0)) (fail "missing CSW"))))

(defun scsi (slot op length &optional (lba 0) (count 0))
  (let* ((dma (slot-dma slot))
         (cbw (virt dma +cbw+))
         (csw (virt dma +csw+))
         (in (slot-in slot))
         (out (slot-out slot))
         (reading (/= op #x2A))
         (tag (logand #xFFFFFFFF (1+ (slot-tag slot))))
         (short 0))
    ;; The CBW header is little endian. Clear the complete CDB, then
    ;; write the SCSI command fields in big endian order.
    (setf (slot-tag slot) tag
          (sys.int::memref-unsigned-byte-32 cbw 0) #x43425355
          (sys.int::memref-unsigned-byte-32 cbw 1) tag
          (sys.int::memref-unsigned-byte-32 cbw 2) length
          (sys.int::memref-unsigned-byte-32 cbw 3)
          (logior (if reading #x80 0) (ash (if (< op #x20) 6 10) 16) (ash op 24))
          (sys.int::memref-unsigned-byte-64 cbw 2) 0
          (sys.int::memref-unsigned-byte-64 cbw 3) 0)
    (case op
      ((#x03 #x12) (setf (sys.int::memref-unsigned-byte-8 cbw 19) length))
      (#x1A
       (setf (sys.int::memref-unsigned-byte-8 cbw 17) #x3F
             (sys.int::memref-unsigned-byte-8 cbw 19) length))
      ((#x28 #x2A)
       (dotimes (i 4)
         (setf (sys.int::memref-unsigned-byte-8 cbw (- 20 i))
               (logand #xFF (ash lba (* i -8)))))
       (setf (sys.int::memref-unsigned-byte-8 cbw 23) count)))
    (when (not (eql (bulk out +cbw+ 31) 0)) (fail "short CBW"))
    (when (plusp length)
      (let ((ep (if reading in out)))
        (setf short (bulk ep +data+ length))
        (when (eq short :stall)
          (clear-stall ep)
          (setf short length))))
    (receive-status in)
    (when (or (/= (sys.int::memref-unsigned-byte-32 csw 0) #x53425355)
              (/= (sys.int::memref-unsigned-byte-32 csw 1) tag))
      (fail "invalid CSW"))
    (case (sys.int::memref-unsigned-byte-8 csw 12)
      (0 (when (or (plusp short) (plusp (sys.int::memref-unsigned-byte-32 csw 2)))
           (fail "short SCSI data"))
         t)
      (1 nil)
      (t (fail "BOT phase error")))))

(defun transfer-sectors (slot op lba count buffer)
  (let ((data (virt (slot-dma slot) +data+)))
    (loop for n = (min count 8)
          while (plusp n)
          do (when (= op #x2A) (sys.int::%copy-words data buffer (* n 64)))
             (when (not (scsi slot op (* n 512) lba n)) (return nil))
             (when (= op #x28) (sys.int::%copy-words buffer data (* n 64)))
             (incf buffer (* n 512))
             (incf lba n)
             (decf count n)
          finally (return t))))

(defun disk-command (slot op lba count buffer)
  (when (or (slot-offline slot) (controller-failed (slot-hc slot)))
    (return-from disk-command (values nil :offline)))
  (case (catch 'xhci-failure
          (if (if (= op #x35)
                  (scsi slot op 0)
                  (transfer-sectors slot op lba count buffer))
              :success
              :check-condition))
    (:success (values t :no-error))
    (:check-condition (values nil :scsi-error))
    (t
     ;; Do not reuse the BOT rings after a transport failure.
     (setf (slot-offline slot) t)
     (values nil :io-error))))

(defun storage-read (slot lba count buffer)
  (disk-command slot #x28 lba count buffer))

(defun storage-write (slot lba count buffer)
  (disk-command slot #x2A lba count buffer))

(defun storage-flush (slot)
  (disk-command slot #x35 0 0 0))

(defun probe-storage (slot)
  (let ((data (virt (slot-dma slot) +data+)))
    (when (not (and (scsi slot #x12 36)
                    (zerop (logand #x1F (sys.int::memref-unsigned-byte-8 data 0)))))
      (fail "not a direct access disk"))
    ;; Drain unit attention and give a flash device time to become ready.
    (loop repeat 30
          when (scsi slot 0 0) return t
          do (scsi slot 3 18)
             (delay-us 100000)
          finally (fail "disk not ready"))
    (when (not (scsi slot #x25 8)) (fail "READ CAPACITY"))
    (let ((last (sup::memref-ub32/be data))
          (size (sup::memref-ub32/be (+ data 4))))
      (when (or (zerop last) (= last #xFFFFFFFF) (/= size 512)) (fail "unsupported capacity"))
      ;; MODE SENSE(6) header, device-specific parameter WP bit.
      (setf (slot-writable slot)
            (and (scsi slot #x1A 4)
                 (not (logbitp 7 (sys.int::memref-unsigned-byte-8 data 2)))
                 (scsi slot #x35 0)))
      ;; The partition scanner needs both sectors before paging is up.
      (when (not (scsi slot #x28 1024 0 2)) (fail "unreadable disk"))
      (setf (slot-sectors slot) (1+ last)))))

(defun register-storage (slot)
  (sup:debug-print-line "xHCI USB storage, last LBA " (1- (slot-sectors slot)))
  (sup:register-disk slot (slot-writable slot) (slot-sectors slot) 512 8
                     #'storage-read #'storage-write #'storage-flush nil))

;;;; Intel e1000 / e1000e Gigabit Ethernet network card driver.
;;;; Supports 8254x PCI/PCI-X, 8257x PCIe (incl. 82574L), and ICH/PCH I217/I218/I219.

(defpackage :mezzano.driver.e1000
  (:use :cl)
  (:local-nicknames (:nic :mezzano.driver.network-card)
                    (:pci :mezzano.supervisor.pci)
                    (:sup :mezzano.supervisor)
                    (:sync :mezzano.sync)
                    (:sys.int :mezzano.internals)))

(in-package :mezzano.driver.e1000)

;;; MMIO register offsets.
(defconstant +e1000-reg-ctrl+     #x0000 "Device Control")
(defconstant +e1000-reg-status+   #x0008 "Device Status")
(defconstant +e1000-reg-eecd+     #x0010 "EEPROM/Flash Control/Data")
(defconstant +e1000-reg-eerd+     #x0014 "EEPROM Read")
(defconstant +e1000-reg-ctrl-ext+ #x0018 "Extended Device Control")
(defconstant +e1000-reg-mdic+     #x0020 "MDI Control")
(defconstant +e1000-reg-icr+      #x00C0 "Interrupt Cause Read")
(defconstant +e1000-reg-itr+      #x00C4 "Interrupt Throttling Rate")
(defconstant +e1000-reg-ims+      #x00D0 "Interrupt Mask Set")
(defconstant +e1000-reg-imc+      #x00D8 "Interrupt Mask Clear")
(defconstant +e1000-reg-rctl+     #x0100 "Receive Control")
(defconstant +e1000-reg-tctl+     #x0400 "Transmit Control")
(defconstant +e1000-reg-tipg+     #x0410 "Transmit Inter-Packet Gap")
(defconstant +e1000-reg-rdbal+    #x2800 "RX Descriptor Base Low")
(defconstant +e1000-reg-rdbah+    #x2804 "RX Descriptor Base High")
(defconstant +e1000-reg-rdlen+    #x2808 "RX Descriptor Length")
(defconstant +e1000-reg-rdh+      #x2810 "RX Descriptor Head")
(defconstant +e1000-reg-rdt+      #x2818 "RX Descriptor Tail")
(defconstant +e1000-reg-rdtr+     #x2820 "RX Delay Timer")
(defconstant +e1000-reg-radv+     #x282C "RX Interrupt Absolute Delay Timer")
(defconstant +e1000-reg-tdbal+    #x3800 "TX Descriptor Base Low")
(defconstant +e1000-reg-tdbah+    #x3804 "TX Descriptor Base High")
(defconstant +e1000-reg-tdlen+    #x3808 "TX Descriptor Length")
(defconstant +e1000-reg-tdh+      #x3810 "TX Descriptor Head")
(defconstant +e1000-reg-tdt+      #x3818 "TX Descriptor Tail")
(defconstant +e1000-reg-tidv+     #x3820 "TX Interrupt Delay Value")
(defconstant +e1000-reg-txdctl+   #x3828 "TX Descriptor Control")
(defconstant +e1000-reg-tarc0+    #x3840 "TX Arbitration Count 0")
(defconstant +e1000-reg-mta+      #x5200 "Multicast Table Array (32 ICH/PCH or 128 dwords)")
(defconstant +e1000-reg-ral0+     #x5400 "Receive Address Low 0")
(defconstant +e1000-reg-rah0+     #x5404 "Receive Address High 0")
(defconstant +e1000-reg-fextnvm11+ #x5BBC "Future Extended NVM 11 (I219)")

;;; CTRL bits.
(defconstant +ctrl-lrst+    (ash 1 3))
(defconstant +ctrl-asde+    (ash 1 5))
(defconstant +ctrl-slu+     (ash 1 6))
(defconstant +ctrl-ilos+    (ash 1 7))
(defconstant +ctrl-rst+     (ash 1 26))
(defconstant +ctrl-vme+     (ash 1 30))
(defconstant +ctrl-phy-rst+ (ash 1 31))

;;; STATUS bits.
(defconstant +status-fd+      (ash 1 0))
(defconstant +status-lu+      (ash 1 1))
(defconstant +status-func-id+ (ash 1 2))

;;; EECD bits.
(defconstant +eecd-auto-rd+ (ash 1 9))

;;; CTRL_EXT bits.
(defconstant +ctrl-ext-drv-load+ (ash 1 28))

;;; TXDCTL bits (8257x / PCH): GRAN=1 (bit 24), bit 22=1, WTHRESH=1 (bit 16).
(defconstant +txdctl-e1000e-wb+ #x01410000)

;;; I219 TX-hang workaround bits (Intel I219 Spec Update / Linux e1000e).
(defconstant +fextnvm11-disable-mulr-fix+ (ash 1 13))
(defconstant +tarc0-cb-multiq-3-req+      (ash 1 28))
(defconstant +tarc0-cb-multiq-2-req+      (ash 1 29))

;;; RAH0 bits.
(defconstant +rah-av+ (ash 1 31))

;;; Interrupt bits (ICR/IMS/IMC).
(defconstant +int-txdw+   (ash 1 0))
(defconstant +int-txqe+   (ash 1 1))
(defconstant +int-lsc+    (ash 1 2))
(defconstant +int-rxdmt0+ (ash 1 4))
(defconstant +int-rxo+    (ash 1 6))
(defconstant +int-rxt0+   (ash 1 7))
(defconstant +e1000-rx-int-mask+
  (logior +int-rxt0+ +int-rxo+ +int-rxdmt0+ +int-lsc+))

;;; RCTL bits.
(defconstant +rctl-en+         (ash 1 1))
(defconstant +rctl-bam+        (ash 1 15))
(defconstant +rctl-bsize-2048+ 0)
(defconstant +rctl-secrc+      (ash 1 26))

;;; TCTL bits.
(defconstant +tctl-en+   (ash 1 1))
(defconstant +tctl-psp+  (ash 1 3))
(defconstant +tctl-ct+   (ash 15 4))
(defconstant +tctl-cold+ (ash 64 12))

;;; Standard copper TIPG: IPGT=10, IPGR1=8, IPGR2=6.
(defconstant +tipg-default+ #x0060200A)

;;; Descriptor constants.
(defconstant +e1000-mtu+ 1514)
(defconstant +e1000-buf-size+ 2048)
(defconstant +e1000-desc-size+ 16)
(defconstant +e1000-n-rx-desc+ 256)
(defconstant +e1000-n-tx-desc+ 256)
(defconstant +e1000-rx-mask+ (1- +e1000-n-rx-desc+))
(defconstant +e1000-tx-mask+ (1- +e1000-n-tx-desc+))
(defconstant +e1000-rx-batch-limit+ 64)

;;; Legacy RX descriptor status bits.
(defconstant +rxd-stat-dd+  #x01)
(defconstant +rxd-stat-eop+ #x02)

;;; Legacy TX descriptor cmd/status bits.
(defconstant +txd-cmd-eop+  #x01)
(defconstant +txd-cmd-ifcs+ #x02)
(defconstant +txd-cmd-rs+   #x08)
(defconstant +txd-stat-dd+  #x01)

;;; Device sub-family classification for register/EEPROM/quirk differences.
(defparameter *e1000-pch-device-ids*
  '(#x10EA #x10EB #x10EF #x10F0 ; 82577 / 82578
    #x1502 #x1503 ; 82579LM / 82579V
    #x153A #x153B ; I217-LM / I217-V
    #x155A #x1559 #x15A0 #x15A1 #x15A2 #x15A3 ; I218-LM / I218-V
    #x156F #x1570 #x15B7 #x15B8 #x15B9 #x15BB #x15BC #x15BD #x15BE ; I219 (1-7)
    #x15D6 #x15D7 #x15D8 #x15E3 #x15F4 #x15F9 #x15FA #x15FB #x15FC ; I219 (3-17)
    #x0D4C #x0D4D #x0D4E #x0D4F #x0D53 #x0D55 #x1A1C #x1A1D #x1A1E #x1A1F))

(defparameter *e1000-i219-device-ids*
  '(#x156F #x1570 #x15B7 #x15B8 #x15B9 #x15BB #x15BC #x15BD #x15BE
    #x15D6 #x15D7 #x15D8 #x15E3 #x15F4 #x15F9 #x15FA #x15FB #x15FC
    #x0D4C #x0D4D #x0D4E #x0D4F #x0D53 #x0D55 #x1A1C #x1A1D #x1A1E #x1A1F))

(defparameter *e1000e-device-ids*
  (append '(#x105E #x105F #x1060 ; 82571EB
            #x107D #x107E #x107F #x10B9 ; 82572EI
            #x108B #x108C #x109A ; 82573E/V/L
            #x10D3 #x10F6) ; 82574L / 82583V
          *e1000-pch-device-ids*))

;; 82541/82547 use EERD addr-shift=2 / done-bit=1 like e1000e.
(defparameter *e1000-eerd-shift2-ids*
  (append '(#x1019 #x1075 #x1076 #x107C) *e1000e-device-ids*))

;; 82543/82544 (bit-bang EECD only) and ICH/PCH (SPI flash) do not expose EERD.
(defparameter *e1000-no-eerd-ids*
  (append '(#x1004 #x1008 #x100C #x100D) *e1000-pch-device-ids*))

;; Dual-port adapters whose second function toggles bit 0 of MAC octet 5 from shared EEPROM.
(defparameter *e1000-dual-port-ids*
  '(#x1079 #x105E #x105F #x1060))

;; Devices where CTRL.ASDE (bit 5) is Reserved (MBZ).
(defparameter *e1000-no-asde-ids*
  (append '(#x10D3 #x10F6) *e1000-pch-device-ids*))

(defclass e1000 (nic:network-card)
  ((%pci-location :initarg :pci-location :accessor e1000-pci-location)
   (%device-id :initarg :device-id :accessor e1000-device-id)
   (%e1000e-p :initarg :e1000e-p :accessor e1000-e1000e-p)
   (%pch-p :initarg :pch-p :accessor e1000-pch-p)
   (%i219-p :initarg :i219-p :accessor e1000-i219-p)
   (%mmio :initarg :mmio :accessor e1000-mmio)
   (%irq :initarg :irq :accessor e1000-irq)
   (%irq-handler :initform nil :accessor e1000-irq-handler)
   (%msi-event :initform nil :accessor e1000-msi-event)
   (%msi-vector :initform nil :accessor e1000-msi-vector)
   (%mac :accessor e1000-mac :reader nic:mac-address)
   (%worker-thread :accessor e1000-worker-thread)
   (%tx-lock :accessor e1000-tx-lock)
   (%tx-free-event :accessor e1000-tx-free-event)

   (%rx-ring-phys :initform nil :accessor e1000-rx-ring-phys)
   (%rx-ring-virt :initform nil :accessor e1000-rx-ring-virt)
   (%rx-ring-pages :initform 0 :accessor e1000-rx-ring-pages)
   (%rx-buf-phys :initform nil :accessor e1000-rx-buf-phys)
   (%rx-buf-virt :initform nil :accessor e1000-rx-buf-virt)
   (%rx-buf-pages :initform 0 :accessor e1000-rx-buf-pages)
   (%rx-cur :initform 0 :accessor e1000-rx-cur)
   (%rx-dropping-p :initform nil :accessor e1000-rx-dropping-p)

   (%tx-ring-phys :initform nil :accessor e1000-tx-ring-phys)
   (%tx-ring-virt :initform nil :accessor e1000-tx-ring-virt)
   (%tx-ring-pages :initform 0 :accessor e1000-tx-ring-pages)
   (%tx-buf-phys :initform nil :accessor e1000-tx-buf-phys)
   (%tx-buf-virt :initform nil :accessor e1000-tx-buf-virt)
   (%tx-buf-pages :initform 0 :accessor e1000-tx-buf-pages)
   (%tx-head :initform 0 :accessor e1000-tx-head)
   (%tx-tail :initform 0 :accessor e1000-tx-tail)
   (%tx-used :initform 0 :accessor e1000-tx-used)
   (%tx-irq-enabled :initform nil :accessor e1000-tx-irq-enabled)

   (%rx-octets :initform 0 :accessor e1000-rx-octets)
   (%rx-packets :initform 0 :accessor e1000-rx-packets)
   (%rx-errors :initform 0 :accessor e1000-rx-errors)
   (%tx-octets :initform 0 :accessor e1000-tx-octets)
   (%tx-packets :initform 0 :accessor e1000-tx-packets)
   (%tx-errors :initform 0 :accessor e1000-tx-errors)))

(defun e1000-boot-id (nic)
  (pci:pci-device-boot-id (e1000-pci-location nic)))

(defmacro with-e1000-access ((nic &optional (inaccessible-form '(throw 'disconnect nil))) &body body)
  `(sup:with-device-access ((e1000-boot-id ,nic) ,inaccessible-form)
     ,@body))

(declaim (inline e1000-reg/32 (setf e1000-reg/32) e1000-flush))
(defun e1000-reg/32 (nic reg)
  (pci:pci-io-region/le32 (e1000-mmio nic) reg))
(defun (setf e1000-reg/32) (value nic reg)
  (setf (pci:pci-io-region/le32 (e1000-mmio nic) reg) value))
(defun e1000-flush (nic)
  ;; Read STATUS to flush posted PCIe MMIO writes.
  (e1000-reg/32 nic +e1000-reg-status+))

(defun e1000-alloc-dma (n-bytes)
  (let* ((n-pages (ceiling n-bytes sup::+4k-page-size+))
         (frame (sup::allocate-physical-pages n-pages)))
    (when (not frame)
      (return-from e1000-alloc-dma (values nil nil 0)))
    (let* ((phys (* frame sup::+4k-page-size+))
           (virt (sup::convert-to-pmap-address phys)))
      (dotimes (i (truncate (* n-pages sup::+4k-page-size+) 8))
        (setf (sys.int::memref-unsigned-byte-64 virt i) 0))
      (values phys virt n-pages))))

(defun e1000-stop-hardware (nic)
  "Mask IRQs and stop RX/TX DMA engines. Caller must hold TX lock and device access."
  (setf (e1000-reg/32 nic +e1000-reg-imc+) #xFFFFFFFF
        (e1000-reg/32 nic +e1000-reg-rctl+) 0
        (e1000-reg/32 nic +e1000-reg-tctl+) 0)
  (e1000-flush nic)
  (setf (e1000-reg/32 nic +e1000-reg-ctrl+)
        (logior (e1000-reg/32 nic +e1000-reg-ctrl+) +ctrl-rst+))
  (e1000-flush nic)
  (sleep 0.01)
  (setf (e1000-reg/32 nic +e1000-reg-imc+) #xFFFFFFFF)
  (e1000-reg/32 nic +e1000-reg-icr+)
  (e1000-flush nic))

(defun e1000-release-dma (nic)
  ;; Stop DMA under TX lock before releasing physical pages on same-boot detach.
  (sup:with-mutex ((e1000-tx-lock nic))
    (with-e1000-access (nic nil)
      (e1000-stop-hardware nic)
      (flet ((rel (phys pages)
               (when (and phys (plusp pages))
                 (sup::release-physical-pages (truncate phys sup::+4k-page-size+) pages))))
        (let ((rx-rp (e1000-rx-ring-phys nic)) (rx-rpg (e1000-rx-ring-pages nic))
              (rx-bp (e1000-rx-buf-phys nic))  (rx-bpg (e1000-rx-buf-pages nic))
              (tx-rp (e1000-tx-ring-phys nic)) (tx-rpg (e1000-tx-ring-pages nic))
              (tx-bp (e1000-tx-buf-phys nic))  (tx-bpg (e1000-tx-buf-pages nic)))
          (setf (e1000-rx-ring-phys nic) nil (e1000-rx-ring-virt nic) nil (e1000-rx-ring-pages nic) 0
                (e1000-rx-buf-phys nic) nil  (e1000-rx-buf-virt nic) nil  (e1000-rx-buf-pages nic) 0
                (e1000-tx-ring-phys nic) nil (e1000-tx-ring-virt nic) nil (e1000-tx-ring-pages nic) 0
                (e1000-tx-buf-phys nic) nil  (e1000-tx-buf-virt nic) nil  (e1000-tx-buf-pages nic) 0)
          (rel rx-rp rx-rpg)
          (rel rx-bp rx-bpg)
          (rel tx-rp tx-rpg)
          (rel tx-bp tx-bpg))))))

(defun e1000-read-eeprom (nic addr)
  (when (member (e1000-device-id nic) *e1000-no-eerd-ids*)
    (return-from e1000-read-eeprom nil))
  (let* ((shift2 (member (e1000-device-id nic) *e1000-eerd-shift2-ids*))
         (addr-shift (if shift2 2 8))
         (done-bit (if shift2 1 4)))
    (setf (e1000-reg/32 nic +e1000-reg-eerd+)
          (logior 1 (ash addr addr-shift)))
    (dotimes (i 10000 nil)
      (let ((val (e1000-reg/32 nic +e1000-reg-eerd+)))
        (when (logbitp done-bit val)
          (return (ldb (byte 16 16) val)))))))

(defun e1000-valid-mac-p (mac)
  (and (integerp mac)
       (not (zerop mac))
       (not (eql mac #xFFFFFFFFFFFF))
       ;; Reject multicast MAC (LSB of first octet = 1).
       (zerop (logand mac 1))))

(defun e1000-read-ral-mac (nic)
  (let* ((ral (e1000-reg/32 nic +e1000-reg-ral0+))
         (rah (e1000-reg/32 nic +e1000-reg-rah0+))
         (mac (logior ral (ash (ldb (byte 16 0) rah) 32))))
    (when (and (logtest rah +rah-av+)
               (e1000-valid-mac-p mac))
      mac)))

(defun e1000-program-mac (nic mac)
  (setf (e1000-reg/32 nic +e1000-reg-ral0+) (ldb (byte 32 0) mac)
        (e1000-reg/32 nic +e1000-reg-rah0+) (logior +rah-av+ (ldb (byte 16 32) mac)))
  (e1000-flush nic))

(defun e1000-read-mac (nic saved-mac)
  ;; Prefer post-reset RAL0/RAH0, then pre-reset BIOS/NVM RAL0/RAH0, then EEPROM.
  (let ((mac (or (e1000-read-ral-mac nic) saved-mac)))
    (when (e1000-valid-mac-p mac)
      (e1000-program-mac nic mac)
      (return-from e1000-read-mac mac)))
  (let ((w0 (e1000-read-eeprom nic 0))
        (w1 (e1000-read-eeprom nic 1))
        (w2 (e1000-read-eeprom nic 2)))
    (when (and w0 w1 w2)
      (let ((mac (logior w0 (ash w1 16) (ash w2 32))))
        ;; Dual-port adapters share one EEPROM; toggle bit 0 of octet 5 on LAN B.
        (when (and (member (e1000-device-id nic) *e1000-dual-port-ids*)
                   (logtest (e1000-reg/32 nic +e1000-reg-status+) +status-func-id+))
          (setf mac (logxor mac (ash 1 40))))
        (when (e1000-valid-mac-p mac)
          (e1000-program-mac nic mac)
          (return-from e1000-read-mac mac)))))
  nil)

(defun e1000-reset-and-configure (nic)
  ;; Save BIOS-loaded MAC from RAL0/RAH0 before reset (vital on Intel PCH I217/I218/I219).
  (let ((saved-mac (e1000-read-ral-mac nic)))
    ;; Mask and clear all interrupts.
    (setf (e1000-reg/32 nic +e1000-reg-imc+) #xFFFFFFFF)
    (e1000-reg/32 nic +e1000-reg-icr+)
    (e1000-flush nic)
    ;; Stop RX and TX before reset.
    (setf (e1000-reg/32 nic +e1000-reg-rctl+) 0
          (e1000-reg/32 nic +e1000-reg-tctl+) 0)
    (e1000-flush nic)
    ;; Issue global MAC reset.
    (let ((ctrl (e1000-reg/32 nic +e1000-reg-ctrl+)))
      (setf (e1000-reg/32 nic +e1000-reg-ctrl+) (logior ctrl +ctrl-rst+)))
    (sleep 0.02)
    (loop repeat 100
          do (when (zerop (logand (e1000-reg/32 nic +e1000-reg-ctrl+) +ctrl-rst+))
               (return))
             (sleep 0.005)
          finally (sup:debug-print-line "e1000 reset timed out!")
                  (return-from e1000-reset-and-configure nil))
    ;; Wait for NVM auto-read completion on non-PCH chips before reading RAL0/RAH0.
    (when (not (e1000-pch-p nic))
      (loop repeat 20
            until (logtest (e1000-reg/32 nic +e1000-reg-eecd+) +eecd-auto-rd+)
            do (sleep 0.002)))
    ;; Re-mask interrupts after reset.
    (setf (e1000-reg/32 nic +e1000-reg-imc+) #xFFFFFFFF)
    (e1000-reg/32 nic +e1000-reg-icr+)
    ;; Bring link up, clear link-reset/VLAN/invert-LOS/PHY-reset bits.
    ;; Set ASDE only on chips where bit 5 is defined (MBZ on 82574L and PCH).
    (let* ((ctrl (e1000-reg/32 nic +e1000-reg-ctrl+))
           (asde (if (member (e1000-device-id nic) *e1000-no-asde-ids*) 0 +ctrl-asde+)))
      (setf ctrl (logandc2 (logior ctrl +ctrl-slu+ asde)
                           (logior +ctrl-lrst+ +ctrl-ilos+ +ctrl-vme+ +ctrl-phy-rst+)))
      (setf (e1000-reg/32 nic +e1000-reg-ctrl+) ctrl))
    ;; Signal OS driver ownership to Intel ME / manageability firmware on e1000e/PCH.
    (when (e1000-e1000e-p nic)
      (setf (e1000-reg/32 nic +e1000-reg-ctrl-ext+)
            (logior (e1000-reg/32 nic +e1000-reg-ctrl-ext+) +ctrl-ext-drv-load+)))
    ;; Intel I219 TX-hang workarounds (Linux e1000e: FEXTNVM11 MULR fix + TARC(0) 2-req cap).
    (when (e1000-i219-p nic)
      (setf (e1000-reg/32 nic +e1000-reg-fextnvm11+)
            (logior (e1000-reg/32 nic +e1000-reg-fextnvm11+) +fextnvm11-disable-mulr-fix+))
      (let ((tarc0 (e1000-reg/32 nic +e1000-reg-tarc0+)))
        (setf (e1000-reg/32 nic +e1000-reg-tarc0+)
              (logior (logandc2 tarc0 +tarc0-cb-multiq-3-req+) +tarc0-cb-multiq-2-req+))))
    (e1000-flush nic)
    ;; Read/restore MAC address and ensure RAL0/RAH0 + AV is programmed.
    (let ((mac (e1000-read-mac nic saved-mac)))
      (when (not mac)
        (sup:debug-print-line "e1000 failed to read MAC address")
        (return-from e1000-reset-and-configure nil))
      (setf (e1000-mac nic) mac))
    ;; Clear Multicast Table Array (32 dwords on ICH/PCH, 128 on discrete 8254x/8257x).
    (dotimes (i (if (e1000-pch-p nic) 32 128))
      (setf (e1000-reg/32 nic (+ +e1000-reg-mta+ (* i 4))) 0))
    ;; Populate RX descriptor ring.
    (let ((rx-ring-virt (e1000-rx-ring-virt nic))
          (rx-buf-phys (e1000-rx-buf-phys nic)))
      (dotimes (i +e1000-n-rx-desc+)
        (let ((desc (+ rx-ring-virt (* i +e1000-desc-size+))))
          (setf (sys.int::memref-unsigned-byte-64 desc 0) (+ rx-buf-phys (* i +e1000-buf-size+))
                (sys.int::memref-unsigned-byte-64 desc 1) 0))))
    (setf (e1000-rx-cur nic) 0
          (e1000-rx-dropping-p nic) nil)
    ;; Populate TX descriptor ring.
    (let ((tx-ring-virt (e1000-tx-ring-virt nic))
          (tx-buf-phys (e1000-tx-buf-phys nic)))
      (dotimes (i +e1000-n-tx-desc+)
        (let ((desc (+ tx-ring-virt (* i +e1000-desc-size+))))
          (setf (sys.int::memref-unsigned-byte-64 desc 0) (+ tx-buf-phys (* i +e1000-buf-size+))
                (sys.int::memref-unsigned-byte-64 desc 1) 0))))
    (setf (e1000-tx-head nic) 0
          (e1000-tx-tail nic) 0
          (e1000-tx-used nic) 0
          (e1000-tx-irq-enabled nic) nil)
    (sys.int::dma-write-barrier)
    ;; Program RX ring registers.
    (let ((rx-phys (e1000-rx-ring-phys nic)))
      (setf (e1000-reg/32 nic +e1000-reg-rdbal+) (ldb (byte 32 0) rx-phys)
            (e1000-reg/32 nic +e1000-reg-rdbah+) (ldb (byte 32 32) rx-phys)
            (e1000-reg/32 nic +e1000-reg-rdlen+) (* +e1000-n-rx-desc+ +e1000-desc-size+)
            (e1000-reg/32 nic +e1000-reg-rdh+) 0
            (e1000-reg/32 nic +e1000-reg-rdt+) +e1000-rx-mask+
            (e1000-reg/32 nic +e1000-reg-rdtr+) 0
            (e1000-reg/32 nic +e1000-reg-radv+) 0))
    ;; Program TX ring registers.
    (let ((tx-phys (e1000-tx-ring-phys nic)))
      (setf (e1000-reg/32 nic +e1000-reg-tdbal+) (ldb (byte 32 0) tx-phys)
            (e1000-reg/32 nic +e1000-reg-tdbah+) (ldb (byte 32 32) tx-phys)
            (e1000-reg/32 nic +e1000-reg-tdlen+) (* +e1000-n-tx-desc+ +e1000-desc-size+)
            (e1000-reg/32 nic +e1000-reg-tdh+) 0
            (e1000-reg/32 nic +e1000-reg-tdt+) 0
            (e1000-reg/32 nic +e1000-reg-tidv+) 0
            (e1000-reg/32 nic +e1000-reg-tipg+) +tipg-default+)
      (when (e1000-e1000e-p nic)
        ;; Program GRAN=1, WTHRESH=1, and reserved bit 22=1 for reliable DD write-back.
        (setf (e1000-reg/32 nic +e1000-reg-txdctl+) +txdctl-e1000e-wb+)))
    ;; Disable interrupt throttling for lowest latency; drain loop coalesces bursts.
    (setf (e1000-reg/32 nic +e1000-reg-itr+) 0)
    ;; Enable RX and TX.
    (setf (e1000-reg/32 nic +e1000-reg-rctl+)
          (logior +rctl-en+ +rctl-bam+ +rctl-bsize-2048+ +rctl-secrc+))
    (setf (e1000-reg/32 nic +e1000-reg-tctl+)
          (logior +tctl-en+ +tctl-psp+ +tctl-ct+ +tctl-cold+))
    ;; Enable RX & link interrupts (TXDW armed lazily when TX ring gets low).
    (setf (e1000-reg/32 nic +e1000-reg-ims+) +e1000-rx-int-mask+)
    (e1000-flush nic))
  t)

(defun e1000-reclaim-tx (nic)
  "Reclaim completed TX descriptors. Caller must hold TX lock and device access."
  (let ((tx-ring (e1000-tx-ring-virt nic))
        (head (e1000-tx-head nic))
        (used (e1000-tx-used nic)))
    (declare (type fixnum head used))
    (loop
      (when (zerop used)
        (return))
      (let* ((desc (+ tx-ring (* head +e1000-desc-size+)))
             (status (sys.int::memref-unsigned-byte-8 (+ desc 12) 0)))
        (when (zerop (logand status +txd-stat-dd+))
          (return))
        (decf used)
        (setf head (logand (1+ head) +e1000-tx-mask+))))
    (setf (e1000-tx-head nic) head
          (e1000-tx-used nic) used)
    (- +e1000-tx-mask+ used)))

(defmethod nic:transmit-packet ((nic e1000) packet)
  (let ((len (nic:packet-length packet)))
    (when (> len +e1000-mtu+)
      (error "Packet exceeds MTU (~D > ~D)." len +e1000-mtu+))
    (when (zerop len)
      (return-from nic:transmit-packet))
    (let ((free-event (e1000-tx-free-event nic))
          (boot-id (e1000-boot-id nic)))
      (loop
        (let ((sent nil)
              (detached nil))
          (sup:with-mutex ((e1000-tx-lock nic))
            (with-e1000-access (nic (setf detached t))
              (let ((tx-ring (e1000-tx-ring-virt nic))
                    (tx-buf-virt (e1000-tx-buf-virt nic)))
                (cond ((or (not tx-ring) (not tx-buf-virt))
                       (setf detached t))
                      (t
                       (let ((free-count (e1000-reclaim-tx nic)))
                         (cond ((plusp free-count)
                                (let* ((tail (e1000-tx-tail nic))
                                       (desc (+ tx-ring (* tail +e1000-desc-size+)))
                                       (buf-addr (+ tx-buf-virt (* tail +e1000-buf-size+)))
                                       (new-tail (logand (1+ tail) +e1000-tx-mask+)))
                                  (nic:copy-packet-to-dma buf-addr packet)
                                  (setf (sys.int::memref-unsigned-byte-16 (+ desc 8) 0) len
                                        (sys.int::memref-unsigned-byte-8 (+ desc 10) 0) 0
                                        (sys.int::memref-unsigned-byte-8 (+ desc 11) 0)
                                        (logior +txd-cmd-eop+ +txd-cmd-ifcs+ +txd-cmd-rs+)
                                        (sys.int::memref-unsigned-byte-8 (+ desc 12) 0) 0
                                        (sys.int::memref-unsigned-byte-8 (+ desc 13) 0) 0
                                        (sys.int::memref-unsigned-byte-16 (+ desc 14) 0) 0)
                                  (sys.int::dma-write-barrier)
                                  (setf (e1000-tx-tail nic) new-tail
                                        (e1000-tx-used nic) (1+ (e1000-tx-used nic)))
                                  (incf (e1000-tx-octets nic) len)
                                  (incf (e1000-tx-packets nic))
                                  (cond ((and (<= (1- free-count) 16)
                                              (not (e1000-tx-irq-enabled nic)))
                                         (setf (e1000-reg/32 nic +e1000-reg-ims+) +int-txdw+
                                               (e1000-tx-irq-enabled nic) t))
                                        ((and (>= (1- free-count) 64)
                                              (e1000-tx-irq-enabled nic))
                                         (setf (e1000-reg/32 nic +e1000-reg-imc+) +int-txdw+
                                               (e1000-tx-irq-enabled nic) nil)))
                                  (setf (e1000-reg/32 nic +e1000-reg-tdt+) new-tail
                                        sent t)))
                               (t
                                (setf (sync:event-state free-event) nil)
                                (when (not (e1000-tx-irq-enabled nic))
                                  (setf (e1000-reg/32 nic +e1000-reg-ims+) +int-txdw+
                                        (e1000-tx-irq-enabled nic) t))
                                (sys.int::dma-write-barrier)
                                (when (plusp (e1000-reclaim-tx nic))
                                  (setf (sync:event-state free-event) t))))))))))
          (when (or sent detached)
            (return))
          (sync:wait-for-objects-with-timeout 0.01 free-event boot-id))))))

(defun e1000-receive-processing (nic)
  (let ((rx-ring (e1000-rx-ring-virt nic))
        (rx-buf-virt (e1000-rx-buf-virt nic)))
    (when (or (not rx-ring) (not rx-buf-virt))
      (return-from e1000-receive-processing))
    (loop
      (let ((done nil))
        (with-e1000-access (nic)
          (let ((cur (e1000-rx-cur nic))
                (last-tail nil))
            (declare (type fixnum cur))
            (dotimes (i +e1000-rx-batch-limit+)
              (let* ((desc (+ rx-ring (* cur +e1000-desc-size+)))
                     (status (sys.int::memref-unsigned-byte-8 (+ desc 12) 0)))
                (when (zerop (logand status +rxd-stat-dd+))
                  (setf done t)
                  (return))
                (let ((errors (sys.int::memref-unsigned-byte-8 (+ desc 13) 0))
                      (pkt-len (sys.int::memref-unsigned-byte-16 (+ desc 8) 0))
                      (eop-p (not (zerop (logand status +rxd-stat-eop+)))))
                  (cond ((e1000-rx-dropping-p nic)
                         ;; Drop trailing descriptors of an oversized multi-descriptor frame.
                         (incf (e1000-rx-errors nic))
                         (when eop-p
                           (setf (e1000-rx-dropping-p nic) nil)))
                        ((not eop-p)
                         (incf (e1000-rx-errors nic))
                         (setf (e1000-rx-dropping-p nic) t))
                        ((and (zerop errors)
                              (<= 14 pkt-len +e1000-mtu+))
                         (let ((packet (make-array pkt-len :element-type '(unsigned-byte 8)))
                               (buf-addr (+ rx-buf-virt (* cur +e1000-buf-size+))))
                           (nic:copy-from-dma packet 0 buf-addr pkt-len)
                           (incf (e1000-rx-octets nic) pkt-len)
                           (incf (e1000-rx-packets nic))
                           (nic:device-received-packet nic packet)))
                        (t
                         (incf (e1000-rx-errors nic)))))
                ;; Return descriptor to hardware.
                (setf (sys.int::memref-unsigned-byte-64 desc 1) 0
                      last-tail cur
                      cur (logand (1+ cur) +e1000-rx-mask+))))
            (when last-tail
              (setf (e1000-rx-cur nic) cur)
              (sys.int::dma-write-barrier)
              (setf (e1000-reg/32 nic +e1000-reg-rdt+) last-tail))))
        (when done
          (return))))))

(defun e1000-setup-interrupts (nic)
  (let* ((loc (e1000-pci-location nic))
         (msi-event (sync:make-event :name `(e1000-msi ,nic) :state nil)))
    (multiple-value-bind (att irq vector)
        (pci:pci-enable-msi-event loc msi-event nic)
      (declare (ignore irq))
      (cond (att
             (setf (e1000-msi-event nic) msi-event
                   (e1000-msi-vector nic) vector)
             (sup:debug-print-line "e1000 enabled PCI MSI vector " vector)
             t)
            ((and (e1000-irq nic) (< (e1000-irq nic) #xFF))
             ;; Ensure UEFI PXE/UNDI did not leave MSI or MSI-X enabled (suppresses INTx).
             (pci::pci-disable-msi-cap loc)
             (pci::pci-disable-msix-cap loc)
             (setf (pci:pci-interrupt-disabled loc) nil
                   (e1000-irq-handler nic) (sup:make-simple-irq (e1000-irq nic)))
             (sup:simple-irq-attach (e1000-irq-handler nic))
             (sup:debug-print-line "e1000 using legacy INTx IRQ " (e1000-irq nic))
             t)
            (t
             (sup:debug-print-line "e1000 failed to configure MSI or legacy IRQ")
             nil)))))

(defun e1000-teardown-interrupts (nic)
  (when (e1000-msi-vector nic)
    (pci:pci-disable-msi (e1000-pci-location nic) (e1000-msi-vector nic))
    (setf (e1000-msi-vector nic) nil))
  (when (e1000-irq-handler nic)
    (with-e1000-access (nic nil)
      (sup:simple-irq-mask (e1000-irq-handler nic)))))

(defun e1000-initialize (nic)
  (with-e1000-access (nic nil)
    (setf (pci:pci-bus-master-enabled (e1000-pci-location nic)) t)
    (setf (values (e1000-rx-ring-phys nic)
                  (e1000-rx-ring-virt nic)
                  (e1000-rx-ring-pages nic))
          (e1000-alloc-dma (* +e1000-n-rx-desc+ +e1000-desc-size+)))
    (setf (values (e1000-rx-buf-phys nic)
                  (e1000-rx-buf-virt nic)
                  (e1000-rx-buf-pages nic))
          (e1000-alloc-dma (* +e1000-n-rx-desc+ +e1000-buf-size+)))
    (setf (values (e1000-tx-ring-phys nic)
                  (e1000-tx-ring-virt nic)
                  (e1000-tx-ring-pages nic))
          (e1000-alloc-dma (* +e1000-n-tx-desc+ +e1000-desc-size+)))
    (setf (values (e1000-tx-buf-phys nic)
                  (e1000-tx-buf-virt nic)
                  (e1000-tx-buf-pages nic))
          (e1000-alloc-dma (* +e1000-n-tx-desc+ +e1000-buf-size+)))
    (when (not (and (e1000-rx-ring-phys nic)
                    (e1000-rx-buf-phys nic)
                    (e1000-tx-ring-phys nic)
                    (e1000-tx-buf-phys nic)))
      (sup:debug-print-line "e1000 DMA allocation failed")
      (return-from e1000-initialize nil))
    (when (not (e1000-setup-interrupts nic))
      (return-from e1000-initialize nil))
    (when (not (e1000-reset-and-configure nic))
      (e1000-teardown-interrupts nic)
      (return-from e1000-initialize nil))
    ;; Unmask legacy INTx only after hardware reset and IMS configuration succeed.
    (when (e1000-irq-handler nic)
      (sup:simple-irq-unmask (e1000-irq-handler nic)))
    (let ((status (e1000-reg/32 nic +e1000-reg-status+)))
      (sup:debug-print-line "e1000 initialized device " (e1000-device-id nic)
                            " MAC " (e1000-mac nic)
                            " link " (if (logtest status +status-lu+) "UP" "DOWN"))))
  (nic:register-network-card nic)
  t)

(defun e1000-worker (nic)
  (when (not (e1000-initialize nic))
    (e1000-release-dma nic)
    (return-from e1000-worker))
  (let ((wait-obj (or (e1000-msi-event nic) (e1000-irq-handler nic)))
        (msi-p (not (null (e1000-msi-event nic)))))
    (catch 'disconnect
      (unwind-protect
           (loop
             (sync:wait-for-objects wait-obj (e1000-boot-id nic))
             (let ((icr 0)
                   (erratum12-p (and (e1000-e1000e-p nic) (not msi-p))))
               (cond
                 (erratum12-p
                  ;; On 82574L/e1000e shared legacy INTx, serialize IMC/ICR/IMS
                  ;; with transmit-packet under tx-lock (matching tx-lock -> access order).
                  (sup:with-mutex ((e1000-tx-lock nic))
                    (with-e1000-access (nic)
                      (setf (e1000-reg/32 nic +e1000-reg-imc+) #xFFFFFFFF)
                      (e1000-flush nic)
                      (setf icr (e1000-reg/32 nic +e1000-reg-icr+))
                      (setf (e1000-reg/32 nic +e1000-reg-ims+)
                            (logior +e1000-rx-int-mask+
                                    (if (e1000-tx-irq-enabled nic) +int-txdw+ 0)))
                      (e1000-flush nic)
                      (sup:simple-irq-unmask wait-obj))))
                 (t
                  (with-e1000-access (nic)
                    ;; Clear edge-triggered MSI latch BEFORE reading ICR / draining rings.
                    (when msi-p
                      (setf (sync:event-state wait-obj) nil))
                    (setf icr (e1000-reg/32 nic +e1000-reg-icr+))
                    (when (not msi-p)
                      (sup:simple-irq-unmask wait-obj)))))
               (e1000-receive-processing nic)
               (when (logtest icr (logior +int-txdw+ +int-txqe+))
                 (setf (sync:event-state (e1000-tx-free-event nic)) t))
               (when (logtest icr +int-lsc+)
                 (sup:debug-print-line "e1000 link status change: "
                                       (if (nic:link-up-p nic) "UP" "DOWN"))
                 (nic:notify-link-change nic))))
        (setf (sync:event-state (e1000-tx-free-event nic)) t)
        (e1000-teardown-interrupts nic)
        (nic:unregister-network-card nic)
        (e1000-release-dma nic)))))

(defun e1000-pci-register (location)
  (let* ((device-id (pci:pci-config/16 location pci:+pci-config-deviceid+))
         (mmio (ignore-errors (pci:pci-io-region location 0))))
    (when (not mmio)
      (sup:debug-print-line "e1000: unable to map BAR 0 for " location)
      (return-from e1000-pci-register nil))
    (let ((nic (make-instance 'e1000
                              :pci-location location
                              :device-id device-id
                              :e1000e-p (not (null (member device-id *e1000e-device-ids*)))
                              :pch-p (not (null (member device-id *e1000-pch-device-ids*)))
                              :i219-p (not (null (member device-id *e1000-i219-device-ids*)))
                              :mmio mmio
                              :irq (pci:pci-intr-line location))))
      (setf (e1000-tx-lock nic) (sup:make-mutex `(e1000-tx ,nic))
            (e1000-tx-free-event nic) (sync:make-event :name `(e1000-tx-free ,nic) :state t))
      (setf (e1000-worker-thread nic)
            (sup:make-thread (lambda () (e1000-worker nic))
                             :name "e1000 NIC worker"))))
  t)

(defmethod nic:link-up-p ((nic e1000))
  (with-e1000-access (nic nil)
    (logtest (e1000-reg/32 nic +e1000-reg-status+) +status-lu+)))

(defmethod nic:statistics ((nic e1000))
  (values (e1000-rx-octets nic)
          (e1000-rx-packets nic)
          (+ (e1000-rx-errors nic) (nic:rx-dropped nic))
          (e1000-tx-octets nic)
          (e1000-tx-packets nic)
          (e1000-tx-errors nic)
          0))

(defmethod nic:mtu ((nic e1000))
  +e1000-mtu+)

(pci:define-pci-driver e1000 e1000-pci-register
  (;; 8254x PCI / PCI-X
   (#x8086 #x1004) ; 82543GC / 82544GC
   (#x8086 #x1008) ; 82544EI Copper
   (#x8086 #x100C) ; 82544GC Copper
   (#x8086 #x100D) ; 82544GC LOM
   (#x8086 #x100E) ; 82540EM (QEMU e1000, VirtualBox)
   (#x8086 #x100F) ; 82545EM (QEMU e1000-82545em, VMware)
   (#x8086 #x1015) ; 82540EM LOM
   (#x8086 #x1016) ; 82540EP LOM
   (#x8086 #x1017) ; 82540EP Desktop
   (#x8086 #x1019) ; 82547EI
   (#x8086 #x101E) ; 82540EP Mobile
   (#x8086 #x1026) ; 82545GM Copper
   (#x8086 #x1075) ; 82547GI
   (#x8086 #x1076) ; 82541GI
   (#x8086 #x1079) ; 82546GB
   (#x8086 #x107C) ; 82541PI
   ;; 8257x PCIe (e1000e)
   (#x8086 #x105E) ; 82571EB Copper
   (#x8086 #x105F) ; 82571EB Fiber
   (#x8086 #x1060) ; 82571EB Serdes
   (#x8086 #x107D) ; 82572EI Copper
   (#x8086 #x107E) ; 82572EI Fiber
   (#x8086 #x107F) ; 82572EI Serdes
   (#x8086 #x108B) ; 82573V
   (#x8086 #x108C) ; 82573E
   (#x8086 #x109A) ; 82573L
   (#x8086 #x10B9) ; 82572EI
   (#x8086 #x10D3) ; 82574L (QEMU e1000e)
   (#x8086 #x10F6) ; 82583V
   ;; ICH/PCH GbE (ThinkPad / Intel desktop motherboards)
   (#x8086 #x10EA) ; 82577LM
   (#x8086 #x10EB) ; 82577LC
   (#x8086 #x10EF) ; 82578DM
   (#x8086 #x10F0) ; 82578DC
   (#x8086 #x1502) ; 82579LM
   (#x8086 #x1503) ; 82579V
   (#x8086 #x153A) ; I217-LM
   (#x8086 #x153B) ; I217-V
   (#x8086 #x155A) ; I218-LM
   (#x8086 #x1559) ; I218-V
   (#x8086 #x15A0) ; I218-LM2
   (#x8086 #x15A1) ; I218-V2
   (#x8086 #x15A2) ; I218-LM3
   (#x8086 #x15A3) ; I218-V3
   (#x8086 #x156F) ; I219-LM
   (#x8086 #x1570) ; I219-V
   (#x8086 #x15B7) ; I219-LM2
   (#x8086 #x15B8) ; I219-V2
   (#x8086 #x15B9) ; I219-LM3
   (#x8086 #x15BB) ; I219-LM7
   (#x8086 #x15BC) ; I219-V7
   (#x8086 #x15BD) ; I219-LM6
   (#x8086 #x15BE) ; I219-V6
   (#x8086 #x15D6) ; I219-V5
   (#x8086 #x15D7) ; I219-LM4
   (#x8086 #x15D8) ; I219-V4
   (#x8086 #x15E3) ; I219-LM5
   (#x8086 #x15F4) ; I219-LM15
   (#x8086 #x15F9) ; I219-LM14
   (#x8086 #x15FA) ; I219-V14
   (#x8086 #x15FB) ; I219-LM13
   (#x8086 #x15FC) ; I219-V13
   (#x8086 #x0D4C) ; I219-LM11
   (#x8086 #x0D4D) ; I219-V11
   (#x8086 #x0D4E) ; I219-LM10
   (#x8086 #x0D4F) ; I219-V10
   (#x8086 #x0D53) ; I219-LM12
   (#x8086 #x0D55) ; I219-V12
   (#x8086 #x1A1C) ; I219-LM17
   (#x8086 #x1A1D) ; I219-V17
   (#x8086 #x1A1E) ; I219-LM16
   (#x8086 #x1A1F)) ; I219-V16
  ())

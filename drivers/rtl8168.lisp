;;;; Realtek RTL8168 / RTL8111 / RTL8169 / RTL810x / RTL8125 network card driver.

(defpackage :mezzano.driver.rtl8168
  (:use :cl :mezzano.supervisor)
  (:local-nicknames (:nic :mezzano.driver.network-card)
                    (:pci :mezzano.supervisor.pci)
                    (:sup :mezzano.supervisor)
                    (:sync :mezzano.sync)
                    (:sys.int :mezzano.internals)))

(in-package :mezzano.driver.rtl8168)

;;; "Realtek Gigabit Ethernet Media Access Controller With Power Management RTL8169/8168/8125"

;;; Registers.
(defconstant +rtl8168-register-ID0+       #x00 "ID (MAC) Register 0")
(defconstant +rtl8168-register-MAR0+      #x08 "Multicast Register 0")
(defconstant +rtl8168-register-DTCCR+     #x10 "Dump Tally Counter Command Register")
(defconstant +rtl8168-register-TNPDS+     #x20 "Transmit Normal Priority Descriptors")
(defconstant +rtl8168-register-THPDS+     #x28 "Transmit High Priority Descriptors")
(defconstant +rtl8168-register-FLASH+     #x30 "Flash memory read/write register")
(defconstant +rtl8168-register-INTCFG0-8125+ #x34 "RTL8125 Interrupt Config 0")
(defconstant +rtl8168-register-ERBCR+     #x34 "Early Receive (Rx) Byte Count Register")
(defconstant +rtl8168-register-ERSR+      #x36 "Early Rx Status Register")
(defconstant +rtl8168-register-CR+        #x37 "Command Register")
(defconstant +rtl8168-register-TPPoll+    #x38 "Transmit Priority Polling register (8168/8169)")
(defconstant +rtl8168-register-IMR-8125+  #x38 "Interrupt Mask Register (32-bit, RTL8125)")
(defconstant +rtl8168-register-IMR+       #x3C "Interrupt Mask Register (16-bit, 8168/8169)")
(defconstant +rtl8168-register-ISR-8125+  #x3C "Interrupt Status Register (32-bit, RTL8125)")
(defconstant +rtl8168-register-ISR+       #x3E "Interrupt Status Register (16-bit, 8168/8169)")
(defconstant +rtl8168-register-TCR+       #x40 "Transmit (Tx) Configuration Register")
(defconstant +rtl8168-register-RCR+       #x44 "Receive (Rx) Configuration Register")
(defconstant +rtl8168-register-TCTR+      #x48 "Timer CounT Register")
(defconstant +rtl8168-register-MPC+       #x4C "Missed Packet Counter")
(defconstant +rtl8168-register-9346CR+    #x50 "93C46 (93C56) Command Register")
(defconstant +rtl8168-register-CONFIG0+   #x51 "Configuration Register 0")
(defconstant +rtl8168-register-CONFIG1+   #x52 "Configuration Register 1")
(defconstant +rtl8168-register-CONFIG2+   #x53 "Configuration Register 2")
(defconstant +rtl8168-register-CONFIG3+   #x54 "Configuration Register 3")
(defconstant +rtl8168-register-CONFIG4+   #x55 "Configuration Register 4")
(defconstant +rtl8168-register-CONFIG5+   #x56 "Configuration Register 5")
(defconstant +rtl8168-register-TimerInt+  #x58 "Timer Interrupt Register")
(defconstant +rtl8168-register-MULINT+    #x5C "Multiple Interrupt Select")
(defconstant +rtl8168-register-PHYAR+     #x60 "PHY Access Register")
(defconstant +rtl8168-register-TBICSR0+   #x64 "TBI Control and Status Register")
(defconstant +rtl8168-register-TBI_ANAR+  #x68 "TBI Auto-Negotiation Advertisement Register")
(defconstant +rtl8168-register-TBI_LPAR+  #x6A "TBI Auto-Negotiation Link Partner Ability Register")
(defconstant +rtl8168-register-PHYStatus+ #x6C "PHY (GMII, MII, or TBI) Status Register.")
(defconstant +rtl8168-register-TPPoll-8125+ #x90 "Transmit Priority Polling register (16-bit, RTL8125)")
(defconstant +rtl8168-register-GPHY-OCP+    #xB8 "GPHY OCP Access Register (RTL8168G+/RTL8125)")
(defconstant +rtl8168-register-RMS+         #xDA "Rx packet Maximum Size")
(defconstant +rtl8168-register-C+CR+        #xE0 "C+ Command Register")
(defconstant +rtl8168-register-RDSAR+       #xE4 "Receive Descriptor Start Address Register (256-byte alignment)")
(defconstant +rtl8168-register-ETThR+       #xEC "Early Transmit / Max TX Packet Size Register")
(defconstant +rtl8168-register-MISC+        #xF0 "Miscellaneous Register (RTL8168E+/RTL8125)")
(defconstant +rtl8168-MISC-RXDV-GATED-EN+   (ash 1 19))

;;; Bits in CR.
(defconstant +rtl8168-CR-RST+ 4 "Reset")
(defconstant +rtl8168-CR-RE+  3 "Receiver Enable")
(defconstant +rtl8168-CR-TE+  2 "Transmit Enable")

;;; Bits in 9346CR.
(defconstant +rtl8168-9346CR-unlock+ #xC0)
(defconstant +rtl8168-9346CR-lock+   #x00)

;;; Bits in PHYStatus.
(defconstant +rtl8168-PHYStatus-LinkStatus+ 1)

;;; Standard MII BMCR bits (via PHYAR reg 0).
(defconstant +mii-bmcr-reg+       0)
(defconstant +mii-bmcr-anrestart+ (ash 1 9))
(defconstant +mii-bmcr-pdown+     (ash 1 11))
(defconstant +mii-bmcr-anenable+  (ash 1 12))

;;; Bit and fields in RCR.
(defconstant +rtl8168-RCR-MulERINT+ 24 "Multiple Early Interrupt Select")
(defconstant +rtl8168-RCR-RER8+ 16)
(defconstant +rtl8168-RCR-RXFTH+ 13 "Rx FIFO Threshold")
(defconstant +rtl8168-RCR-MXDMA+ 8 "Max DMA Burst Size per Rx DMA Burst")
(defconstant +rtl8168-RCR-9356SEL+ 6)
(defconstant +rtl8168-RCR-AER+ 5 "Accept Error Packet")
(defconstant +rtl8168-RCR-AR+ 4 "Accept Runt Packets")
(defconstant +rtl8168-RCR-AB+ 3 "Accept Broadcast Packets")
(defconstant +rtl8168-RCR-AM+ 2 "Accept Multicast Packets")
(defconstant +rtl8168-RCR-APM+ 1 "Accept Physical Match Packets")
(defconstant +rtl8168-RCR-AAP+ 0 "Accept All Packets With Destination Address")

;;; Bits and fields in TCR.
(defconstant +rtl8168-TCR-IFG+ 24 "InterFrameGap Time")
(defconstant +rtl8168-TCR-IFG2+ 19)
(defconstant +rtl8168-TCR-LBK+ 17 "LoopBack Test")
(defconstant +rtl8168-TCR-CRC+ 16 "Append CRC (active low)")
(defconstant +rtl8168-TCR-MXDMA+ 8 "Max DMA Burst Size per Tx DMA Burst")

;;; Bits in TPPoll.
(defconstant +rtl8168-TPPoll-HPQ+ 7 "High Priority Queue polling")
(defconstant +rtl8168-TPPoll-NPQ+ 6 "Normal Priority Queue polling")
(defconstant +rtl8168-TPPoll-FSWInt+ 0 "Forced Software Interrupt")
(defconstant +rtl8125-TPPoll-NPQ+ 0 "Normal Priority Queue polling (RTL8125)")

;;; Bits in C+CR.
(defconstant +rtl8168-C+CR-RxChkSum+ 5)
(defconstant +rtl8168-C+CR-RxVLAN+   6)

;;; Bits in ISR/IMR.
(defconstant +ISR-ROK+ 0 "Receive OK")
(defconstant +ISR-RER+ 1 "Receive Error")
(defconstant +ISR-TOK+ 2 "Transmit OK")
(defconstant +ISR-TER+ 3 "Transmit Error")
(defconstant +ISR-RDU+ 4 "Rx Descriptor Unavailable")
(defconstant +ISR-PUN/LinkChg+ 5 "Packet Underrun/Link Changed")
(defconstant +ISR-FOVW+ 6 "Rx FIFO Overflow")
(defconstant +ISR-TDU+ 7 "Tx Descriptor Unavailable")
(defconstant +ISR-SWInt+ 8 "Software Interrupt")
(defconstant +ISR-TimeOut+ 14 "Time Out. TCTR reached TimerInt")
(defconstant +ISR-SERR+ 15 "System Error")
(defconstant +rtl8168-imr-mask+
  (logior (ash 1 +ISR-ROK+)
          (ash 1 +ISR-RER+)
          (ash 1 +ISR-TOK+)
          (ash 1 +ISR-TER+)
          (ash 1 +ISR-RDU+)
          (ash 1 +ISR-PUN/LinkChg+)
          (ash 1 +ISR-FOVW+)))
(defconstant +rtl8125-rcr-rx-fetch-dflt+ (ash 8 27))

(defconstant +rtl8168-mtu+ 1514)
(defconstant +rtl8168-rx-buf-size+ 1536)
(defconstant +rtl8168-bounce-stride+ 2048)
(defconstant +rtl8168-descriptor-size+ 16)
(defconstant +rtl8168-n-tx-descriptors+ 128)
(defconstant +rtl8168-n-rx-descriptors+ 128)
(defconstant +rtl8168-rx-batch-limit+ 64)

;;; Descriptor flag bits.
(defconstant +rtl8168-descriptor-OWN+ 31 "Ownership")
(defconstant +rtl8168-descriptor-EOR+ 30 "End of descriptor ring")
(defconstant +rtl8168-descriptor-FS+ 29 "First segment descriptor")
(defconstant +rtl8168-descriptor-LS+ 28 "Last segment descriptor")
(defconstant +rtl8168-descriptor-LGSEN+ 27 "Large Send")
(defconstant +rtl8168-descriptor-RES+ 21 "Receive Error Summary")
(defconstant +rtl8168-descriptor-IPCS+ 18 "IP checksum offload")
(defconstant +rtl8168-descriptor-UDPCS+ 17 "UDP checksum offload")
(defconstant +rtl8168-descriptor-TCPCS+ 16 "TCP checksum offload")
(defconstant +rtl8168-descriptor-Frame_Length+ 0)

(defparameter *rtl8125-device-ids* '(#x8125 #x8126 #x3000))

(defclass rtl8168 (nic:network-card)
  ((%pci-location :initarg :pci-location :accessor rtl8168-pci-location)
   (%device-id :initarg :device-id :accessor rtl8168-device-id)
   (%rtl8125-p :initarg :rtl8125-p :accessor rtl8168-8125-p)
   (%mac :initarg :mac :accessor rtl8168-mac :reader nic:mac-address)
   (%worker-thread :initarg :worker-thread :accessor rtl8168-worker-thread)
   (%irq :initarg :irq :accessor rtl8168-irq)
   (%irq-handler :initform nil :accessor rtl8168-irq-handler)
   (%msi-event :initform nil :accessor rtl8168-msi-event)
   (%msi-vector :initform nil :accessor rtl8168-msi-vector)
   (%io-base :initarg :io-base :accessor rtl8168-io-base)
   (%tx-lock :accessor rtl8168-tx-lock)
   (%tx-free-event :accessor rtl8168-tx-free-event)

   (%tx-ring-phys :initform nil :accessor rtl8168-tx-ring-phys)
   (%tx-ring-virt :initform nil :accessor rtl8168-tx-ring-virt)
   (%tx-ring-pages :initform 0 :accessor rtl8168-tx-ring-pages)
   (%tx-bounce-phys :initform nil :accessor rtl8168-tx-bounce-phys)
   (%tx-bounce-virt :initform nil :accessor rtl8168-tx-bounce-virt)
   (%tx-bounce-pages :initform 0 :accessor rtl8168-tx-bounce-pages)
   (%tx-used-count :initform 0 :accessor rtl8168-tx-used-count)
   (%tx-current :initform 0 :accessor rtl8168-tx-current)
   (%tx-tail :initform 0 :accessor rtl8168-tx-tail)

   (%rx-ring-phys :initform nil :accessor rtl8168-rx-ring-phys)
   (%rx-ring-virt :initform nil :accessor rtl8168-rx-ring-virt)
   (%rx-ring-pages :initform 0 :accessor rtl8168-rx-ring-pages)
   (%rx-bounce-phys :initform nil :accessor rtl8168-rx-bounce-phys)
   (%rx-bounce-virt :initform nil :accessor rtl8168-rx-bounce-virt)
   (%rx-bounce-pages :initform 0 :accessor rtl8168-rx-bounce-pages)
   (%rx-current :initform 0 :accessor rtl8168-rx-current)

   ;; Stats
   (%rx-octets :initform 0 :accessor rtl8168-rx-octets)
   (%rx-count :initform 0 :accessor rtl8168-rx-count)
   (%rx-errors :initform 0 :accessor rtl8168-rx-errors)
   (%tx-octets :initform 0 :accessor rtl8168-tx-octets)
   (%tx-count :initform 0 :accessor rtl8168-tx-count)
   (%tx-errors :initform 0 :accessor rtl8168-tx-errors)))

(defun rtl8168-boot-id (nic)
  (pci:pci-device-boot-id (rtl8168-pci-location nic)))

(defun rtl8168-find-io-base (location)
  ;; Walk PCI BARs 0..5 forward, skipping the upper half of 64-bit BARs.
  ;; Prefer MMIO BARs (BAR 2 on RTL8168/8125 PCIe, BAR 1 on RTL8169 PCI) over I/O BARs.
  (let ((mmio-bars '())
        (io-bars '())
        (bar 0))
    (loop while (< bar 6) do
      (let ((bar-lo (pci:pci-config/32 location (+ pci:+pci-config-bar-start+ (* bar 4)))))
        (cond ((or (zerop bar-lo) (eql bar-lo #xFFFFFFFF))
               (incf bar))
              ((logbitp 0 bar-lo)
               (push bar io-bars)
               (incf bar))
              (t
               (let ((bar-type (ldb (byte 2 1) bar-lo)))
                 (push bar mmio-bars)
                 (incf bar (if (eql bar-type 2) 2 1)))))))
    (dolist (candidate (append (nreverse mmio-bars) (nreverse io-bars)))
      (let ((region (ignore-errors (pci:pci-io-region location candidate))))
        (when region
          (return-from rtl8168-find-io-base region)))))
  nil)

(defun rtl8168-pci-register (location)
  (let* ((device-id (pci:pci-config/16 location pci:+pci-config-deviceid+))
         (io-base (rtl8168-find-io-base location)))
    (when (not io-base)
      (debug-print-line "RTL8168: unable to map PCI BAR for " location)
      (return-from rtl8168-pci-register nil))
    (let ((nic (make-instance 'rtl8168
                              :pci-location location
                              :device-id device-id
                              :rtl8125-p (not (null (member device-id *rtl8125-device-ids*)))
                              :io-base io-base
                              :irq (pci:pci-intr-line location))))
      (setf (rtl8168-tx-lock nic) (make-mutex `(rtl8168-tx ,nic))
            (rtl8168-tx-free-event nic) (sync:make-event :name `(rtl8168-tx-free ,nic) :state t))
      (setf (rtl8168-worker-thread nic)
            (make-thread (lambda () (rtl8168-worker nic))
                         :name "RTL8168 NIC worker"))))
  t)

;;; Register access.

(declaim (inline rtl8168-reg/8 rtl8168-reg/16 rtl8168-reg/32
                 (setf rtl8168-reg/8) (setf rtl8168-reg/16) (setf rtl8168-reg/32)))
(defun rtl8168-reg/8 (nic reg)
  (pci:pci-io-region/8 (rtl8168-io-base nic) reg))
(defun rtl8168-reg/16 (nic reg)
  (pci:pci-io-region/16 (rtl8168-io-base nic) reg))
(defun rtl8168-reg/32 (nic reg)
  (pci:pci-io-region/32 (rtl8168-io-base nic) reg))

(defun (setf rtl8168-reg/8) (value nic reg)
  (setf (pci:pci-io-region/8 (rtl8168-io-base nic) reg) value))
(defun (setf rtl8168-reg/16) (value nic reg)
  (setf (pci:pci-io-region/16 (rtl8168-io-base nic) reg) value))
(defun (setf rtl8168-reg/32) (value nic reg)
  (setf (pci:pci-io-region/32 (rtl8168-io-base nic) reg) value))

;;; Generation-aware IRQ and TX-poll helpers (8168/8169 vs 8125).

(defun rtl8168-write-imr (nic mask)
  (cond ((rtl8168-8125-p nic)
         (setf (rtl8168-reg/32 nic +rtl8168-register-IMR-8125+) mask))
        (t
         (setf (rtl8168-reg/16 nic +rtl8168-register-IMR+) (logand mask #xFFFF)))))

(defun rtl8168-read-isr (nic)
  (cond ((rtl8168-8125-p nic)
         (rtl8168-reg/32 nic +rtl8168-register-ISR-8125+))
        (t
         (rtl8168-reg/16 nic +rtl8168-register-ISR+))))

(defun rtl8168-ack-isr (nic mask)
  (cond ((rtl8168-8125-p nic)
         (setf (rtl8168-reg/32 nic +rtl8168-register-ISR-8125+) mask))
        (t
         (setf (rtl8168-reg/16 nic +rtl8168-register-ISR+) (logand mask #xFFFF)))))

(defun rtl8168-kick-tx (nic)
  (cond ((rtl8168-8125-p nic)
         (setf (rtl8168-reg/16 nic +rtl8168-register-TPPoll-8125+)
               (ash 1 +rtl8125-TPPoll-NPQ+)))
        (t
         (setf (rtl8168-reg/8 nic +rtl8168-register-TPPoll+)
               (ash 1 +rtl8168-TPPoll-NPQ+)))))

;;; MII PHY access via PHYAR (8169/8168B-F) and GPHY_OCP (8168G+/8125/8126).

(defun rtl8168-phy-read (nic reg)
  (setf (rtl8168-reg/32 nic +rtl8168-register-PHYAR+)
        (ash (logand reg #x1F) 16))
  (loop repeat 50
        do (let ((val (rtl8168-reg/32 nic +rtl8168-register-PHYAR+)))
             (when (logbitp 31 val)
               (sleep 0.0001)
               (return (logand val #xFFFF))))
           (sleep 0.0002)
        finally (return nil)))

(defun rtl8168-phy-write (nic reg value)
  (setf (rtl8168-reg/32 nic +rtl8168-register-PHYAR+)
        (logior (ash 1 31)
                (ash (logand reg #x1F) 16)
                (logand value #xFFFF)))
  (loop repeat 50
        do (when (not (logbitp 31 (rtl8168-reg/32 nic +rtl8168-register-PHYAR+)))
             (sleep 0.0001)
             (return t))
           (sleep 0.0002)
        finally (return nil)))

(defun rtl8168-ocp-phy-read (nic ocp-reg)
  ;; Standard MII reg N maps to OCP offset #xA400 + 2*N (word-addressed as #x5200 + N).
  (setf (rtl8168-reg/32 nic +rtl8168-register-GPHY-OCP+)
        (ash (logand (ash ocp-reg -1) #xFFFF) 16))
  (loop repeat 50
        do (let ((val (rtl8168-reg/32 nic +rtl8168-register-GPHY-OCP+)))
             (when (logbitp 31 val)
               (return (logand val #xFFFF))))
           (sleep 0.0002)
        finally (return nil)))

(defun rtl8168-ocp-phy-write (nic ocp-reg value)
  (setf (rtl8168-reg/32 nic +rtl8168-register-GPHY-OCP+)
        (logior (ash 1 31)
                (ash (logand (ash ocp-reg -1) #xFFFF) 16)
                (logand value #xFFFF)))
  (loop repeat 50
        do (when (not (logbitp 31 (rtl8168-reg/32 nic +rtl8168-register-GPHY-OCP+)))
             (return t))
           (sleep 0.0002)
        finally (return nil)))

(defun rtl8168-ocp-phy-p (nic)
  ;; RTL8125/8126/E3000 and RTL8168G/H/EP/FP (XID >= #x4C000000 on 8168) use GPHY_OCP.
  (or (rtl8168-8125-p nic)
      (and (eql (rtl8168-device-id nic) #x8168)
           (>= (logand (rtl8168-reg/32 nic +rtl8168-register-TCR+) #x7CF00000)
               #x4C000000))))

(defun rtl8168-ensure-phy-up (nic)
  ;; On some UEFI motherboards the PHY starts powered down (BMCR.PDOWN=1).
  ;; Wake the PHY and enable auto-negotiation without clobbering an already-live link.
  (let* ((ocp-p (rtl8168-ocp-phy-p nic))
         (bmcr (if ocp-p
                   (rtl8168-ocp-phy-read nic #xA400)
                   (rtl8168-phy-read nic +mii-bmcr-reg+))))
    (when (and bmcr
               (not (eql bmcr #xFFFF))
               (or (logtest bmcr +mii-bmcr-pdown+)
                   (not (logtest bmcr +mii-bmcr-anenable+))))
      (let ((new-bmcr (logior (logandc2 bmcr +mii-bmcr-pdown+)
                              +mii-bmcr-anenable+
                              +mii-bmcr-anrestart+)))
        (debug-print-line "RTL8168 waking PHY BMCR " bmcr " -> " new-bmcr)
        (if ocp-p
            (rtl8168-ocp-phy-write nic #xA400 new-bmcr)
            (rtl8168-phy-write nic +mii-bmcr-reg+ new-bmcr))))))

;;; Descriptor field access.

(declaim (inline rtl8168-descriptor-flags rtl8168-descriptor-vlan rtl8168-descriptor-address
                 (setf rtl8168-descriptor-flags) (setf rtl8168-descriptor-vlan) (setf rtl8168-descriptor-address)))
(defun rtl8168-descriptor-flags (base descriptor)
  (sys.int::memref-unsigned-byte-32 (+ base (* descriptor +rtl8168-descriptor-size+) 0) 0))
(defun rtl8168-descriptor-vlan (base descriptor)
  (sys.int::memref-unsigned-byte-32 (+ base (* descriptor +rtl8168-descriptor-size+) 4) 0))
(defun rtl8168-descriptor-address (base descriptor)
  (sys.int::memref-unsigned-byte-64 (+ base (* descriptor +rtl8168-descriptor-size+) 8) 0))

(defun (setf rtl8168-descriptor-flags) (value base descriptor)
  (setf (sys.int::memref-unsigned-byte-32 (+ base (* descriptor +rtl8168-descriptor-size+) 0) 0) value))
(defun (setf rtl8168-descriptor-vlan) (value base descriptor)
  (setf (sys.int::memref-unsigned-byte-32 (+ base (* descriptor +rtl8168-descriptor-size+) 4) 0) value))
(defun (setf rtl8168-descriptor-address) (value base descriptor)
  (setf (sys.int::memref-unsigned-byte-64 (+ base (* descriptor +rtl8168-descriptor-size+) 8) 0) value))

(defun rtl8168-rx-desc-flags (nic descriptor)
  (rtl8168-descriptor-flags (rtl8168-rx-ring-virt nic) descriptor))
(defun rtl8168-rx-desc-vlan (nic descriptor)
  (rtl8168-descriptor-vlan (rtl8168-rx-ring-virt nic) descriptor))
(defun rtl8168-rx-desc-address (nic descriptor)
  (rtl8168-descriptor-address (rtl8168-rx-ring-virt nic) descriptor))

(defun (setf rtl8168-rx-desc-flags) (value nic descriptor)
  (setf (rtl8168-descriptor-flags (rtl8168-rx-ring-virt nic) descriptor) value))
(defun (setf rtl8168-rx-desc-vlan) (value nic descriptor)
  (setf (rtl8168-descriptor-vlan (rtl8168-rx-ring-virt nic) descriptor) value))
(defun (setf rtl8168-rx-desc-address) (value nic descriptor)
  (setf (rtl8168-descriptor-address (rtl8168-rx-ring-virt nic) descriptor) value))

(defun rtl8168-tx-desc-flags (nic descriptor)
  (rtl8168-descriptor-flags (rtl8168-tx-ring-virt nic) descriptor))
(defun rtl8168-tx-desc-vlan (nic descriptor)
  (rtl8168-descriptor-vlan (rtl8168-tx-ring-virt nic) descriptor))
(defun rtl8168-tx-desc-address (nic descriptor)
  (rtl8168-descriptor-address (rtl8168-tx-ring-virt nic) descriptor))

(defun (setf rtl8168-tx-desc-flags) (value nic descriptor)
  (setf (rtl8168-descriptor-flags (rtl8168-tx-ring-virt nic) descriptor) value))
(defun (setf rtl8168-tx-desc-vlan) (value nic descriptor)
  (setf (rtl8168-descriptor-vlan (rtl8168-tx-ring-virt nic) descriptor) value))
(defun (setf rtl8168-tx-desc-address) (value nic descriptor)
  (setf (rtl8168-descriptor-address (rtl8168-tx-ring-virt nic) descriptor) value))

(defun rtl8168-reset (nic)
  ;; Mask and ack interrupts.
  (rtl8168-write-imr nic 0)
  (rtl8168-ack-isr nic #xFFFFFFFF)
  ;; Soft reset NIC by setting the reset bit.
  (setf (rtl8168-reg/8 nic +rtl8168-register-CR+) (ash 1 +rtl8168-CR-RST+))
  ;; Wait until the chip clears the reset bit.
  (loop repeat 100
        do (when (not (logbitp +rtl8168-CR-RST+ (rtl8168-reg/8 nic +rtl8168-register-CR+)))
             (return))
           (sleep 0.01)
        finally (debug-print-line "RTL8168 reset timed out!")
                (return-from rtl8168-reset nil))
  ;; Reset the TX ring.
  (dotimes (i +rtl8168-n-tx-descriptors+)
    (setf (rtl8168-tx-desc-flags nic i) 0
          (rtl8168-tx-desc-vlan nic i) 0
          (rtl8168-tx-desc-address nic i) (+ (rtl8168-tx-bounce-phys nic)
                                             (* i +rtl8168-bounce-stride+))))
  (setf (rtl8168-tx-used-count nic) 0
        (rtl8168-tx-current nic) 0
        (rtl8168-tx-tail nic) 0)
  ;; Reset the RX ring.
  (dotimes (i +rtl8168-n-rx-descriptors+)
    (setf (rtl8168-rx-desc-vlan nic i) 0
          (rtl8168-rx-desc-address nic i) (+ (rtl8168-rx-bounce-phys nic)
                                             (* i +rtl8168-bounce-stride+))
          (rtl8168-rx-desc-flags nic i) (logior (ash +rtl8168-rx-buf-size+ +rtl8168-descriptor-Frame_Length+)
                                                (ash 1 +rtl8168-descriptor-OWN+)
                                                (if (eql i (1- +rtl8168-n-rx-descriptors+))
                                                    (ash 1 +rtl8168-descriptor-EOR+)
                                                    0))))
  (setf (rtl8168-rx-current nic) 0)
  (sys.int::dma-write-barrier)
  ;; Unlock config registers before programming DMA rings and thresholds.
  (setf (rtl8168-reg/8 nic +rtl8168-register-9346CR+) +rtl8168-9346CR-unlock+)
  ;; On RTL8125, ensure legacy single-vector IMR/ISR mode (clear INT_CFG0 bit 0).
  (when (rtl8168-8125-p nic)
    (setf (rtl8168-reg/8 nic +rtl8168-register-INTCFG0-8125+)
          (logandc2 (rtl8168-reg/8 nic +rtl8168-register-INTCFG0-8125+) 1)))
  ;; Disable hardware RX VLAN stripping and RX checksum offload flags in C+CR so frames arrive intact.
  (let ((cpcr (rtl8168-reg/16 nic +rtl8168-register-C+CR+)))
    (setf (rtl8168-reg/16 nic +rtl8168-register-C+CR+)
          (logandc2 cpcr (logior (ash 1 +rtl8168-C+CR-RxChkSum+)
                                 (ash 1 +rtl8168-C+CR-RxVLAN+)))))
  ;; Disable early RX interrupts and clear missed packet counter / multicast filter.
  (setf (rtl8168-reg/16 nic +rtl8168-register-MULINT+) 0
        (rtl8168-reg/32 nic +rtl8168-register-MPC+) 0
        (rtl8168-reg/32 nic +rtl8168-register-MAR0+) 0
        (rtl8168-reg/32 nic (+ +rtl8168-register-MAR0+ 4)) 0)
  ;; Match RMS to our RX bounce buffer size so frames never span descriptors.
  (setf (rtl8168-reg/16 nic +rtl8168-register-RMS+) +rtl8168-rx-buf-size+)
  ;; Program 64-bit descriptor ring base addresses (high dword first).
  (setf (rtl8168-reg/32 nic (+ +rtl8168-register-RDSAR+ 4)) (ldb (byte 32 32) (rtl8168-rx-ring-phys nic))
        (rtl8168-reg/32 nic +rtl8168-register-RDSAR+) (ldb (byte 32 0) (rtl8168-rx-ring-phys nic)))
  (setf (rtl8168-reg/32 nic (+ +rtl8168-register-TNPDS+ 4)) (ldb (byte 32 32) (rtl8168-tx-ring-phys nic))
        (rtl8168-reg/32 nic +rtl8168-register-TNPDS+) (ldb (byte 32 0) (rtl8168-tx-ring-phys nic)))
  ;; Set max TX packet size / early TX threshold.
  (setf (rtl8168-reg/8 nic +rtl8168-register-ETThR+) #x3F)
  ;; Realtek datasheet & Linux r8169: enable TE+RE in CR before programming TCR and RCR
  ;; so RTL8169 and early RTL8168 revisions do not ignore TCR/RCR writes.
  (setf (rtl8168-reg/32 nic +rtl8168-register-RCR+) 0)
  (setf (rtl8168-reg/8 nic +rtl8168-register-CR+) (logior (ash 1 +rtl8168-CR-RE+)
                                                          (ash 1 +rtl8168-CR-TE+)))
  ;; Configure Tx: standard interframe gap, unlimited max DMA burst.
  (setf (rtl8168-reg/32 nic +rtl8168-register-TCR+)
        (logior (ash #b11 +rtl8168-TCR-IFG+)
                (ash #b0 +rtl8168-TCR-IFG2+)
                (ash #b111 +rtl8168-TCR-MXDMA+)))
  ;; Configure Rx: RTL8125/8126 require RX_FETCH_DFLT_8125 in bits 30:27 instead of legacy RXFTH.
  (setf (rtl8168-reg/32 nic +rtl8168-register-RCR+)
        (logior (if (rtl8168-8125-p nic)
                    +rtl8125-rcr-rx-fetch-dflt+
                    (ash #b111 +rtl8168-RCR-RXFTH+))
                (ash #b111 +rtl8168-RCR-MXDMA+)
                (ash 1 +rtl8168-RCR-AB+)
                (ash 1 +rtl8168-RCR-AM+)
                (ash 1 +rtl8168-RCR-APM+)))
  ;; Clear RXDV_GATED_EN (MISC bit 19) on PCIe 8168E+/8125/8126 (UEFI PXE/UNDI often leaves it set).
  (when (or (rtl8168-8125-p nic)
            (member (rtl8168-device-id nic) '(#x8168 #x8136)))
    (let ((misc (rtl8168-reg/32 nic +rtl8168-register-MISC+)))
      (when (logtest misc +rtl8168-MISC-RXDV-GATED-EN+)
        (setf (rtl8168-reg/32 nic +rtl8168-register-MISC+)
              (logandc2 misc +rtl8168-MISC-RXDV-GATED-EN+)))))
  ;; Re-lock config registers.
  (setf (rtl8168-reg/8 nic +rtl8168-register-9346CR+) +rtl8168-9346CR-lock+)
  ;; Ensure PHY is awake and auto-negotiating.
  (rtl8168-ensure-phy-up nic)
  ;; Clear stale interrupt status and unmask IRQs (including LinkChg).
  (rtl8168-ack-isr nic #xFFFFFFFF)
  (rtl8168-write-imr nic +rtl8168-imr-mask+)
  ;; Flush posted MMIO writes.
  (rtl8168-reg/8 nic +rtl8168-register-CR+)
  t)

(defmacro with-rtl8168-access ((nic &optional (inaccessible-form '(throw 'disconnect nil))) &body body)
  `(sup:with-device-access ((rtl8168-boot-id ,nic) ,inaccessible-form)
     ,@body))

(defun rtl8168-stop-hardware (nic)
  "Mask IRQs and stop RX/TX DMA engines. Caller must hold TX lock and device access."
  (rtl8168-write-imr nic 0)
  (setf (rtl8168-reg/8 nic +rtl8168-register-CR+) 0)
  (rtl8168-reg/8 nic +rtl8168-register-CR+)
  (setf (rtl8168-reg/8 nic +rtl8168-register-CR+) (ash 1 +rtl8168-CR-RST+))
  (loop repeat 20
        until (not (logbitp +rtl8168-CR-RST+ (rtl8168-reg/8 nic +rtl8168-register-CR+)))
        do (sleep 0.002))
  (rtl8168-ack-isr nic #xFFFFFFFF)
  (rtl8168-reg/8 nic +rtl8168-register-CR+))

(defun rtl8168-release-dma (nic)
  ;; Stop DMA under TX lock before releasing physical pages on same-boot detach.
  (with-mutex ((rtl8168-tx-lock nic))
    (with-rtl8168-access (nic nil)
      (rtl8168-stop-hardware nic)
      (flet ((rel (phys pages)
               (when (and phys (plusp pages))
                 (sup::release-physical-pages (truncate phys sup::+4k-page-size+) pages))))
        (let ((tx-rp (rtl8168-tx-ring-phys nic))   (tx-rpg (rtl8168-tx-ring-pages nic))
              (rx-rp (rtl8168-rx-ring-phys nic))   (rx-rpg (rtl8168-rx-ring-pages nic))
              (tx-bp (rtl8168-tx-bounce-phys nic)) (tx-bpg (rtl8168-tx-bounce-pages nic))
              (rx-bp (rtl8168-rx-bounce-phys nic)) (rx-bpg (rtl8168-rx-bounce-pages nic)))
          (setf (rtl8168-tx-ring-phys nic) nil   (rtl8168-tx-ring-virt nic) nil   (rtl8168-tx-ring-pages nic) 0
                (rtl8168-rx-ring-phys nic) nil   (rtl8168-rx-ring-virt nic) nil   (rtl8168-rx-ring-pages nic) 0
                (rtl8168-tx-bounce-phys nic) nil (rtl8168-tx-bounce-virt nic) nil (rtl8168-tx-bounce-pages nic) 0
                (rtl8168-rx-bounce-phys nic) nil (rtl8168-rx-bounce-virt nic) nil (rtl8168-rx-bounce-pages nic) 0)
          (rel tx-rp tx-rpg)
          (rel rx-rp rx-rpg)
          (rel tx-bp tx-bpg)
          (rel rx-bp rx-bpg))))))

(defun rtl8168-setup-interrupts (nic)
  (let* ((loc (rtl8168-pci-location nic))
         (msi-event (sync:make-event :name `(rtl8168-msi ,nic) :state nil)))
    (multiple-value-bind (att irq vector)
        (pci:pci-enable-msi-event loc msi-event nic)
      (declare (ignore irq))
      (cond (att
             (setf (rtl8168-msi-event nic) msi-event
                   (rtl8168-msi-vector nic) vector)
             (debug-print-line "RTL8168 enabled PCI MSI vector " vector)
             t)
            ((and (rtl8168-irq nic) (< (rtl8168-irq nic) #xFF))
             ;; Disable MSI/MSI-X left active by firmware so legacy INTx is not suppressed.
             (pci::pci-disable-msi-cap loc)
             (pci::pci-disable-msix-cap loc)
             (setf (pci:pci-interrupt-disabled loc) nil
                   (rtl8168-irq-handler nic) (make-simple-irq (rtl8168-irq nic)))
             (simple-irq-attach (rtl8168-irq-handler nic))
             (debug-print-line "RTL8168 using legacy INTx IRQ " (rtl8168-irq nic))
             t)
            (t
             (debug-print-line "RTL8168 failed to configure MSI or legacy IRQ")
             nil)))))

(defun rtl8168-teardown-interrupts (nic)
  (when (rtl8168-msi-vector nic)
    (pci:pci-disable-msi (rtl8168-pci-location nic) (rtl8168-msi-vector nic))
    (setf (rtl8168-msi-vector nic) nil))
  (when (rtl8168-irq-handler nic)
    (with-rtl8168-access (nic nil)
      (simple-irq-mask (rtl8168-irq-handler nic)))))

(defun rtl8168-valid-mac-p (mac)
  (and (integerp mac)
       (not (zerop mac))
       (not (eql mac #xFFFFFFFFFFFF))
       (zerop (logand mac 1))))

(defun rtl8168-initialize (nic)
  (with-rtl8168-access (nic nil)
    (let ((xid (logand (rtl8168-reg/32 nic +rtl8168-register-TCR+) #x7CF00000)))
      (debug-print-line "Initializing RTL8168 dev " (rtl8168-device-id nic)
                        " XID " xid " IO " (rtl8168-io-base nic)))
    (setf (pci:pci-bus-master-enabled (rtl8168-pci-location nic)) t)
    ;; Read and validate the MAC address.
    (loop with mac = 0
          for i below 6
          do (setf (ldb (byte 8 (* i 8)) mac) (rtl8168-reg/8 nic (+ +rtl8168-register-ID0+ i)))
          finally (when (not (rtl8168-valid-mac-p mac))
                    (debug-print-line "RTL8168 invalid MAC address: " mac)
                    (return-from rtl8168-initialize nil))
                  (setf (rtl8168-mac nic) mac))
    (debug-print-line "RTL8168 MAC address is " (rtl8168-mac nic))
    ;; Allocate TX & RX descriptor rings and bounce buffers.
    (setf (values (rtl8168-tx-ring-phys nic)
                  (rtl8168-tx-ring-virt nic)
                  (rtl8168-tx-ring-pages nic))
          (rtl8168-allocate-ring "TX" +rtl8168-n-tx-descriptors+))
    (setf (values (rtl8168-rx-ring-phys nic)
                  (rtl8168-rx-ring-virt nic)
                  (rtl8168-rx-ring-pages nic))
          (rtl8168-allocate-ring "RX" +rtl8168-n-rx-descriptors+))
    (setf (values (rtl8168-tx-bounce-phys nic)
                  (rtl8168-tx-bounce-virt nic)
                  (rtl8168-tx-bounce-pages nic))
          (rtl8168-allocate-bounce "TX" +rtl8168-n-tx-descriptors+))
    (setf (values (rtl8168-rx-bounce-phys nic)
                  (rtl8168-rx-bounce-virt nic)
                  (rtl8168-rx-bounce-pages nic))
          (rtl8168-allocate-bounce "RX" +rtl8168-n-rx-descriptors+))
    (when (not (and (rtl8168-tx-ring-phys nic)
                    (rtl8168-rx-ring-phys nic)
                    (rtl8168-tx-bounce-phys nic)
                    (rtl8168-rx-bounce-phys nic)))
      (debug-print-line "RTL8168 DMA allocation failed")
      (return-from rtl8168-initialize nil))
    (when (not (rtl8168-setup-interrupts nic))
      (return-from rtl8168-initialize nil))
    (when (not (rtl8168-reset nic))
      (rtl8168-teardown-interrupts nic)
      (debug-print-line "RTL8168 reset failed")
      (return-from rtl8168-initialize nil))
    ;; Unmask legacy INTx only after hardware reset and IMR programming succeed.
    (when (rtl8168-irq-handler nic)
      (simple-irq-unmask (rtl8168-irq-handler nic)))
    (debug-print-line "RTL8168 link "
                      (if (logbitp +rtl8168-PHYStatus-LinkStatus+
                                   (rtl8168-reg/8 nic +rtl8168-register-PHYStatus+))
                          "UP" "DOWN")))
  (nic:register-network-card nic)
  t)

(defun rtl8168-reclaim-tx (nic)
  "Reclaim completed TX descriptors. Caller must hold TX lock and device access."
  (let ((ring (rtl8168-tx-ring-virt nic))
        (used (rtl8168-tx-used-count nic))
        (tail (rtl8168-tx-tail nic)))
    (declare (type fixnum used tail))
    (loop
      (when (zerop used)
        (return))
      (when (logbitp +rtl8168-descriptor-OWN+ (rtl8168-descriptor-flags ring tail))
        (return))
      (decf used)
      (setf tail (rem (1+ tail) +rtl8168-n-tx-descriptors+)))
    (setf (rtl8168-tx-used-count nic) used
          (rtl8168-tx-tail nic) tail)
    (- +rtl8168-n-tx-descriptors+ used)))

(defmethod nic:transmit-packet ((nic rtl8168) packet)
  (let ((len (nic:packet-length packet)))
    (when (> len +rtl8168-mtu+)
      (error "Packet exceeds MTU (~D > ~D)." len +rtl8168-mtu+))
    (when (zerop len)
      (return-from nic:transmit-packet))
    (let ((free-event (rtl8168-tx-free-event nic))
          (boot-id (rtl8168-boot-id nic)))
      (loop
        (let ((sent nil)
              (detached nil))
          (with-mutex ((rtl8168-tx-lock nic))
            (with-rtl8168-access (nic (setf detached t))
              (let ((ring (rtl8168-tx-ring-virt nic))
                    (bounce (rtl8168-tx-bounce-virt nic)))
                (cond ((or (not ring) (not bounce))
                       (setf detached t))
                      (t
                       (let ((free-count (rtl8168-reclaim-tx nic)))
                         (cond ((plusp free-count)
                                (let* ((current (rtl8168-tx-current nic))
                                       (address (+ bounce (* current +rtl8168-bounce-stride+)))
                                       (tx-len (max len 60)))
                                  (nic:copy-packet-to-dma address packet)
                                  ;; Zero-pad runt frames to 60 bytes (hardware appends 4-byte FCS).
                                  (loop for i fixnum from len below tx-len
                                        do (setf (sys.int::memref-unsigned-byte-8 address i) 0))
                                  (setf (rtl8168-descriptor-vlan ring current) 0)
                                  (sys.int::dma-write-barrier)
                                  (setf (rtl8168-descriptor-flags ring current)
                                        (logior (ash tx-len +rtl8168-descriptor-Frame_Length+)
                                                (ash 1 +rtl8168-descriptor-OWN+)
                                                (if (eql current (1- +rtl8168-n-tx-descriptors+))
                                                    (ash 1 +rtl8168-descriptor-EOR+)
                                                    0)
                                                (ash 1 +rtl8168-descriptor-FS+)
                                                (ash 1 +rtl8168-descriptor-LS+)))
                                  (sys.int::dma-write-barrier)
                                  (rtl8168-kick-tx nic)
                                  (incf (rtl8168-tx-used-count nic))
                                  (setf (rtl8168-tx-current nic)
                                        (rem (1+ current) +rtl8168-n-tx-descriptors+))
                                  (incf (rtl8168-tx-octets nic) len)
                                  (incf (rtl8168-tx-count nic))
                                  (setf sent t)))
                               (t
                                (setf (sync:event-state free-event) nil)
                                (when (plusp (rtl8168-reclaim-tx nic))
                                  (setf (sync:event-state free-event) t))))))))))
          (when (or sent detached)
            (return))
          (sync:wait-for-objects-with-timeout 0.01 free-event boot-id))))))

(defmethod nic:link-up-p ((nic rtl8168))
  (with-rtl8168-access (nic nil)
    (logbitp +rtl8168-PHYStatus-LinkStatus+
             (rtl8168-reg/8 nic +rtl8168-register-PHYStatus+))))

(defmethod nic:statistics ((nic rtl8168))
  (values (rtl8168-rx-octets nic)
          (rtl8168-rx-count nic)
          (+ (rtl8168-rx-errors nic) (nic:rx-dropped nic))
          (rtl8168-tx-octets nic)
          (rtl8168-tx-count nic)
          (rtl8168-tx-errors nic)
          0))

(defun rtl8168-receive-processing (nic)
  (let ((ring (rtl8168-rx-ring-virt nic))
        (bounce (rtl8168-rx-bounce-virt nic)))
    (when (or (not ring) (not bounce))
      (return-from rtl8168-receive-processing))
    (loop
      (let ((done nil))
        (with-rtl8168-access (nic)
          (let ((current (rtl8168-rx-current nic)))
            (declare (type fixnum current))
            (dotimes (i +rtl8168-rx-batch-limit+)
              (let ((flags (rtl8168-descriptor-flags ring current)))
                (when (logbitp +rtl8168-descriptor-OWN+ flags)
                  (setf done t)
                  (return))
                (let* ((raw-len (ldb (byte 14 +rtl8168-descriptor-Frame_Length+) flags))
                       ;; Realtek includes the 4-byte Ethernet FCS in Frame_Length.
                       (pkt-len (- raw-len 4)))
                  (cond ((and (logbitp +rtl8168-descriptor-FS+ flags)
                              (logbitp +rtl8168-descriptor-LS+ flags)
                              (not (logbitp +rtl8168-descriptor-RES+ flags))
                              (<= 14 pkt-len +rtl8168-mtu+))
                         (let ((buffer (make-array pkt-len :element-type '(unsigned-byte 8)))
                               (address (+ bounce (* current +rtl8168-bounce-stride+))))
                           (nic:copy-from-dma buffer 0 address pkt-len)
                           (incf (rtl8168-rx-octets nic) pkt-len)
                           (incf (rtl8168-rx-count nic))
                           (nic:device-received-packet nic buffer)))
                        (t
                         (incf (rtl8168-rx-errors nic)))))
                ;; Hand descriptor back to the NIC.
                (setf (rtl8168-descriptor-vlan ring current) 0)
                (sys.int::dma-write-barrier)
                (setf (rtl8168-descriptor-flags ring current)
                      (logior (ash +rtl8168-rx-buf-size+ +rtl8168-descriptor-Frame_Length+)
                              (ash 1 +rtl8168-descriptor-OWN+)
                              (if (eql current (1- +rtl8168-n-rx-descriptors+))
                                  (ash 1 +rtl8168-descriptor-EOR+)
                                  0)))
                (setf current (rem (1+ current) +rtl8168-n-rx-descriptors+))))
            (setf (rtl8168-rx-current nic) current)))
        (when done
          (return))))))

(defun dump (nic)
  (describe nic)
  (with-rtl8168-access (nic (format t " (device inaccessible / stale)~%"))
    (format t " ID: ~2,'0X:~2,'0X:~2,'0X:~2,'0X:~2,'0X:~2,'0X~%"
            (rtl8168-reg/8 nic +rtl8168-register-ID0+)
            (rtl8168-reg/8 nic (+ +rtl8168-register-ID0+ 1))
            (rtl8168-reg/8 nic (+ +rtl8168-register-ID0+ 2))
            (rtl8168-reg/8 nic (+ +rtl8168-register-ID0+ 3))
            (rtl8168-reg/8 nic (+ +rtl8168-register-ID0+ 4))
            (rtl8168-reg/8 nic (+ +rtl8168-register-ID0+ 5)))
    (format t " PHYStatus: ~2,'0X  Link: ~A~%"
            (rtl8168-reg/8 nic +rtl8168-register-PHYStatus+)
            (if (nic:link-up-p nic) "UP" "DOWN"))))

(defun rtl8168-worker-body (nic wait-obj msi-p)
  (sync:wait-for-objects wait-obj (rtl8168-boot-id nic))
  (let ((isr-acc 0)
        (overflow nil))
    (with-rtl8168-access (nic)
      ;; Mask IMR first (and flush), ack all enabled ISR causes, then re-enable IMR
      ;; BEFORE draining RX/TX so (ISR & IMR) is guaranteed to transition 0 -> non-zero
      ;; on any new interrupt (preventing lost PCIe MSI edges) and IMR is never masked
      ;; across packet processing.
      (rtl8168-write-imr nic 0)
      (rtl8168-reg/8 nic +rtl8168-register-CR+)
      (when msi-p
        (setf (sync:event-state wait-obj) nil))
      (dotimes (i 16)
        (let ((isr (logand (rtl8168-read-isr nic) +rtl8168-imr-mask+)))
          (when (zerop isr)
            (return))
          (setf isr-acc (logior isr-acc isr))
          (rtl8168-ack-isr nic isr)))
      (cond ((logbitp +ISR-FOVW+ isr-acc)
             (debug-print-line nic ": Rx FIFO overflow! Resetting!")
             (incf (rtl8168-rx-errors nic))
             (let ((ok (with-mutex ((rtl8168-tx-lock nic))
                         (rtl8168-reset nic))))
               (when (not ok)
                 (throw 'disconnect nil)))
             (setf (sync:event-state (rtl8168-tx-free-event nic)) t
                   overflow t))
            (t
             (rtl8168-write-imr nic +rtl8168-imr-mask+)
             (rtl8168-reg/8 nic +rtl8168-register-CR+)))
      (when (not msi-p)
        (simple-irq-unmask wait-obj)))
    (when (not overflow)
      (rtl8168-receive-processing nic)
      (when (logbitp +ISR-TOK+ isr-acc)
        (setf (sync:event-state (rtl8168-tx-free-event nic)) t))
      (when (logbitp +ISR-PUN/LinkChg+ isr-acc)
        (debug-print-line nic ": link status change -> "
                          (if (nic:link-up-p nic) "UP" "DOWN"))
        (nic:notify-link-change nic)))))

(defun rtl8168-worker (nic)
  (when (not (rtl8168-initialize nic))
    (rtl8168-release-dma nic)
    (return-from rtl8168-worker))
  (let ((wait-obj (or (rtl8168-msi-event nic) (rtl8168-irq-handler nic)))
        (msi-p (not (null (rtl8168-msi-event nic)))))
    (catch 'disconnect
      (unwind-protect
           (loop
             (rtl8168-worker-body nic wait-obj msi-p))
        (setf (sync:event-state (rtl8168-tx-free-event nic)) t)
        (rtl8168-teardown-interrupts nic)
        (nic:unregister-network-card nic)
        (rtl8168-release-dma nic)))))

(defun rtl8168-allocate-ring (name size)
  (let* ((n-pages (ceiling (* size +rtl8168-descriptor-size+)
                           mezzano.supervisor::+4k-page-size+))
         (descriptor-frame (or (mezzano.supervisor::allocate-physical-pages n-pages)
                               (progn
                                 (debug-print-line "Unable to allocate memory for RTL8168 " name " descriptor ring.")
                                 (return-from rtl8168-allocate-ring (values nil nil 0)))))
         (phys (* descriptor-frame mezzano.supervisor::+4k-page-size+))
         (virt (mezzano.supervisor::convert-to-pmap-address phys)))
    (dotimes (i (* size +rtl8168-descriptor-size+))
      (setf (sys.int::memref-unsigned-byte-8 virt i) 0))
    (debug-print-line "RTL8168 " name " ring at " phys)
    (values phys virt n-pages)))

(defun rtl8168-allocate-bounce (name size)
  (let* ((n-pages (ceiling (* size +rtl8168-bounce-stride+)
                           mezzano.supervisor::+4k-page-size+))
         (descriptor-frame (or (mezzano.supervisor::allocate-physical-pages n-pages)
                               (progn
                                 (debug-print-line "Unable to allocate memory for RTL8168 " name " bounce buffer.")
                                 (return-from rtl8168-allocate-bounce (values nil nil 0)))))
         (phys (* descriptor-frame mezzano.supervisor::+4k-page-size+))
         (virt (mezzano.supervisor::convert-to-pmap-address phys)))
    (debug-print-line "RTL8168 " name " bounce buffer at " phys)
    (values phys virt n-pages)))

(defmethod nic:mtu ((nic rtl8168))
  +rtl8168-mtu+)

(pci:define-pci-driver rtl8168 rtl8168-pci-register
  ((#x10EC #x8168) ; RTL8111/8168 PCIe GbE
   (#x10EC #x8169) ; RTL8169 PCI GbE
   (#x10EC #x8167) ; RTL8169SC/8110SC
   (#x10EC #x8136) ; RTL810xE PCIe Fast Ethernet
   (#x10EC #x8125) ; RTL8125 2.5GbE
   (#x10EC #x8126) ; RTL8126 5GbE
   (#x10EC #x3000)) ; Killer E3000 (RTL8125)
  ())

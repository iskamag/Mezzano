;;;; xHCI controller and root ports. The disk thread must be able to make
;;;; progress without the pageable USB stack, even during GC and snapshots.
;;;; See xHCI 1.2 sections 4.2, 4.3, 4.9 and 7.

(defpackage :mezzano.driver.usb.xhci
  (:use :cl)
  (:local-nicknames (:sup :mezzano.supervisor)
                    (:pci :mezzano.supervisor.pci)
                    (:sys.int :mezzano.internals))
  (:export #:probe))

(in-package :mezzano.driver.usb.xhci)

(sys.int::defglobal *controllers*)

(defun pci::xhci-initialize ()
  (setf *controllers* nil))

;; The first page contains the DCBAA and one event ring segment descriptor.
;; Keep each ring within a page so no segment crosses a 64 KiB boundary.
(defconstant +erst+ #x800)
(defconstant +commands+ #x1000)
(defconstant +events+ #x2000)
(defconstant +scratch-array+ #x3000)
(defconstant +scratch-pages+ #x5000)
(defconstant +ring-size+ 256)

(defstruct (ring (:area :wired))
  virt phys (tail 0) (cycle 1))

(defstruct (controller (:area :wired))
  device regs op doorbells interrupter ports stride max-slots
  dma commands (head 0) (cycle 1) (lock (sup::place-spinlock-initializer))
  ;; Only the boot thread, then the disk thread, submits synchronous TDs.
  completion status pointer failed
  slots inputs wake msix interrupt worker)

;; Per slot: output context, input context, EP0 ring, descriptor page,
;; BOT wrappers and a private page for data. No outstanding DMA can
;; reference pager-owned memory if a device disappears during a transfer.
(defconstant +input+ #x1000)
(defconstant +control+ #x2000)
(defconstant +descriptor+ #x3000)
(defconstant +wrappers+ #x4000)
(defconstant +data+ #x5000)

(defstruct (slot (:area :wired))
  hc id port speed dma (control-tail 0) vendor product
  endpoints in out (tag 0) offline sectors writable)

;; Each endpoint owns a ring and a separate data area for interrupt IN.
(defstruct (endpoint (:area :wired))
  slot dci dma ring kind interface packet
  pending length (reports 0))

(defun fail (reason)
  (sup:debug-print-line "xHCI: " reason)
  (throw 'xhci-failure nil))

(defun elapsed-us (start)
  (sup:high-precision-time-units-to-internal-time-units
   (- (sup:get-high-precision-timer) start)))

(defun delay-us (us)
  ;; During PCI detection the boot thread is still the world stopper.
  (let ((start (sup:get-high-precision-timer)))
    (loop while (< (elapsed-us start) us))))

(defun allocate-dma (pages)
  (let ((dma (sup:make-dma-buffer (* pages 4096) :name "xHCI"
                                  :contiguous t :32-bit t :errorp nil)))
    (when (not dma) (fail "out of DMA memory"))
    (dotimes (i pages)
      (sup::zeroize-page (+ (sup:dma-buffer-virtual-address dma) (* i 4096))))
    dma))

(defun phys (dma offset)
  (+ (sup:dma-buffer-physical-address dma) offset))

(defun virt (dma offset)
  (+ (sup:dma-buffer-virtual-address dma) offset))

(defun reg (hc offset)
  (pci:pci-io-region/32 (controller-regs hc) offset))

(defun (setf reg) (value hc offset)
  (setf (pci:pci-io-region/32 (controller-regs hc) offset) value))

(defun write-pointer (hc offset value)
  (setf (pci:pci-io-region/64 (controller-regs hc) offset) value))

(defun wait-register (hc offset mask expected timeout)
  (loop with start = (sup:get-high-precision-timer)
        for value = (reg hc offset)
        when (= (logand value mask) expected) return value
        when (> (elapsed-us start) timeout)
          do (sup:debug-print-line "xHCI timeout at " offset " value " value)
             (fail "register timeout")))

(defun extended-capability (hc id &optional (previous 0))
  (let ((limit (pci:pci-mmio-region-length (controller-regs hc))))
    (loop for offset = (if (zerop previous)
                           (ash (reg hc #x10) -16)
                           (ldb (byte 8 8) (reg hc previous)))
                     then (ldb (byte 8 8) (reg hc previous))
          while (plusp offset)
          do (incf previous (* 4 offset))
             (when (> (+ previous 4) limit) (fail "bad capability offset"))
             (when (= (logand (reg hc previous) #xFF) id)
               (return previous)))))

(defun take-ownership (hc)
  (let ((legacy (extended-capability hc 1)))
    (when legacy
      (when (> (+ legacy 8) (pci:pci-mmio-region-length (controller-regs hc)))
        (fail "short legacy capability"))
      ;; Byte writes avoid racing the BIOS semaphore in the adjacent byte.
      (setf (pci:pci-io-region/8 (controller-regs hc) (+ legacy 3)) 1)
      (wait-register hc legacy #x10000 0 1000000)
      ;; Disable legacy SMIs and acknowledge RW1C status (table 7-5).
      (setf (reg hc (+ legacy 4))
            (logior #xE0000000 (logand #x1FEE (reg hc (+ legacy 4))))))))

;; Intel PCH vendor-specific USB port routing registers. These are not part
;; of the xHCI specification, so only whitelist tested controllers. Firmware
;; can leave routable ports assigned to EHCI or disabled; Mezzano has no EHCI
;; driver, so route all routable ports to xHCI. Enable SuperSpeed before USB2.
(defconstant +intel-pch-usb2pr+  #xD0)
(defconstant +intel-pch-usb2prm+ #xD4)
(defconstant +intel-pch-usb3pr+  #xD8)
(defconstant +intel-pch-usb3prm+ #xDC)

(defun intel-pch-route-ports (device)
  (when (and (= (pci:pci-config/16 device pci:+pci-config-vendorid+) #x8086)
             (member (pci:pci-config/16 device pci:+pci-config-deviceid+)
                     '(#x8D31))) ; Wellsburg C610/X99 PCH, D20:F0
    (setf (pci:pci-config/32 device +intel-pch-usb3pr+)
          (logior (pci:pci-config/32 device +intel-pch-usb3pr+)
                  (logand #x3F (pci:pci-config/32 device +intel-pch-usb3prm+)))
          (pci:pci-config/32 device +intel-pch-usb2pr+)
          (logior (pci:pci-config/32 device +intel-pch-usb2pr+)
                  (logand #x3FFF (pci:pci-config/32 device +intel-pch-usb2prm+))))))

(defun halt (hc)
  (let ((op (controller-op hc)))
    (setf (reg hc op) 0)
    (wait-register hc (+ op 4) 1 1 100000)))

(defun start (hc)
  (let* ((op (controller-op hc))
         (ir (controller-interrupter hc))
         (params (reg hc 8))
         (count (logior (ldb (byte 5 27) params) (ash (ldb (byte 5 21) params) 5))))
    (wait-register hc (+ op 4) #x800 0 1000000)
    (halt hc)
    (setf (reg hc op) 2)
    (delay-us 1000)
    (wait-register hc op 2 0 1000000)
    (wait-register hc (+ op 4) #x800 0 1000000)
    (when (not (logbitp 0 (reg hc (+ op 8)))) (fail "unsupported page size"))
    (let ((dma (allocate-dma (+ 5 count))))
      (setf (controller-dma hc) dma
            (controller-commands hc) (make-ring :virt (virt dma +commands+)
                                                :phys (phys dma +commands+)))
      (when (plusp count)
        (setf (sys.int::memref-unsigned-byte-64 (virt dma 0) 0)
              (phys dma +scratch-array+))
        (dotimes (i count)
          (setf (sys.int::memref-unsigned-byte-64 (virt dma +scratch-array+) i)
                (phys dma (+ +scratch-pages+ (* i 4096))))))
      (setf (sys.int::memref-unsigned-byte-64 (virt dma +erst+) 0) (phys dma +events+)
            (sys.int::memref-unsigned-byte-32 (virt dma +erst+) 2) +ring-size+)
      (sup:write-fence)
      ;; The controller may fetch the segment table as soon as ERSTBA is
      ;; written, even while halted. Firmware can leave bus mastering off.
      (setf (pci:pci-bus-master-enabled (controller-device hc)) t)
      (setf (reg hc (+ op #x38)) (controller-max-slots hc))
      (write-pointer hc (+ op #x30) (phys dma 0))
      (write-pointer hc (+ op #x18) (logior 1 (phys dma +commands+)))
      (setf (reg hc (+ ir 8)) 1)
      (write-pointer hc (+ ir #x18) (phys dma +events+))
      (write-pointer hc (+ ir #x10) (phys dma +erst+))
      (setf (reg hc op) 1)
      (when (logtest #x1004 (wait-register hc (+ op 4) 1 0 100000))
        (fail "host error during controller startup"))
      (sup:debug-print-line "xHCI ports " (controller-ports hc)
                            " scratchpads " count " context bytes " (controller-stride hc)))))

(defun put-trb (addr parameter status control)
  (setf (sys.int::memref-unsigned-byte-64 addr 0) parameter
        (sys.int::memref-unsigned-byte-32 addr 2) status)
  (sup:write-fence)
  (setf (sys.int::memref-unsigned-byte-32 addr 3) control))

(defun enqueue (ring parameter status control)
  (let ((offset (* 16 (ring-tail ring))) (cycle (ring-cycle ring)))
    (when (= (incf (ring-tail ring)) (1- +ring-size+))
      (put-trb (+ (ring-virt ring) offset 16) (ring-phys ring) 0
               (logior (ash 6 10) 2 cycle))
      (setf (ring-tail ring) 0 (ring-cycle ring) (logxor cycle 1)))
    (put-trb (+ (ring-virt ring) offset) parameter status (logior control cycle))
    (+ (ring-phys ring) offset)))

(defun doorbell (hc id target)
  (sup:write-fence)
  (setf (reg hc (+ (controller-doorbells hc) (* 4 id))) target)
  ;; Flush posted MMIO writes.
  (reg hc (+ (controller-doorbells hc) (* 4 id))))

(defun input-event (hc pointer status control)
  (let* ((id (ldb (byte 8 24) control))
         (dci (ldb (byte 5 16) control))
         (slot (and (<= 1 id (controller-max-slots hc)) (svref (controller-slots hc) id)))
         (ep (and slot (svref (slot-endpoints slot) dci))))
    (when (and ep (endpoint-kind ep))
      (let ((code (ash status -24))
            (residue (logand status #xFFFFFF)))
        (cond ((and (not (slot-offline slot))
                    (eql pointer (endpoint-pending ep))
                    (or (= code 1) (= code 13))
                    (<= residue (endpoint-packet ep)))
               (incf (endpoint-reports ep))
               (setf (endpoint-length ep) (- (endpoint-packet ep) residue)))
              (t (setf (endpoint-length ep) :error))))
      t)))

(defun port-register (hc port)
  (+ (controller-op hc) #x400 (* 16 (1- port))))

(defun port-change (hc port)
  (when (<= 1 port (controller-ports hc))
    (let* ((offset (port-register hc port))
           (status (reg hc offset)))
      (setf (reg hc offset) (logand status #xFE0200))
      (when (not (logbitp 0 status))
        (loop for i from 1 to (controller-max-slots hc)
              for slot = (svref (controller-slots hc) i)
              when (and slot (= (slot-port slot) port))
                do (setf (slot-offline slot) t)
                   (dolist (ep (controller-inputs hc))
                     (when (eq (endpoint-slot ep) slot)
                       (setf (endpoint-length ep) :error))))
        t))))

(defun drain-events (hc)
  ;; Both the input worker and the disk thread can find events for the
  ;; other. Only hold the lock while consuming already posted TRBs.
  (sup:safe-without-interrupts (hc)
    (sup::with-place-spinlock ((controller-lock hc))
      (loop with dma = (controller-dma hc)
            with wake = nil
            for i below +ring-size+
            for addr = (virt dma (+ +events+ (* 16 (controller-head hc))))
            for control = (sys.int::memref-unsigned-byte-32 addr 3)
            while (= (logand control 1) (controller-cycle hc))
            do (sup:write-fence)
               (let ((pointer (sys.int::memref-unsigned-byte-64 addr 0))
                     (status (sys.int::memref-unsigned-byte-32 addr 2))
                     (type (ldb (byte 6 10) control)))
                 (cond ((and (= type 32) (input-event hc pointer status control))
                        (setf wake t))
                       ((or (= type 32) (= type 33))
                        (setf (controller-pointer hc) pointer
                              (controller-status hc) status)
                        (sup:write-fence)
                        (setf (controller-completion hc) control))
                       ((= type 34)
                        (when (port-change hc (ldb (byte 8 24) pointer)) (setf wake t)))
                       ((= type 37) (setf (controller-failed hc) t))))
               (when (= (incf (controller-head hc)) +ring-size+)
                 (setf (controller-head hc) 0
                       (controller-cycle hc) (logxor 1 (controller-cycle hc))))
            finally
               (when (plusp i)
                 (write-pointer hc (+ (controller-interrupter hc) #x18)
                                (logior 8 (phys dma (+ +events+ (* 16 (controller-head hc)))))))
               (when wake (setf (sup:event-state (controller-wake hc)) t))))))

(defun submit (hc id target pointer)
  ;; Commands, EP0 and BOT all have one synchronous issuer. HID interrupt
  ;; TDs stay armed independently, even when a flash write takes seconds.
  (doorbell hc id target)
  (loop with start = (sup:get-high-precision-timer)
        with dma = (controller-dma hc)
        for addr = (virt dma (+ +events+ (* 16 (controller-head hc))))
        do (when (= (logand 1 (sys.int::memref-unsigned-byte-32 addr 3))
                    (controller-cycle hc))
             (drain-events hc))
           (when (or (controller-failed hc) (> (elapsed-us start) 10000000))
             (setf (controller-failed hc) t)
             (fail "completion timeout"))
           (when (controller-completion hc) (return)))
  (sup:write-fence)
  (let* ((control (controller-completion hc))
         (status (controller-status hc))
         (code (ash status -24)))
    ;; Retire this completion before the next TRB is published. A running
    ;; endpoint may consume it before we even ring the doorbell.
    (setf (controller-completion hc) nil)
    (when (not (and (= (ldb (byte 6 10) control) (if (zerop id) 33 32))
                    (= pointer (controller-pointer hc))
                    (or (zerop id)
                        (and (= (ash control -24) id)
                             (= (ldb (byte 5 16) control) target)))
                    (or (= code 1) (and (> target 1) (or (= code 6) (= code 13))))))
      (sup:debug-print-line "xHCI completion code " code " slot " id " endpoint " target)
      (fail "transfer failed"))
    (cond ((zerop id) (ash control -24))
          ((= code 6) :stall)
          (t (logand status #xFFFFFF)))))

(defun command (hc type &optional (id 0) (parameter 0) (flags 0))
  (submit hc 0 0 (enqueue (controller-commands hc) parameter 0
                          (logior (ash id 24) (ash type 10) flags))))

(defun control-request (slot setup &optional (length 0))
  ;; Enumeration and clearing stalls. Each request uses at most three
  ;; consecutive TRBs. Publish setup last so the whole TD is visible.
  (let* ((dma (slot-dma slot))
         (offset (+ +control+ (slot-control-tail slot)))
         (addr (virt dma offset))
         (size (if (zerop length) 32 48)))
    (when (or (> (+ (incf (slot-control-tail slot) size) 16) 4096)
              (> length 4096))
      (fail "control request too large"))
    (put-trb (+ addr size -16) 0 0
             (logior (ash 4 10) #x21 (if (zerop length) #x10000 0)))
    (when (plusp length)
      (put-trb (+ addr 16) (phys dma +descriptor+) length (logior (ash 3 10) #x10001)))
    (put-trb addr (logior setup (ash length 48)) 8
             (logior (ash 2 10) (if (zerop length) 0 #x30000) #x41))
    (submit (slot-hc slot) (slot-id slot) 1 (phys dma (+ offset size -16)))
    (virt dma +descriptor+)))

(defun port-protocol (hc port)
  ;; Supported Protocol capabilities are not necessarily in port order.
  (loop for cap = (extended-capability hc 2) then (extended-capability hc 2 cap)
        while cap
        do (when (> (+ cap 16) (pci:pci-mmio-region-length (controller-regs hc)))
             (fail "short protocol capability"))
           (let* ((ports (reg hc (+ cap 8)))
                  (first (logand ports #xFF))
                  (count (ldb (byte 8 8) ports)))
             (when (<= first port (+ first count -1))
               (return (values (ash (reg hc cap) -24)
                               (logand (reg hc (+ cap 12)) 31)))))
        finally (return (values nil 0))))

(defun power-ports (hc)
  (when (logbitp 3 (reg hc #x10))
    (loop for port from 1 to (controller-ports hc)
          for offset = (port-register hc port)
          when (not (logbitp 9 (reg hc offset)))
            do (setf (reg hc offset) #x200)))
  ;; Power stabilization and connect debounce, once for all ports.
  (delay-us 100000))

(defun reset-port (hc port major)
  (let* ((offset (port-register hc port))
         (status (reg hc offset))
         (ss (if major (>= major 3) (>= (ldb (byte 4 10) status) 4))))
    ;; USB3 trains automatically. A link stuck in Polling/Inactive needs
    ;; a warm reset. USB2 needs a reset even if firmware left it enabled.
    (cond ((and ss (= (logand status #x1E2) 2)))
          (t
           (setf (reg hc offset) (logior #x200 (if ss #x80000000 #x10)))
           (setf status (wait-register hc offset #x1F3 3 500000))))
    ;; PORTSC change flags are RW1C. Never echo PED (write-one-to-disable).
    (setf (reg hc offset) (logior #x200 (logand status #xFE0000)))
    (delay-us 10000)
    (ldb (byte 4 10) status)))

(defun empty-vector (size)
  (let ((vec (sys.int::make-simple-vector size :wired)))
    (dotimes (i size vec) (setf (svref vec i) nil))))

(defun input-context (slot index)
  (virt (slot-dma slot) (+ +input+ (* index (controller-stride (slot-hc slot))))))

(defun prepare-context (slot mask last)
  (let ((input (input-context slot 0))
        (context (input-context slot 1)))
    (sup::zeroize-page input)
    (setf (sys.int::memref-unsigned-byte-32 input 1) mask
          (sys.int::memref-unsigned-byte-32 context 0)
          (logior (ash last 27) (ash (slot-speed slot) 20))
          (sys.int::memref-unsigned-byte-32 context 1) (ash (slot-port slot) 16))))

(defun address-device (slot)
  (let* ((hc (slot-hc slot))
         (dma (slot-dma slot))
         (id (slot-id slot))
         (speed (slot-speed slot))
         (packet (case speed ((1 2) 8) (3 64) (t 512)))
         (ep0 (input-context slot 2)))
    (prepare-context slot 3 1)
    (setf (sys.int::memref-unsigned-byte-64 (virt (controller-dma hc) 0) id) (phys dma 0)
          (sys.int::memref-unsigned-byte-32 ep0 1)
          (logior (ash packet 16) (ash 4 3) 6)
          (sys.int::memref-unsigned-byte-64 ep0 1) (logior (phys dma +control+) 1)
          (sys.int::memref-unsigned-byte-32 ep0 4) 8)
    (command hc 11 id (phys dma +input+))
    (delay-us 2000)
    (when (= speed 1)
      ;; Full-speed devices may increase EP0's max packet size.
      (let* ((data (control-request slot #x01000680 8))
             (actual (sys.int::memref-unsigned-byte-8 data 7)))
        (when (not (member actual '(8 16 32 64))) (fail "invalid EP0 packet size"))
        (when (/= actual packet)
          (setf (sys.int::memref-unsigned-byte-32 (input-context slot 0) 1) 2
                (sys.int::memref-unsigned-byte-32 ep0 1) (ash actual 16))
          (command hc 13 id (phys dma +input+)))))
    (let ((data (control-request slot #x01000680 18)))
      (when (/= (sys.int::memref-unsigned-byte-16 data 0) #x0112)
        (fail "invalid device descriptor"))
      (setf (slot-vendor slot) (sys.int::memref-unsigned-byte-16 data 4)
            (slot-product slot) (sys.int::memref-unsigned-byte-16 data 5))
      (sup:debug-print-line "xHCI port " (slot-port slot) " speed " speed
                            " slot " id " USB " (slot-vendor slot) ":" (slot-product slot)))))

(defun interface-kind (ptr)
  (let ((class (sys.int::memref-unsigned-byte-8 ptr 5))
        (subclass (sys.int::memref-unsigned-byte-8 ptr 6))
        (protocol (sys.int::memref-unsigned-byte-8 ptr 7)))
    (when (zerop (sys.int::memref-unsigned-byte-8 ptr 3))
      (cond ((and (= class 8) (= subclass 6) (= protocol #x50)) :storage)
            ((and (= class 3) (= subclass 1))
             (case protocol (1 :keyboard) (2 :mouse)))))))

(defun interrupt-interval (speed interval)
  ;; Context interval is log2(microframes), USB 2.0 table 9-13.
  (cond ((zerop interval) (fail "zero polling interval"))
        ((<= speed 2) (+ 2 (integer-length interval)))
        ((<= interval 16) (1- interval))
        (t (fail "invalid polling interval"))))

(defun add-endpoint (slot ptr kind interface)
  (let* ((address (sys.int::memref-unsigned-byte-8 ptr 2))
         (in (logbitp 7 address))
         (dci (+ (* 2 (logand address 15)) (if in 1 0)))
         (type (logand (sys.int::memref-unsigned-byte-8 ptr 3) 3))
         (packet (sys.int::memref-unsigned-byte-16 ptr 2))
         (hid (not (eq kind :storage))))
    (when (not (and kind (if hid (and in (= type 3)) (= type 2))))
      (return-from add-endpoint nil))
    (when (or (< dci 2) (svref (slot-endpoints slot) dci) (not (<= 1 packet 1024)))
      (fail "invalid endpoint descriptor"))
    (let* ((interval (if hid (interrupt-interval (slot-speed slot)
                                                (sys.int::memref-unsigned-byte-8 ptr 6)) 0))
           (dma (allocate-dma (if hid 2 1)))
           (ep (make-endpoint :slot slot :dci dci :interface interface
                              :kind (and hid kind) :packet packet :dma dma
                              :ring (make-ring :virt (virt dma 0) :phys (phys dma 0))))
           (ctx (input-context slot (1+ dci))))
      (setf (svref (slot-endpoints slot) dci) ep
            (sys.int::memref-unsigned-byte-32 ctx 0) (ash interval 16)
            (sys.int::memref-unsigned-byte-32 ctx 1)
            (logior (ash packet 16) (ash (cond (hid 7) (in 6) (t 2)) 3) 6)
            (sys.int::memref-unsigned-byte-64 ctx 1) (logior (phys dma 0) 1)
            (sys.int::memref-unsigned-byte-32 ctx 4)
            (logior packet (if hid (ash packet 16) 0)))
      (cond (hid)
            (in (setf (slot-in slot) ep))
            (t (setf (slot-out slot) ep)))
      dci)))

(defun parse-configuration (slot data length)
  ;; Select alternate setting zero. Ignore unrelated interfaces on
  ;; composite devices, including vendor-specific keyboard controls.
  (loop with pos = 9
        with kind = nil
        with interface = nil
        with storage = nil
        with mask = 1
        with last = 1
        while (< pos length)
        do (let* ((ptr (+ data pos))
                  (size (sys.int::memref-unsigned-byte-8 ptr 0)))
             (when (not (<= 2 size (- length pos))) (fail "bad descriptor length"))
             (case (sys.int::memref-unsigned-byte-8 ptr 1)
               (4
                (when (< size 9) (fail "short interface descriptor"))
                (setf interface (sys.int::memref-unsigned-byte-8 ptr 2)
                      kind (interface-kind ptr))
                (when (eq kind :storage)
                  (if storage (setf kind nil) (setf storage interface))))
               (5
                (when (< size 7) (fail "short endpoint descriptor"))
                (let ((dci (add-endpoint slot ptr kind interface)))
                  (when dci
                    (setf mask (logior mask (ash 1 dci)) last (max dci last))))))
             (incf pos size))
        finally
           (when (and storage (not (and (slot-in slot) (slot-out slot))))
             (fail "missing bulk endpoint"))
           (return (values mask last))))

(defun configure-device (slot)
  (let* ((hc (slot-hc slot))
         (data (control-request slot #x02000680 9))
         (length (sys.int::memref-unsigned-byte-16 data 1))
         (configuration (sys.int::memref-unsigned-byte-8 data 5)))
    (when (not (and (= (sys.int::memref-unsigned-byte-16 data 0) #x0209)
                    (plusp configuration) (<= 9 length 4096)))
      (fail "invalid configuration descriptor"))
    (sup::zeroize-page data)
    (control-request slot #x02000680 length)
    (prepare-context slot 1 1)
    (multiple-value-bind (mask last) (parse-configuration slot data length)
      (when (= last 1) (return-from configure-device nil))
      (setf (sys.int::memref-unsigned-byte-32 (input-context slot 0) 1) mask
            (sys.int::memref-unsigned-byte-32 (input-context slot 1) 0)
            (logior (ash last 27) (ash (slot-speed slot) 20)))
      (command hc 12 (slot-id slot) (phys (slot-dma slot) +input+))
      (control-request slot (logior #x900 (ash configuration 16)))
      (dotimes (i 32)
        (let ((ep (svref (slot-endpoints slot) i)))
          (when (and ep (endpoint-kind ep))
            ;; HID SET_PROTOCOL(Boot). Use the interface number, not DCI.
            (control-request slot (logior #xB21 (ash (endpoint-interface ep) 32))))))
      t)))

(defun release-slot (hc id)
  ;; Never recycle memory before Disable Slot has completed.
  (command hc 10 id)
  (let ((slot (svref (controller-slots hc) id)))
    (setf (sys.int::memref-unsigned-byte-64 (virt (controller-dma hc) 0) id) 0
          (svref (controller-slots hc) id) nil)
    (when slot
      (dotimes (i 32)
        (let ((ep (svref (slot-endpoints slot) i)))
          (when ep (sup:release-dma-buffer (endpoint-dma ep)))))
      (sup:release-dma-buffer (slot-dma slot)))))

(defun probe-slot (hc id port speed)
  (let ((slot (make-slot :hc hc :id id :port port :speed speed
                         :dma (allocate-dma 6) :endpoints (empty-vector 32))))
    (setf (svref (controller-slots hc) id) slot)
    (address-device slot)
    (when (configure-device slot)
      (when (slot-in slot) (probe-storage slot))
      t)))

(defun probe-port (hc port)
  (multiple-value-bind (major type) (port-protocol hc port)
    (let* ((speed (reset-port hc port major))
           (id (command hc 9 0 0 (ash type 16))))
      (when (not (<= 1 id (controller-max-slots hc))) (fail "invalid slot ID"))
      (when (not (catch 'xhci-failure (probe-slot hc id port speed)))
        (when (not (controller-failed hc)) (release-slot hc id))))))

(defun publish-slot (hc slot)
  ;; Do not expose disks to partition probing until enumeration is done.
  (when (slot-sectors slot) (register-storage slot))
  (dotimes (i 32)
    (let ((ep (svref (slot-endpoints slot) i)))
      (when (and ep (endpoint-kind ep))
        (sup:debug-print-line "xHCI HID " (endpoint-kind ep) " endpoint " i)
        (setf (controller-inputs hc) (sys.int::cons-in-area ep (controller-inputs hc) :wired))))))

(defun enable-input-interrupts (hc)
  (declare (mezzano.compiler::closure-allocation :wired))
  (let* ((dev (controller-device hc))
         (msix (pci:pci-enable-msix dev))
         (handler (lambda (frame irq)
                    (declare (ignore frame irq))
                    ;; Acknowledge EINT before clearing IP. EHB is cleared
                    ;; when the worker or the disk thread advances ERDP.
                    (setf (reg hc (+ (controller-op hc) 4)) 8
                          (reg hc (controller-interrupter hc)) 3
                          (sup:event-state (controller-wake hc)) t)
                    :completed)))
    (when msix
      (cond ((pci:pci-configure-msix-vector msix 0 handler hc)
             (setf (controller-msix hc) msix (controller-interrupt hc) :msix))
            (t (pci:pci-disable-msix msix))))
    (when (and (not (controller-interrupt hc)) (pci:pci-enable-msi dev handler hc))
      (setf (controller-interrupt hc) :msi))
    (when (controller-interrupt hc)
      (setf (reg hc (controller-interrupter hc)) 3
            (reg hc (controller-op hc)) 5))))

(defun open-controller (device)
  (let ((bar (pci:pci-bar device 0)))
    (when (not (and (member (pci::decode-pci-bar-type bar) '(:mmio-32 :mmio-64))
                    (plusp (logand bar -16)) (pci:pci-bar-size device 0)))
      (fail "unassigned controller BAR")))
  (let ((regs (pci:pci-io-region device 0)))
    (when (not (pci:pci-mmio-region-p regs)) (fail "no MMIO BAR"))
    (let* ((params (pci:pci-io-region/32 regs 4))
           (slots (logand params #xFF))
           (ports (ash params -24))
           (op (pci:pci-io-region/8 regs 0))
           (ir (+ #x20 (logand (pci:pci-io-region/32 regs #x18) -32)))
           (db (logand (pci:pci-io-region/32 regs #x14) -4))
           (size (pci:pci-mmio-region-length regs)))
      (when (or (zerop slots) (zerop ports) (< op #x20)
                (> (+ op #x400 (* ports 16)) size)
                (> (+ ir 32) size) (> (+ db (* (1+ slots) 4)) size))
        (fail "invalid register layout"))
      (make-controller :device device :regs regs :op op :ports ports
                       :stride (if (logbitp 2 (pci:pci-io-region/32 regs #x10)) 64 32)
                       :doorbells db :interrupter ir :max-slots slots
                       :slots (empty-vector (1+ slots))
                       :wake (sup:make-event :name "xHCI input")))))

(defun pci::xhci-pci-register (device)
  (catch 'xhci-failure
    (let ((hc (open-controller device)))
      (take-ownership hc)
      (intel-pch-route-ports device)
      (when (not (catch 'xhci-failure (start hc) t))
        (setf (pci:pci-bus-master-enabled device) nil)
        (fail "controller failed to start"))
      (setf *controllers* (sys.int::cons-in-area hc *controllers* :wired))
      (power-ports hc)
      (loop for port from 1 to (controller-ports hc)
            until (controller-failed hc)
            when (logbitp 0 (reg hc (port-register hc port)))
              do (catch 'xhci-failure (probe-port hc port)))
      (cond ((controller-failed hc)
             (setf (pci:pci-bus-master-enabled device) nil))
            (t
             (loop for i from 1 to (controller-max-slots hc)
                   for slot = (svref (controller-slots hc) i)
                   when (and slot (not (slot-offline slot)))
                     do (publish-slot hc slot))
             (when (controller-inputs hc) (enable-input-interrupts hc))))
      hc)))

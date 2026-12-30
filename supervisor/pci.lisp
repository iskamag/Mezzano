;;;; PCI bus driver

(defpackage :mezzano.supervisor.pci
  (:use :cl)
  (:local-nicknames (:sup :mezzano.supervisor)
                    (:sys.int :mezzano.internals))
  (:export #:pci-device
           #:pci-device-location
           #:pci-device-boot-id
           #:pci-config/8
           #:pci-config/16
           #:pci-config/32
           #:pci-raw-config-read
           #:pci-raw-config-write
           #:pci-base-class
           #:pci-sub-class
           #:pci-programming-interface
           #:pci-bar
           #:pci-bar-size
           #:pci-io-region
           #:pci-map-bar-region
           #:pci-mmio-region
           #:pci-mmio-region-p
           #:pci-mmio-region-physical-address
           #:pci-mmio-region-virtual-address
           #:pci-mmio-region-length
           #:pci-mmio-region-cache-mode
           #:pci-io-region/8
           #:pci-io-region/16
           #:pci-io-region/32
           #:pci-io-region/64
           #:pci-io-region/le16
           #:pci-io-region/le32
           #:pci-io-region/le64
           #:pci-intr-line
           #:pci-bus-master-enabled
           #:pci-interrupt-disabled
           #:pci-find-capability
           #:pci-get-vendor-capability
           #:pci-enable-msi
           #:pci-enable-msi-event
           #:pci-disable-msi
           #:pci-msix
           #:pci-msix-table-size
           #:pci-enable-msix
           #:pci-configure-msix-vector
           #:pci-configure-msix-event
           #:pci-disable-msix
           #:map-pci-devices
           #:define-pci-driver

           #:+pci-config-vendorid+
           #:+pci-config-deviceid+
           #:+pci-config-command+
           #:+pci-config-status+
           #:+pci-config-revid+
           #:+pci-config-classcode+
           #:+pci-config-cachelinesz+
           #:+pci-config-latency-timer+
           #:+pci-config-hdr-type+
           #:+pci-config-bist+
           #:+pci-config-bar-start+
           #:+pci-config-cardbus-cis+
           #:+pci-config-subvendorid+
           #:+pci-config-subdeviceid+
           #:+pci-config-ex-rom-base+
           #:+pci-config-capabilities+
           #:+pci-config-intr-line+
           #:+pci-config-intr-pin+
           #:+pci-config-min-gnt+
           #:+pci-config-max-lat+

           #:+pci-bridge-htype+
           #:+pci-bridge-primary-bus+
           #:+pci-bridge-secondary-bus+
           #:+pci-bridge-subordinate-bus+
           #:+pci-bridge-secondary-latency+
           #:+pci-bridge-io-base+
           #:+pci-bridge-io-limit+
           #:+pci-bridge-secondary-status+

           #:+pci-command-bus-master+
           #:+pci-command-interrupt-disable+

           #:+pci-status-interrupt-status+
           #:+pci-status-capabilities-list+

           #:+pci-capability-vendor+
           #:+pci-capability-next+
           #:+pci-capability-length+
           #:+pci-capability-vendor-type+

           #:+pci-capability-id-msi+
           #:+pci-capability-id-vendor+
           #:+pci-capability-id-msix+))

(in-package :mezzano.supervisor.pci)

;; Layout of CONFIG-ADDRESS register:
;; 31|30      24|23      16|15      11|10      8|7      2|1|0|
;; |E| Reserved |    Bus   |  Device  |Function |Register|0|0|
;; E = Enable bit

(defconstant +pci-config-address+ #x0CF8)
(defconstant +pci-config-data+    #x0CFC)

(defconstant +pci-config-vendorid+      #x00)
(defconstant +pci-config-deviceid+      #x02)
(defconstant +pci-config-command+       #x04)
(defconstant +pci-config-status+        #x06)
(defconstant +pci-config-revid+         #x08)
(defconstant +pci-config-classcode+     #x09)
(defconstant +pci-config-cachelinesz+   #x0C)
(defconstant +pci-config-latency-timer+ #x0D)
(defconstant +pci-config-hdr-type+      #x0E)
(defconstant +pci-config-bist+          #x0F)
(defconstant +pci-config-bar-start+     #x10)
(defconstant +pci-config-cardbus-cis+   #x28)
(defconstant +pci-config-subvendorid+   #x2C)
(defconstant +pci-config-subdeviceid+   #x2E)
(defconstant +pci-config-ex-rom-base+   #x30)
(defconstant +pci-config-capabilities+  #x34)
(defconstant +pci-config-intr-line+     #x3C)
(defconstant +pci-config-intr-pin+      #x3D)
(defconstant +pci-config-min-gnt+       #x3E)
(defconstant +pci-config-max-lat+       #x3F)

(defconstant +pci-standard-htype+           #x00)

(defconstant +pci-bridge-htype+             #x01)
(defconstant +pci-bridge-primary-bus+       #x18)
(defconstant +pci-bridge-secondary-bus+     #x19)
(defconstant +pci-bridge-subordinate-bus+   #x1A)
(defconstant +pci-bridge-secondary-latency+ #x1B)
(defconstant +pci-bridge-io-base+           #x1C)
(defconstant +pci-bridge-io-limit+          #x1D)
(defconstant +pci-bridge-secondary-status+  #x1E)

(defconstant +pci-command-io-space+ 0)
(defconstant +pci-command-memory-space+ 1)
(defconstant +pci-command-bus-master+ 2)
(defconstant +pci-command-interrupt-disable+ 10)

(defconstant +pci-status-interrupt-status+ 3)
(defconstant +pci-status-capabilities-list+ 4)

(defconstant +pci-capability-id+ 0)
(defconstant +pci-capability-vendor+ 0)
(defconstant +pci-capability-next+ 1)
(defconstant +pci-capability-length+ 2)
(defconstant +pci-capability-vendor-type+ 3)

(defconstant +pci-capability-id-msi+ #x05)
(defconstant +pci-capability-id-vendor+ #x09)
(defconstant +pci-capability-id-msix+ #x11)

(defconstant +pci-base-class-bridge+ #x06)
(defconstant +pci-max-buses+ 256)

;; MSI capability register offsets and control bits.
(defconstant +pci-msi-control+ 2)
(defconstant +pci-msi-address-low+ 4)
(defconstant +pci-msi-address-high+ 8)
(defconstant +pci-msi-data-32+ 8)
(defconstant +pci-msi-mask-32+ 12)
(defconstant +pci-msi-data-64+ 12)
(defconstant +pci-msi-mask-64+ 16)
(defconstant +pci-msi-control-enable+ 0)
(defconstant +pci-msi-control-mme-mask+ #x0070)
(defconstant +pci-msi-control-64-bit+ 7)
(defconstant +pci-msi-control-per-vector-mask+ 8)

;; MSI-X capability register offsets, control bits, and table entry layout.
(defconstant +pci-msix-control+ 2)
(defconstant +pci-msix-table+ 4)
(defconstant +pci-msix-control-enable+ 15)
(defconstant +pci-msix-control-function-mask+ 14)
(defconstant +pci-msix-entry-size+ 16)
(defconstant +pci-msix-entry-address-low+ 0)
(defconstant +pci-msix-entry-address-high+ 4)
(defconstant +pci-msix-entry-data+ 8)
(defconstant +pci-msix-entry-control+ 12)
(defconstant +pci-msix-entry-control-mask+ 1)

(sys.int::defglobal *pci-config-lock* :unlocked)

(sys.int::defglobal *pci-devices*)
(sys.int::defglobal *pci-late-probe-devices*)

(defstruct (pci-device
             (:area :wired))
  address
  vendor-id
  device-id
  boot-id
  claimed
  parent-bridge
  irq)

(defun make-pci-address (bus device function)
  (declare (type (integer 0 255) bus)
           (type (integer 0 31) device)
           (type (integer 0 7) function))
  (logior #x80000000
          (ash bus 16)
          (ash device 11)
          (ash function 8)))

(defun pci-set-config-address (address register)
  (setf (sys.int::io-port/32 +pci-config-address+)
        (logior address (logand register #b11111100))))

(defun pci-probe-vendor-id (address)
  (sup:safe-without-interrupts (address)
    (sup:with-symbol-spinlock (*pci-config-lock*)
      (pci-set-config-address address +pci-config-vendorid+)
      (sys.int::io-port/16 +pci-config-data+))))

(defun pci-raw-config-read (bus device function register width)
  (when (and (or (eql width 8) (eql width 16) (eql width 32))
             (<= 0 bus 255)
             (<= 0 device 31)
             (<= 0 function 7)
             (let ((bytes (ash width -3)))
               (and (<= 0 register (- 256 bytes))
                    (zerop (logand register (1- bytes))))))
    (let ((addr (make-pci-address bus device function)))
      (sup:safe-without-interrupts (addr register width)
        (sup:with-symbol-spinlock (*pci-config-lock*)
          (pci-set-config-address addr register)
          (case width
            (8  (sys.int::io-port/8 (+ +pci-config-data+ (logand register #b11))))
            (16 (sys.int::io-port/16 (+ +pci-config-data+ (logand register #b10))))
            (32 (sys.int::io-port/32 +pci-config-data+))
            (t  0)))))))

(defun pci-raw-config-write (bus device function register width value)
  (when (and (or (eql width 8) (eql width 16) (eql width 32))
             (<= 0 bus 255)
             (<= 0 device 31)
             (<= 0 function 7)
             (let ((bytes (ash width -3)))
               (and (<= 0 register (- 256 bytes))
                    (zerop (logand register (1- bytes))))))
    (let ((addr (make-pci-address bus device function))
          (packed (logior (ash width 32) (ldb (byte 32 0) value))))
      (sup:safe-without-interrupts (addr register packed)
        (let ((w (ash packed -32))
              (v (ldb (byte 32 0) packed)))
          (sup:with-symbol-spinlock (*pci-config-lock*)
            (pci-set-config-address addr register)
            (case w
              (8  (setf (sys.int::io-port/8 (+ +pci-config-data+ (logand register #b11)))
                        (ldb (byte 8 0) v)))
              (16 (setf (sys.int::io-port/16 (+ +pci-config-data+ (logand register #b10)))
                        (ldb (byte 16 0) v)))
              (32 (setf (sys.int::io-port/32 +pci-config-data+) v)))))))))

(defun pci-device-location (device)
  (let ((address (pci-device-address device)))
    (values (ldb (byte 8 16) address) ; bus
            (ldb (byte 5 11) address) ; device
            (ldb (byte 3 8) address)))) ; function

(defun pci-config/8 (device register)
  (sup:safe-without-interrupts (device register)
    (when (eql (pci-device-boot-id device) (sup:current-boot-id))
      (sup:with-symbol-spinlock (*pci-config-lock*)
        (pci-set-config-address (pci-device-address device) register)
        (sys.int::io-port/8 (+ +pci-config-data+ (logand register #b11)))))))

(defun pci-config/16 (device register)
  (when (logtest register #b01)
    (error "Misaligned PCI register ~S." register))
  (sup:safe-without-interrupts (device register)
    (when (eql (pci-device-boot-id device) (sup:current-boot-id))
      (sup:with-symbol-spinlock (*pci-config-lock*)
        (pci-set-config-address (pci-device-address device) register)
        (sys.int::io-port/16 (+ +pci-config-data+ (logand register #b10)))))))

(defun pci-config/32 (device register)
  (when (logtest register #b11)
    (error "Misaligned PCI register ~S." register))
  (sup:safe-without-interrupts (device register)
    (when (eql (pci-device-boot-id device) (sup:current-boot-id))
      (sup:with-symbol-spinlock (*pci-config-lock*)
        (pci-set-config-address (pci-device-address device) register)
        (sys.int::io-port/32 +pci-config-data+)))))

(defun (setf pci-config/8) (value device register)
  (sup:safe-without-interrupts (value device register)
    (when (eql (pci-device-boot-id device) (sup:current-boot-id))
      (sup:with-symbol-spinlock (*pci-config-lock*)
        (pci-set-config-address (pci-device-address device) register)
        (setf (sys.int::io-port/8 (+ +pci-config-data+ (logand register #b11))) value)))))

(defun (setf pci-config/16) (value device register)
  (when (logtest register #b01)
    (error "Misaligned PCI register ~S." register))
  (sup:safe-without-interrupts (value device register)
    (when (eql (pci-device-boot-id device) (sup:current-boot-id))
      (sup:with-symbol-spinlock (*pci-config-lock*)
        (pci-set-config-address (pci-device-address device) register)
        (setf (sys.int::io-port/16 (+ +pci-config-data+ (logand register #b10))) value)))))

(defun (setf pci-config/32) (value device register)
  (when (logtest register #b11)
    (error "Misaligned PCI register ~S." register))
  (sup:safe-without-interrupts (value device register)
    (when (eql (pci-device-boot-id device) (sup:current-boot-id))
      (sup:with-symbol-spinlock (*pci-config-lock*)
        (pci-set-config-address (pci-device-address device) register)
        (setf (sys.int::io-port/32 +pci-config-data+) value)))))

(defun pci-base-class (device)
  (ldb (byte 8 24) (pci-config/32 device +pci-config-revid+)))

(defun pci-sub-class (device)
  (ldb (byte 8 16) (pci-config/32 device +pci-config-revid+)))

(defun pci-programming-interface (device)
  (ldb (byte 8 8) (pci-config/32 device +pci-config-revid+)))

(defun pci-bar-register (device bar)
  (pci-config/32 device (+ +pci-config-bar-start+ (* bar 4))))

(defun (setf pci-bar-register) (value device bar)
  (setf (pci-config/32 device (+ +pci-config-bar-start+ (* bar 4))) value))

(defun pci-header-n-bars (header-type)
  (case header-type
    (#.+pci-standard-htype+ 6)
    (#.+pci-bridge-htype+ 2)
    (t 0)))

(defun pci-device-header-type (device)
  (ldb (byte 7 0) (pci-config/8 device +pci-config-hdr-type+)))

(defun pci-device-n-bars (device)
  (pci-header-n-bars (pci-device-header-type device)))

(defun pci-bar-slot-valid-p (device bar type)
  "Is BAR index BAR a valid slot for a BAR of decoded TYPE on DEVICE?"
  (let ((n-bars (pci-device-n-bars device)))
    (and (< bar n-bars)
         (not (and (eql type :mmio-64) (>= bar (1- n-bars)))))))

(defun pci-bar (device bar)
  (let ((bar-data (pci-bar-register device bar)))
    (case (decode-pci-bar-type bar-data)
      (:mmio-64
       (when (not (pci-bar-slot-valid-p device bar :mmio-64))
         (return-from pci-bar 0))
       ;; Preserve the low BAR attribute bits so callers can still tell this
       ;; is a 64-bit MMIO BAR and skip probing the upper half as a separate BAR.
       (logior bar-data
               (ash (pci-bar-register device (1+ bar)) 32)))
      (t bar-data))))

(defun (setf pci-bar) (value device bar)
  (setf (pci-bar-register device bar) value))

(defun decode-pci-bar-type (bar-data)
  "Returns the basic type of the BAR (IO/MMIO + address limits) and prefetchablility."
  (cond ((zerop bar-data)
         (values nil nil))
        ((logbitp 0 bar-data)
         (values :io nil))
        (t
         (values (case (ldb (byte 2 1) bar-data)
                   (0 :mmio-32)
                   (2 :mmio-64))
                 (logbitp 3 bar-data)))))

(defun pci-bar-size (device bar)
  "Calculate the size of the specified BAR.
Caution: This disables & reenables address decoding to perform the calcuation.
Returns NIL if the BAR has an unknown type."
  (sup:safe-without-interrupts (device bar)
    (when (eql (pci-device-boot-id device) (sup:current-boot-id))
      (let* ((n-bars (pci-device-n-bars device))
             (old-command (pci-config/16 device +pci-config-command+))
             (bar-data (and (< bar n-bars) (pci-bar-register device bar)))
             (bar-type (and bar-data (decode-pci-bar-type bar-data)))
             (size nil))
        (when (and bar-type (pci-bar-slot-valid-p device bar bar-type))
          ;; Disable only I/O and Memory address decoding while probing the BAR.
          (setf (pci-config/16 device +pci-config-command+)
                (logand old-command (lognot #b11)))
          (case bar-type
            (:io
             ;; IO memory.
              (setf (pci-bar-register device bar) #xFFFFFFFF)
              (let ((lo (logxor (logand (pci-bar-register device bar) #xFFFE) #xFFFF)))
                (unless (eql lo #xFFFF)
                  (setf size (1+ lo)))))
            (:mmio-32
              ;; 32-bit memory.
              (setf (pci-bar-register device bar) #xFFFFFFFF)
              (let ((lo (logxor (logand (pci-bar-register device bar) #xFFFFFFF0) #xFFFFFFFF)))
                (unless (eql lo #xFFFFFFFF)
                  (setf size (1+ lo)))))
            (:mmio-64
              ;; 64-bit memory.
              (let ((bar-data-hi (pci-bar-register device (1+ bar))))
                (setf (pci-bar-register device bar) #xFFFFFFFF)
                (setf (pci-bar-register device (1+ bar)) #xFFFFFFFF)
                ;; Be careful and avoid constructing a bignum here, stick
                ;; with the separate 32-bit halves as long as possible.
                (let ((lo (logxor (logand (pci-bar-register device bar) #xFFFFFFF0) #xFFFFFFFF))
                      (hi (logxor (pci-bar-register device (1+ bar)) #xFFFFFFFF)))
                  (unless (and (eql lo #xFFFFFFFF)
                               (eql hi #xFFFFFFFF))
                    (setf size (1+ (logior lo (ash hi 32))))))
                (setf (pci-bar-register device (1+ bar)) bar-data-hi))))
          ;; Restore old bar value & reenable decoding.
          (setf (pci-bar-register device bar) bar-data
                (pci-config/16 device +pci-config-command+) old-command))
        size))))

(defun pci-update-command (device mask enable)
  ;; Keep the read and write under the same lock. A 16-bit access leaves
  ;; the adjacent write-one-to-clear status register alone.
  (sup:safe-without-interrupts (device mask enable)
    (when (eql (pci-device-boot-id device) (sup:current-boot-id))
      (sup:with-symbol-spinlock (*pci-config-lock*)
        (pci-set-config-address (pci-device-address device) +pci-config-command+)
        (let* ((old (sys.int::io-port/16 +pci-config-data+))
               (new (if enable (logior old mask) (logandc2 old mask))))
          (when (not (eql old new))
            (setf (sys.int::io-port/16 +pci-config-data+) new))))))
  enable)

(defstruct (pci-mmio-region
             (:area :wired)
             (:constructor make-pci-mmio-region))
  device
  bar
  (physical-address 0 :type fixnum)
  (virtual-address 0 :type fixnum)
  (length 0 :type fixnum)
  (cache-mode :uncached))

(defun pci-map-bar-region (device bar offset length &key (cache-mode :uncached) (name "PCI MMIO"))
  "Map [OFFSET, OFFSET + LENGTH) of the MMIO BAR with CACHE-MODE.
Enable memory decoding on DEVICE after mapping succeeds and return a
PCI-MMIO-REGION. The mapping is page-granular and must have a compatible
cache mode with any existing mapping."
  (sup:check-memory-type cache-mode)
  (let* ((bar-lo (pci-bar-register device bar)))
    (multiple-value-bind (type prefetchable-p) (decode-pci-bar-type bar-lo)
      (when (not (member type '(:mmio-32 :mmio-64)))
        (error "PCI device ~S BAR ~D is not an MMIO BAR" device bar))
      (when (not (pci-bar-slot-valid-p device bar type))
        (error "PCI device ~S BAR ~D is not a valid BAR slot" device bar))
      (when (and (eql cache-mode :write-combining) (not prefetchable-p))
        (error "PCI device ~S BAR ~D is not prefetchable and cannot be write-combining"
               device bar))
      (let* ((base (logand (pci-bar device bar) (lognot #xF)))
             (size (pci-bar-size device bar))
             (start (+ base offset))
             (end (+ base offset length)))
        (when (or (zerop base)
                  (not size)
                  (< offset 0)
                  (< length 0)
                  (> (+ offset length) size)
                  (zerop length))
          (error "Invalid region [~X, ~X) for PCI device ~S BAR ~D (base ~X, size ~X)"
                 offset (+ offset length) device bar base size))
        (let* ((aligned-start (logand start (lognot #xFFF)))
               (aligned-end (sup::align-up end #x1000))
               (region (sup:map-physical-region aligned-start
                                                (- aligned-end aligned-start)
                                                name cache-mode)))
          (pci-update-command device (ash 1 +pci-command-memory-space+) t)
          (make-pci-mmio-region :device device
                                :bar bar
                                :physical-address start
                                :virtual-address (+ (sup:physical-region-virtual-address region)
                                                    (- start aligned-start))
                                :length length
                                :cache-mode cache-mode))))))

(defun pci-io-region (device bar)
  "Enable the address space used by BAR and return an I/O location.
Port I/O BARs return a port address, MMIO BARs return a PCI-MMIO-REGION
mapping the whole BAR uncached."
  (let* ((address (pci-bar device bar))
         (type (decode-pci-bar-type address)))
    (when (not type)
      (error "PCI device ~S BAR ~D has unknown type ~8,'0X" device bar address))
    (cond ((eql type :io)
           (when (zerop (logand address (lognot #b11)))
             (error "Unassigned PCI I/O BAR ~D on ~S" bar device))
           (pci-update-command device (ash 1 +pci-command-io-space+) t)
           address)
          (t
           (let ((size (pci-bar-size device bar)))
             (when (not size)
               (error "PCI device ~S BAR ~D has unknown size" device bar))
             (pci-map-bar-region device bar 0 size
                                 :cache-mode :uncached
                                 :name "PCI BAR"))))))

(defun pci-intr-line (device)
  (when (eql (pci-device-boot-id device) (sup:current-boot-id))
    (or (pci-device-irq device)
        (setf (pci-device-irq device)
              (let ((pin (pci-config/8 device +pci-config-intr-pin+)))
                (or (when (and pin (<= 1 pin 4))
                      (let ((cur device)
                            (swizzled (1- pin)))
                        (loop while cur
                              do (multiple-value-bind (bus dev fn)
                                     (pci-device-location cur)
                                   (declare (ignore fn))
                                   (let ((irq (sup::platform-route-pci-irq bus dev swizzled)))
                                     (when irq
                                       (return irq)))
                                   (setf swizzled (logand (+ swizzled dev) 3)
                                         cur (pci-device-parent-bridge cur))))))
                    (pci-config/8 device +pci-config-intr-line+)))))))

(defun pci-bus-master-enabled (device)
  (logbitp +pci-command-bus-master+
           (pci-config/16 device +pci-config-command+)))

(defun (setf pci-bus-master-enabled) (value device)
  (pci-update-command device (ash 1 +pci-command-bus-master+) value))

(defun pci-interrupt-disabled (device)
  (let ((cmd (pci-config/16 device +pci-config-command+)))
    (and cmd (logbitp +pci-command-interrupt-disable+ cmd))))

(defun (setf pci-interrupt-disabled) (value device)
  (pci-update-command device (ash 1 +pci-command-interrupt-disable+) value))

(defun pci-io-region/8 (location offset)
  (cond ((pci-mmio-region-p location)
         (sys.int::memref-unsigned-byte-8
          (+ (pci-mmio-region-virtual-address location) offset) 0))
        ((and (integerp location) (logbitp 0 location))
         (sys.int::io-port/8 (+ (logand location (lognot #b11)) offset)))
        (t (error "Invalid PCI I/O location ~S" location))))

(defun pci-io-region/16 (location offset)
  (cond ((pci-mmio-region-p location)
         (sys.int::memref-unsigned-byte-16
          (+ (pci-mmio-region-virtual-address location) offset) 0))
        ((and (integerp location) (logbitp 0 location))
         (sys.int::io-port/16 (+ (logand location (lognot #b11)) offset)))
        (t (error "Invalid PCI I/O location ~S" location))))

(defun pci-io-region/32 (location offset)
  (cond ((pci-mmio-region-p location)
         (sys.int::memref-unsigned-byte-32
          (+ (pci-mmio-region-virtual-address location) offset) 0))
        ((and (integerp location) (logbitp 0 location))
         (sys.int::io-port/32 (+ (logand location (lognot #b11)) offset)))
        (t (error "Invalid PCI I/O location ~S" location))))

(defun (setf pci-io-region/8) (value location offset)
  (cond ((pci-mmio-region-p location)
         (setf (sys.int::memref-unsigned-byte-8
                (+ (pci-mmio-region-virtual-address location) offset) 0)
               value))
        ((and (integerp location) (logbitp 0 location))
         (setf (sys.int::io-port/8 (+ (logand location (lognot #b11)) offset)) value))
        (t (error "Invalid PCI I/O location ~S" location))))

(defun (setf pci-io-region/16) (value location offset)
  (cond ((pci-mmio-region-p location)
         (setf (sys.int::memref-unsigned-byte-16
                (+ (pci-mmio-region-virtual-address location) offset) 0)
               value))
        ((and (integerp location) (logbitp 0 location))
         (setf (sys.int::io-port/16 (+ (logand location (lognot #b11)) offset)) value))
        (t (error "Invalid PCI I/O location ~S" location))))

(defun (setf pci-io-region/32) (value location offset)
  (cond ((pci-mmio-region-p location)
         (setf (sys.int::memref-unsigned-byte-32
                (+ (pci-mmio-region-virtual-address location) offset) 0)
               value))
        ((and (integerp location) (logbitp 0 location))
         (setf (sys.int::io-port/32 (+ (logand location (lognot #b11)) offset)) value))
        (t (error "Invalid PCI I/O location ~S" location))))

;; Little-endian accessors.
(defun pci-io-region/64 (location offset)
  (logior (pci-io-region/32 location offset)
          (ash (pci-io-region/32 location (+ offset 4)) 32)))

(defun (setf pci-io-region/64) (value location offset)
  (setf (pci-io-region/32 location offset) (ldb (byte 32 0) value)
        (pci-io-region/32 location (+ offset 4)) (ldb (byte 32 32) value))
  value)

(defun pci-io-region/le16 (location offset)
  (pci-io-region/16 location offset))

(defun pci-io-region/le32 (location offset)
  (pci-io-region/32 location offset))

(defun pci-io-region/le64 (location offset)
  (logior (pci-io-region/32 location offset)
          (ash (pci-io-region/32 location (+ offset 4)) 32)))

(defun (setf pci-io-region/le16) (value location offset)
  (setf (pci-io-region/16 location offset) value))

(defun (setf pci-io-region/le32) (value location offset)
  (setf (pci-io-region/32 location offset) value))

(defun (setf pci-io-region/le64) (value location offset)
  (setf (pci-io-region/32 location offset) (ldb (byte 32 0) value))
  (setf (pci-io-region/32 location (+ offset 4)) (ldb (byte 32 32) value))
  value)

(defun map-pci-devices (fn)
  (dolist (device *pci-devices*)
    (funcall fn device)))

(defun sup::initialize-pci ()
  (when (not (boundp '*pci-drivers*))
    (setf *pci-drivers* '()))
  (setf *pci-config-lock* :unlocked)
  (xhci-initialize)
  (setf *pci-devices* '()
        *pci-late-probe-devices* '())
  (nvme-initialize)
  #+x86-64
  (sdhci-initialize)
  (sup:add-deferred-boot-action 'pci-late-probe))

(defun dump-pci-device-config-space (device)
  (let* ((vendor-id (pci-config/16 device +pci-config-vendorid+))
         (device-id (pci-config/16 device +pci-config-deviceid+))
         (base-class-code (pci-base-class device))
         (sub-class-code (pci-sub-class device))
         (programming-interface (pci-programming-interface device))
         (header-type (pci-device-header-type device)))
    (multiple-value-bind (bus device-nr function)
        (pci-device-location device)
      (multiple-value-bind (vendor-name device-name)
          (pci-find-device-name vendor-id device-id)
        (sup:debug-print-line "PCI:" bus ":" device-nr ":" function
                              " " vendor-id ":" device-id
                              " " vendor-name " - " device-name
                              " " base-class-code ":" sub-class-code ":" programming-interface
                              " rid: " (pci-config/8 device +pci-config-revid+)
                              " hdr: " header-type
                              " intr: " (pci-config/8 device +pci-config-intr-line+))))
    (when (logbitp +pci-status-capabilities-list+
                   (pci-config/16 device +pci-config-status+))
      (loop
         with cap = (pci-config/8 device +pci-config-capabilities+)
         do
           (setf cap (logand cap (lognot 3))) ; Bottom 2 bits must be masked off.
           (when (zerop cap)
             (return))
           (let ((id (pci-config/8 device (+ cap +pci-capability-vendor+))))
             (case id
               (#.+pci-capability-id-msi+
                (sup:debug-print-line "    " cap ": MSI " (pci-config/16 device (+ cap +pci-capability-length+))))
               (#.+pci-capability-id-vendor+
                (let ((subid (pci-config/8 device (+ cap +pci-capability-vendor-type+))))
                  (cond ((and (eql vendor-id #x1AF4)
                              (eql subid 1))
                         (sup:debug-print-line "    " cap ": Virtio common config"))
                        ((and (eql vendor-id #x1AF4)
                              (eql subid 2))
                         (sup:debug-print-line "    " cap ": Virtio notify config"))
                        ((and (eql vendor-id #x1AF4)
                              (eql subid 3))
                         (sup:debug-print-line "    " cap ": Virtio ISR config"))
                        ((and (eql vendor-id #x1AF4)
                              (eql subid 4))
                         (sup:debug-print-line "    " cap ": Virtio device config"))
                        ((and (eql vendor-id #x1AF4)
                              (eql subid 5))
                         (sup:debug-print-line "    " cap ": Virtio PCI config"))
                        (t
                         (sup:debug-print-line "    " cap ": Vendor-specific " subid)))))
               (t
                (sup:debug-print-line "    " cap ": Unknown capability " id)))
             (setf cap (pci-config/8 device (+ cap +pci-capability-next+))))))))

(defun pci-probe-function (address parent-bridge)
  (let ((vendor-id (pci-probe-vendor-id address)))
    (when (and (not (eql vendor-id #xFFFF))
               (not (eql vendor-id 0)))
      (make-pci-device :address address
                       :vendor-id vendor-id
                       :boot-id (sup:current-boot-id)
                       :parent-bridge parent-bridge))))

(defun pci-register-scanned-function (device scanned-buses)
  (let ((device-id (pci-config/16 device +pci-config-deviceid+))
        (header-type (pci-device-header-type device)))
    (setf (pci-device-device-id device) device-id)
    (sup::push-wired device *pci-devices*)
    (when (eql header-type +pci-bridge-htype+)
      (let ((secondary (pci-config/8 device +pci-bridge-secondary-bus+)))
        (when (plusp secondary)
          (pci-scan-bus secondary scanned-buses device))))))

(defun pci-scan-bus (bus scanned-buses &optional parent-bridge)
  (when (svref scanned-buses bus)
    (return-from pci-scan-bus))
  (setf (svref scanned-buses bus) t)
  (dotimes (device-nr 32)
    ;; Probe function 0 vendor ID before allocating or reading header-type.
    (let ((fn0 (pci-probe-function (make-pci-address bus device-nr 0) parent-bridge)))
      (when fn0
        (pci-register-scanned-function fn0 scanned-buses)
        (when (logbitp 7 (pci-config/8 fn0 +pci-config-hdr-type+))
          (loop for function from 1 below 8
                for device = (pci-probe-function
                              (make-pci-address bus device-nr function)
                              parent-bridge)
                when device
                  do (pci-register-scanned-function device scanned-buses)))))))

(defun sup::pci-detect ()
  (setf (sys.int::io-port/32 +pci-config-address+) #x80000000)
  (when (eql (sys.int::io-port/32 +pci-config-address+) #x80000000)
    (sup:debug-print-line "Begin PCI scan.")
    (let ((scanned-buses (sys.int::make-simple-vector +pci-max-buses+ :wired)))
      (dotimes (i +pci-max-buses+)
        (setf (svref scanned-buses i) nil))
      ;; Scan all root buses (e.g. multi-socket Xeon root bus 0x80) without revisiting bridged buses.
      (dotimes (bus +pci-max-buses+)
        (unless (svref scanned-buses bus)
          (pci-scan-bus bus scanned-buses))))
    (map-pci-devices
     (sup::dx-lambda (device)
       (let* ((vendor-id (pci-config/16 device +pci-config-vendorid+))
              (device-id (pci-config/16 device +pci-config-deviceid+))
              (base-class-code (pci-base-class device))
              (sub-class-code (pci-sub-class device))
              (programming-interface (pci-programming-interface device)))
         (dump-pci-device-config-space device)
         (cond ((and (eql vendor-id #x1AF4)
                     (<= #x1000 device-id #x107F))
                ;; Some kind of virtio-device.
                (virtio-pci-register device)
                (setf (pci-device-claimed device) :virtio-pci))
               ((and (eql base-class-code #x0C)
                     (eql sub-class-code #x03)
                     (eql programming-interface #x30))
                (when (xhci-pci-register device)
                  (setf (pci-device-claimed device) :xhci)))
               ((and (eql base-class-code #x01)
                     (eql sub-class-code #x01))
                ;; A PATA controller.
                (ata-pci-register device)
                (setf (pci-device-claimed device) :ata))
               ((and (eql base-class-code #x01)
                     (eql sub-class-code #x08)
                     (eql programming-interface #x02))
                ;; An NVMe controller.
                (when (nvme-pci-register device)
                  (setf (pci-device-claimed device) :nvme)))
               #+x86-64
               ((and (eql base-class-code #x08)
                     (eql sub-class-code #x05))
                ;; PCI SDHCI 3.0 controller (eMMC / SD).
                (when (sdhci-pci-register device)
                  (setf (pci-device-claimed device) :sdhci)))
               ((or
                 ;; SATA controller implementing AHCI 1.0.
                 (and (eql base-class-code #x01)
                      (eql sub-class-code #x06)
                      (eql programming-interface #x01))
                 ;; The RAID controller in my test machine.
                 (and (eql vendor-id #x8086)
                      (eql device-id #x2822)))
                ;; An AHCI controller.
                (ahci-pci-register device)
                (setf (pci-device-claimed device) :ahci))
               ((and (eql vendor-id #x80EE)
                     (eql device-id #xCAFE))
                ;; VirtualBox Guest Service.
                (setf (pci-device-claimed device)
                      (virtualbox-guest-register device)))
               ((and (eql vendor-id #x80EE)
                     (eql device-id #xBEEF))
                ;; VirtualBox Graphics Adapter.
                (setf (pci-device-claimed device)
                      (virtualbox-graphics-register device)))
               (t
                (sup::push-wired device *pci-late-probe-devices*))))))))

;; These devices must be probed late because their drivers may not be in wired memory.
(defun pci-late-probe ()
  (dolist (dev *pci-late-probe-devices*)
    (dolist (drv *pci-drivers*
             (sup::debug-print-line "PCI device " (pci-config/16 dev +pci-config-vendorid+) ":" (pci-config/16 dev +pci-config-deviceid+) " not supported."))
      (when (and (not (pci-device-claimed dev))
                 (pci-driver-compatible-p drv dev)
                 (sys.int::log-and-ignore-errors
                  (funcall (pci-driver-probe drv) dev)))
        (setf (pci-device-claimed dev) drv)
        (return)))))

;; FIXME: Access to this needs to be protected.
;; I'm not sure a mutex will cut it, it needs to be accessible
;; during boot-time device probing.
(sys.int::defglobal *pci-drivers* '())

(defstruct (pci-driver
             (:area :wired))
  name
  probe
  pci-ids
  classes)

(defun pci-driver-compatible-p (driver device)
  (or
   (loop
      for (base-class sub-class prog-interface) in (pci-driver-classes driver)
      do
        (when (and (or (not base-class)
                       (eql (pci-base-class device) base-class))
                   (or (not sub-class)
                       (eql (pci-sub-class device) sub-class))
                   (or (not prog-interface)
                       (eql (pci-programming-interface device) prog-interface)))
          (return t)))
   (loop
      for (vid did) in (pci-driver-pci-ids driver)
      do
        (when (and (eql (pci-config/16 device +pci-config-vendorid+) vid)
                   (eql (pci-config/16 device +pci-config-deviceid+) did))
          (return t)))))

(defun probe-pci-driver (driver)
  (dolist (dev *pci-devices*)
    (when (and (not (pci-device-claimed dev))
               (pci-driver-compatible-p driver dev)
               (sys.int::log-and-ignore-errors
                (funcall (pci-driver-probe driver) dev)))
      (setf (pci-device-claimed dev) driver))))

(defmacro define-pci-driver (name probe-function pci-ids classes)
  `(register-pci-driver ',name ',probe-function ',pci-ids ',classes))

(defun register-pci-driver (name probe-function pci-ids classes)
  (dolist (drv *pci-drivers*)
    (when (eql (pci-driver-name drv) name)
      (when (not (eql (pci-driver-probe drv) probe-function))
        ;; TODO: Detach current driver and reprobe?
        (error "Incompatible redefinition of virtio driver ~S." name))
      (probe-pci-driver drv)
      (return-from register-pci-driver name)))
  (let ((driver (make-pci-driver
                 :name name
                 :probe probe-function
                 :pci-ids pci-ids
                 :classes classes)))
    (sup:debug-print-line "Registered new pci driver " name)
    (sup::push-wired driver *pci-drivers*)
    (probe-pci-driver driver)
    name))

(declaim (special sys.int::*pci-ids*))

(defun pci-find-vendor-name (id &optional (ids sys.int::*pci-ids*))
  (let ((position (sup::bsearch id ids :stride 3)))
    (when position
      (values (svref ids (+ position 1))
              (svref ids (+ position 2))))))

(defun pci-find-device-name (vid did &optional (ids sys.int::*pci-ids*))
  (multiple-value-bind (vname devices)
      (pci-find-vendor-name vid ids)
    (when (and vname devices)
      (let ((position (sup::bsearch did devices :stride 3)))
        (when position
          (values vname
                  (svref devices (+ position 1))
                  (svref devices (+ position 2))))))))

(defun pci-find-subsystem-name (vid did svid sdid &optional (ids sys.int::*pci-ids*))
  (multiple-value-bind (vname dname subsystems)
      (pci-find-device-name vid did ids)
    (when (and vname subsystems)
      (let ((position (sup::bsearch (logior (ash svid 16) sdid) subsystems
                                    :stride 2)))
        (if position
            (values vname dname (svref subsystems (1+ position)))
            (values vname dname nil))))))

(defun pci-device-vendor-name (device)
  (pci-find-vendor-name (pci-device-vendor-id device)))

(defun pci-device-device-name (device)
  (nth-value 1 (pci-find-device-name (pci-device-vendor-id device)
                                     (pci-device-device-id device))))

(defun pci-find-capability (device cap-id &optional predicate)
  (sup:with-device-access ((pci-device-boot-id device) nil)
    (let ((status (pci-config/16 device +pci-config-status+)))
      (when (and status (logbitp +pci-status-capabilities-list+ status))
        (loop
           with cap = (logand (pci-config/8 device +pci-config-capabilities+) (lognot 3))
           for steps below 48
           while (<= #x40 cap #xFC)
           do (when (and (eql (pci-config/8 device (+ cap +pci-capability-id+)) cap-id)
                         (or (null predicate)
                             (funcall predicate cap)))
                (return cap))
              (setf cap (logand (pci-config/8 device (+ cap +pci-capability-next+)) (lognot 3))))))))

(defun pci-get-vendor-capability (device subid)
  (pci-find-capability
   device
   +pci-capability-id-vendor+
   (sup::dx-lambda (cap)
     (eql (pci-config/8 device (+ cap +pci-capability-vendor-type+))
          subid))))

(defun pci-disable-msi-cap (device)
  (sup:with-device-access ((pci-device-boot-id device) nil)
    (let ((cap (pci-find-capability device +pci-capability-id-msi+)))
      (when cap
        (let ((ctrl (pci-config/16 device (+ cap +pci-msi-control+))))
          (when (logbitp +pci-msi-control-enable+ ctrl)
            (setf (pci-config/16 device (+ cap +pci-msi-control+))
                  (logand ctrl (lognot (ash 1 +pci-msi-control-enable+))))))))))

(defun pci-disable-msix-cap (device)
  (sup:with-device-access ((pci-device-boot-id device) nil)
    (let ((cap (pci-find-capability device +pci-capability-id-msix+)))
      (when cap
        (let ((ctrl (pci-config/16 device (+ cap +pci-msix-control+))))
          (when (logbitp +pci-msix-control-enable+ ctrl)
            (setf (pci-config/16 device (+ cap +pci-msix-control+))
                  (logand ctrl (lognot (ash 1 +pci-msix-control-enable+))))))))))

(defun pci-enable-msi (device handler irq-device &key cpu)
  (sup:with-device-access ((pci-device-boot-id device) nil)
    (let ((cap (pci-find-capability device +pci-capability-id-msi+)))
      (when (not cap)
        (return-from pci-enable-msi nil))
      (let* ((ctrl (pci-config/16 device (+ cap +pci-msi-control+)))
             (64-bit-p (logbitp +pci-msi-control-64-bit+ ctrl))
             (pvm-p (logbitp +pci-msi-control-per-vector-mask+ ctrl))
             (cap-size (cond ((and 64-bit-p pvm-p) 20)
                             ((or 64-bit-p pvm-p) 16)
                             (t 12))))
        (when (> (+ cap cap-size) #x100)
          (return-from pci-enable-msi nil))
        (multiple-value-bind (irq vector msg-addr msg-data)
            (sup::allocate-msi-vector :cpu cpu)
          (when (not irq)
            (return-from pci-enable-msi nil))
          (when (and (not 64-bit-p)
                     (not (zerop (ldb (byte 32 32) msg-addr))))
            (sup::free-msi-vector vector)
            (return-from pci-enable-msi nil))
          (let ((attachment (sup:irq-attach irq handler irq-device :exclusive t)))
            (when (not attachment)
              (sup::free-msi-vector vector)
              (return-from pci-enable-msi nil))
            (pci-disable-msix-cap device)
            ;; Clear Enable and Multiple Message Enable (1 vector) while programming.
            (let ((base-ctrl (logand ctrl (lognot (logior (ash 1 +pci-msi-control-enable+)
                                                          +pci-msi-control-mme-mask+)))))
              (setf (pci-config/16 device (+ cap +pci-msi-control+)) base-ctrl
                    (pci-config/32 device (+ cap +pci-msi-address-low+)) (ldb (byte 32 0) msg-addr))
              (cond (64-bit-p
                     (setf (pci-config/32 device (+ cap +pci-msi-address-high+)) (ldb (byte 32 32) msg-addr)
                           (pci-config/16 device (+ cap +pci-msi-data-64+)) msg-data)
                     (when pvm-p
                       (setf (pci-config/32 device (+ cap +pci-msi-mask-64+)) 0)))
                    (t
                     (setf (pci-config/16 device (+ cap +pci-msi-data-32+)) msg-data)
                     (when pvm-p
                       (setf (pci-config/32 device (+ cap +pci-msi-mask-32+)) 0))))
              (setf (pci-interrupt-disabled device) t
                    (pci-config/16 device (+ cap +pci-msi-control+))
                    (logior base-ctrl (ash 1 +pci-msi-control-enable+))))
            (values attachment irq vector)))))))

(defun pci-enable-msi-event (device event irq-device &key cpu)
  "Enable single-vector PCI MSI on DEVICE that triggers wired EVENT when fired.
Safe to call from non-wired drivers because the IRQ handler closure is wired."
  (declare (mezzano.compiler::closure-allocation :wired))
  (check-type event sup:event)
  (pci-enable-msi device
                  (lambda (interrupt-frame irq)
                    (declare (ignore interrupt-frame irq))
                    (setf (sup:event-state event) t)
                    :completed)
                  irq-device
                  :cpu cpu))

(defun pci-disable-msi (device vector &key enable-legacy-interrupt)
  (sup:with-device-access ((pci-device-boot-id device) nil)
    (pci-disable-msi-cap device)
    (when enable-legacy-interrupt
      (setf (pci-interrupt-disabled device) nil))
    (when vector
      (sup::free-msi-vector vector)))
  (values))

(defstruct (pci-msix
             (:area :wired))
  device
  cap
  table-virtual
  size
  vectors
  (enabled-p t)
  (lock (sup:make-mutex "PCI MSI-X")))

(defun pci-msix-entry-address (msix index)
  (+ (pci-msix-table-virtual msix) (* index +pci-msix-entry-size+)))

(defun pci-msix-mask-entry (entry-addr)
  (let ((ctrl (sys.int::memref-unsigned-byte-32 (+ entry-addr +pci-msix-entry-control+) 0)))
    (setf (sys.int::memref-unsigned-byte-32 (+ entry-addr +pci-msix-entry-control+) 0)
          (logior ctrl +pci-msix-entry-control-mask+))))

(defun pci-msix-unmask-entry (entry-addr)
  (let ((ctrl (sys.int::memref-unsigned-byte-32 (+ entry-addr +pci-msix-entry-control+) 0)))
    (setf (sys.int::memref-unsigned-byte-32 (+ entry-addr +pci-msix-entry-control+) 0)
          (logand ctrl (lognot +pci-msix-entry-control-mask+)))))

(defun pci-msix-bar-valid-p (device bir)
  (when (>= bir (pci-device-n-bars device))
    (return-from pci-msix-bar-valid-p nil))
  ;; Reject a BIR pointing at the upper 32-bit half of a preceding 64-bit BAR.
  (let ((b 0))
    (loop while (< b bir)
          do (let ((type (decode-pci-bar-type (pci-bar-register device b))))
               (incf b (if (eql type :mmio-64) 2 1))))
    (eql b bir)))

(defun pci-msix-table-size (device-or-msix)
  (cond ((pci-msix-p device-or-msix)
         (pci-msix-size device-or-msix))
        (t
         (sup:with-device-access ((pci-device-boot-id device-or-msix) nil)
           (let ((cap (pci-find-capability device-or-msix +pci-capability-id-msix+)))
             (when (and cap (<= (+ cap 12) #x100))
               (1+ (ldb (byte 11 0)
                        (pci-config/16 device-or-msix (+ cap +pci-msix-control+))))))))))

(defun pci-enable-msix (device)
  (when (not (sup::msi-supported-p))
    (return-from pci-enable-msix nil))
  (sup:with-device-access ((pci-device-boot-id device) nil)
    (let ((cap (pci-find-capability device +pci-capability-id-msix+)))
      (when (or (not cap) (> (+ cap 12) #x100))
        (return-from pci-enable-msix nil))
      (let* ((ctrl (pci-config/16 device (+ cap +pci-msix-control+)))
             (table-size (1+ (ldb (byte 11 0) ctrl)))
             (table-reg (pci-config/32 device (+ cap +pci-msix-table+)))
             (bir (ldb (byte 3 0) table-reg))
             (table-offset (logand table-reg (lognot #b111))))
        (when (not (pci-msix-bar-valid-p device bir))
          (return-from pci-enable-msix nil))
        (let* ((bar-lo (pci-bar-register device bir))
               (bar-type (decode-pci-bar-type bar-lo)))
          (when (or (not (member bar-type '(:mmio-32 :mmio-64)))
                    (not (pci-bar-slot-valid-p device bir bar-type)))
            (return-from pci-enable-msix nil))
          (let* ((bar (if (eql bar-type :mmio-64)
                          (logior bar-lo (ash (pci-bar-register device (1+ bir)) 32))
                          bar-lo))
                 (bar-base (logand bar (lognot #b1111)))
                 (bar-size (pci-bar-size device bir))
                 (table-bytes (* table-size +pci-msix-entry-size+)))
            (when (or (zerop bar-base)
                      (not bar-size)
                      (> (+ table-offset table-bytes) bar-size))
              (return-from pci-enable-msix nil))
            (let* ((aligned-offset (logand table-offset (lognot #xFFF)))
                   (aligned-end (sup::align-up (+ table-offset table-bytes) #x1000))
                   (region (pci-map-bar-region device bir
                                               aligned-offset (- aligned-end aligned-offset)
                                               :cache-mode :uncached
                                               :name "PCI MSI-X table"))
                   (table-virtual (+ (pci-mmio-region-virtual-address region)
                                     (- table-offset aligned-offset))))
            (let ((msix (make-pci-msix :device device
                                       :cap cap
                                       :table-virtual table-virtual
                                       :size table-size
                                       :vectors (sys.int::make-simple-vector table-size :wired))))
              (setf (pci-interrupt-disabled device) t)
              (pci-disable-msi-cap device)
              ;; Enable MSI-X with Function Mask set, mask every entry, flush posted MMIO
              ;; writes via readback (PCIe Base Spec 7.7.2.2), then clear Function Mask.
              (setf (pci-config/16 device (+ cap +pci-msix-control+))
                    (logior ctrl
                            (ash 1 +pci-msix-control-enable+)
                            (ash 1 +pci-msix-control-function-mask+)))
              (dotimes (i table-size)
                (pci-msix-mask-entry (pci-msix-entry-address msix i)))
              (sys.int::memref-unsigned-byte-32
               (+ (pci-msix-entry-address msix (1- table-size)) +pci-msix-entry-control+) 0)
              (setf (pci-config/16 device (+ cap +pci-msix-control+))
                    (logand (logior ctrl (ash 1 +pci-msix-control-enable+))
                            (lognot (ash 1 +pci-msix-control-function-mask+))))
              msix))))))))

(defun pci-configure-msix-vector (msix index handler irq-device &key cpu)
  (when (not (and (integerp index)
                  (<= 0 index (1- (pci-msix-size msix)))))
    (return-from pci-configure-msix-vector nil))
  (sup:with-mutex ((pci-msix-lock msix))
    (when (not (pci-msix-enabled-p msix))
      (return-from pci-configure-msix-vector nil))
    (sup:with-device-access ((pci-device-boot-id (pci-msix-device msix)) nil)
      (multiple-value-bind (irq vector msg-addr msg-data)
          (sup::allocate-msi-vector :cpu cpu)
        (when (not irq)
          (return-from pci-configure-msix-vector nil))
        (let ((attachment (sup:irq-attach irq handler irq-device :exclusive t)))
          (when (not attachment)
            (sup::free-msi-vector vector)
            (return-from pci-configure-msix-vector nil))
          (let* ((entry (pci-msix-entry-address msix index))
                 (old-vector (svref (pci-msix-vectors msix) index)))
            ;; Mask entry and flush posted MMIO write before releasing old vector or reprogramming.
            (pci-msix-mask-entry entry)
            (sys.int::memref-unsigned-byte-32 (+ entry +pci-msix-entry-control+) 0)
            (when old-vector
              (sup::free-msi-vector old-vector))
            (setf (svref (pci-msix-vectors msix) index) vector
                  (sys.int::memref-unsigned-byte-32 (+ entry +pci-msix-entry-address-low+) 0)
                  (ldb (byte 32 0) msg-addr)
                  (sys.int::memref-unsigned-byte-32 (+ entry +pci-msix-entry-address-high+) 0)
                  (ldb (byte 32 32) msg-addr)
                  (sys.int::memref-unsigned-byte-32 (+ entry +pci-msix-entry-data+) 0)
                  msg-data)
            ;; Unmask entry now that the handler and target vector are installed.
            (pci-msix-unmask-entry entry)
            (sys.int::memref-unsigned-byte-32 (+ entry +pci-msix-entry-control+) 0)
            (values attachment irq vector)))))))

(defun pci-configure-msix-event (msix index event irq-device &key cpu)
  "Configure MSI-X entry INDEX on MSIX to trigger wired EVENT when fired.
Safe to call from non-wired drivers because the IRQ handler closure is wired."
  (declare (mezzano.compiler::closure-allocation :wired))
  (check-type event sup:event)
  (pci-configure-msix-vector msix index
                             (lambda (interrupt-frame irq)
                               (declare (ignore interrupt-frame irq))
                               (setf (sup:event-state event) t)
                               :completed)
                             irq-device
                             :cpu cpu))

(defun pci-disable-msix (msix &key enable-legacy-interrupt)
  (sup:with-mutex ((pci-msix-lock msix))
    (when (pci-msix-enabled-p msix)
      (setf (pci-msix-enabled-p msix) nil)
      (let ((device (pci-msix-device msix)))
        (sup:with-device-access ((pci-device-boot-id device) nil)
          (let ((cap (pci-msix-cap msix))
                (table-size (pci-msix-size msix))
                (vectors (pci-msix-vectors msix)))
            (dotimes (i table-size)
              (pci-msix-mask-entry (pci-msix-entry-address msix i)))
            (sys.int::memref-unsigned-byte-32
             (+ (pci-msix-entry-address msix (1- table-size)) +pci-msix-entry-control+) 0)
            (let ((ctrl (pci-config/16 device (+ cap +pci-msix-control+))))
              (setf (pci-config/16 device (+ cap +pci-msix-control+))
                    (logand ctrl (lognot (logior (ash 1 +pci-msix-control-enable+)
                                                 (ash 1 +pci-msix-control-function-mask+))))))
            (when enable-legacy-interrupt
              (setf (pci-interrupt-disabled device) nil))
            (dotimes (i table-size)
              (let ((vec (svref vectors i)))
                (when vec
                  (sup::free-msi-vector vec)
                  (setf (svref vectors i) nil)))))))))
  (values))

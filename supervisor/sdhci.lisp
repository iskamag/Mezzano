;;;; PCI SDHCI 3.0 Supervisor Block Driver (eMMC + SD)
;;;;
;;;; Target hardware on GOOGLE Reks Chromebook (Intel Braswell / Cherryview):
;;;;   - 00:10.0 Intel eMMC (8086:2294 rev 21): BAR0 0x9131C000 (4K), IRQ 19, 14.7 GiB MMC DB4016
;;;;   - 00:12.0 Intel SD   (8086:2296 rev 21): BAR0 0x9131D000 (4K), IRQ 18
;;;; Also supports standard PCI SDHCI 3.0 controllers (PCI class 08:05:xx, e.g. QEMU sdhci-pci).
;;;;
;;;; Design highlights:
;;;;   - Zero allocation on the read/write I/O path (wired structs + pre-allocated
;;;;     64 KiB contiguous 32-bit physical bounce DMA buffer per controller).
;;;;   - Full SDHCI 3.0 init: PCI D0 wake, SW_RESET_ALL, capabilities decode,
;;;;     power rail selection, 10-bit divided clock (400 kHz -> 25 MHz), timeout max.
;;;;   - Complete MMC & SD identification:
;;;;       * eMMC: CMD0 -> CMD1 OCR dual-voltage/sector-mode polling (up to 1.5 s) ->
;;;;               CMD2 -> CMD3 (SET_RELATIVE_ADDR) -> CMD9 (CSD) -> CMD7 ->
;;;;               CMD8 (512-byte EXT_CSD read for exact SEC_COUNT > 2 GiB!) ->
;;;;               CMD6 (4-bit bus width with safe 1-bit fallback).
;;;;       * SD:   CMD0 -> CMD8 (0x1AA) -> CMD55+ACMD41 (HCS=1) -> CMD2 ->
;;;;               CMD3 (SEND_RELATIVE_ADDR) -> CMD9 (CSD v1/v2) -> CMD7 ->
;;;;               CMD16 (for SDSC).
;;;;   - Dual transfer engine: SDMA (with 512 KiB boundary reload) + rock-solid
;;;;     32-bit PIO fallback (BUFFER_DATA_PORT 0x20), plus raw PIO sector write
;;;;     path usable during panic telemetry dumps.
;;;;   - Native integration with MEZZANO.SUPERVISOR:REGISTER-DISK so Mezzano's
;;;;     GPT partition scanner (partition.lisp) and pager (pager.lisp/store.lisp)
;;;;     natively mount mmcblk0p1..p4.

(defpackage :mezzano.supervisor.sdhci
  (:use :cl)
  (:local-nicknames (:sup :mezzano.supervisor)
                    (:pci :mezzano.supervisor.pci)
                    (:sys.int :mezzano.internals))
  (:export #:*sdhci-controllers*
           #:sdhci-controller
           #:sdhci-controller-p
           #:sdhci-controller-pci-device
           #:sdhci-controller-emmc-p
           #:sdhci-controller-card-present-p
           #:sdhci-controller-card-type
           #:sdhci-controller-high-capacity-p
           #:sdhci-controller-n-sectors
           #:sdhci-controller-sector-size
           #:sdhci-controller-bus-width
           #:sdhci-controller-clock-hz
           #:sdhci-controller-high-speed-p
           #:sdhci-controller-transfer-mode
           #:sdhci-controller-disk
           #:sdhci-controller-cid
           #:sdhci-find-emmc
           #:sdhci-poll-sd-hotplug
           #:sdhci-read-sectors-pio
           #:sdhci-write-sectors-pio))

(in-package :mezzano.supervisor.sdhci)

;;; PCI IDs for Intel Braswell/Cherryview SDHCI controllers.
(defconstant +pci-vendor-intel+ #x8086)
(defconstant +pci-device-bsw-emmc+ #x2294)
(defconstant +pci-device-bsw-sdio+ #x2295)
(defconstant +pci-device-bsw-sd+   #x2296)
(defconstant +pci-cap-id-pm+       #x01)

;;; Standard SDHCI 3.0 register offsets (BAR0).
(defconstant +sdhci-reg-sdma-addr+       #x00) ; 32-bit
(defconstant +sdhci-reg-block-size+      #x04) ; 16-bit
(defconstant +sdhci-reg-block-count+     #x06) ; 16-bit
(defconstant +sdhci-reg-argument+        #x08) ; 32-bit
(defconstant +sdhci-reg-transfer-mode+   #x0C) ; 16-bit
(defconstant +sdhci-reg-command+         #x0E) ; 16-bit
(defconstant +sdhci-reg-response-0+      #x10) ; 32-bit
(defconstant +sdhci-reg-response-1+      #x14) ; 32-bit
(defconstant +sdhci-reg-response-2+      #x18) ; 32-bit
(defconstant +sdhci-reg-response-3+      #x1C) ; 32-bit
(defconstant +sdhci-reg-buffer-data+     #x20) ; 32-bit PIO FIFO
(defconstant +sdhci-reg-present-state+   #x24) ; 32-bit
(defconstant +sdhci-reg-host-ctrl1+      #x28) ; 8-bit
(defconstant +sdhci-reg-power-ctrl+      #x29) ; 8-bit
(defconstant +sdhci-reg-block-gap+       #x2A) ; 8-bit
(defconstant +sdhci-reg-wakeup-ctrl+     #x2B) ; 8-bit
(defconstant +sdhci-reg-clock-ctrl+      #x2C) ; 16-bit
(defconstant +sdhci-reg-timeout-ctrl+    #x2E) ; 8-bit
(defconstant +sdhci-reg-sw-reset+        #x2F) ; 8-bit
(defconstant +sdhci-reg-int-status+      #x30) ; 16-bit Normal Interrupt Status
(defconstant +sdhci-reg-err-status+      #x32) ; 16-bit Error Interrupt Status
(defconstant +sdhci-reg-int-en+          #x34) ; 16-bit Normal Interrupt Status Enable
(defconstant +sdhci-reg-err-en+          #x36) ; 16-bit Error Interrupt Status Enable
(defconstant +sdhci-reg-int-sig-en+      #x38) ; 16-bit Normal Interrupt Signal Enable
(defconstant +sdhci-reg-err-sig-en+      #x3A) ; 16-bit Error Interrupt Signal Enable
(defconstant +sdhci-reg-acmd-err+        #x3C) ; 16-bit
(defconstant +sdhci-reg-host-ctrl2+      #x3E) ; 16-bit
(defconstant +sdhci-reg-cap0+            #x40) ; 32-bit Capabilities Lo
(defconstant +sdhci-reg-cap1+            #x44) ; 32-bit Capabilities Hi
(defconstant +sdhci-reg-adma-err+        #x54) ; 8-bit
(defconstant +sdhci-reg-adma-addr-lo+    #x58) ; 32-bit
(defconstant +sdhci-reg-adma-addr-hi+    #x5C) ; 32-bit
(defconstant +sdhci-reg-host-version+    #xFE) ; 16-bit

;;; Present State bits (0x24).
(defconstant +sdhci-state-cmd-inhibit+   (ash 1 0))
(defconstant +sdhci-state-dat-inhibit+   (ash 1 1))
(defconstant +sdhci-state-dat-active+    (ash 1 2))
(defconstant +sdhci-state-buf-wr-en+     (ash 1 10))
(defconstant +sdhci-state-buf-rd-en+     (ash 1 11))
(defconstant +sdhci-state-card-inserted+ (ash 1 16))
(defconstant +sdhci-state-card-stable+   (ash 1 17))

;;; Host Control 1 bits (0x28).
(defconstant +sdhci-ctrl1-4bit+          (ash 1 1))
(defconstant +sdhci-ctrl1-hispd+         (ash 1 2))
(defconstant +sdhci-ctrl1-dma-sdma+      #x00)
(defconstant +sdhci-ctrl1-dma-adma2-32+  #x10)
(defconstant +sdhci-ctrl1-dma-mask+      #x18)
(defconstant +sdhci-ctrl1-8bit+          (ash 1 5))

;;; Power Control bits (0x29).
(defconstant +sdhci-power-on+            #x01)
(defconstant +sdhci-power-180+           #x0A)
(defconstant +sdhci-power-300+           #x0C)
(defconstant +sdhci-power-330+           #x0E)

;;; Clock Control bits (0x2C).
(defconstant +sdhci-clk-int-en+          (ash 1 0))
(defconstant +sdhci-clk-int-stable+      (ash 1 1))
(defconstant +sdhci-clk-card-en+         (ash 1 2))

;;; Software Reset bits (0x2F).
(defconstant +sdhci-reset-all+           #x01)
(defconstant +sdhci-reset-cmd+           #x02)
(defconstant +sdhci-reset-dat+           #x04)

;;; Normal Interrupt Status bits (0x30).
(defconstant +sdhci-int-cmd-complete+    (ash 1 0))
(defconstant +sdhci-int-xfer-complete+   (ash 1 1))
(defconstant +sdhci-int-dma-int+         (ash 1 3))
(defconstant +sdhci-int-buf-wr-ready+    (ash 1 4))
(defconstant +sdhci-int-buf-rd-ready+    (ash 1 5))
(defconstant +sdhci-int-error+           (ash 1 15))

;;; Transfer Mode bits (0x0C).
(defconstant +sdhci-tmode-dma-en+        (ash 1 0))
(defconstant +sdhci-tmode-blk-cnt-en+    (ash 1 1))
(defconstant +sdhci-tmode-acmd12-en+     (ash 1 2))
(defconstant +sdhci-tmode-read+          (ash 1 4))
(defconstant +sdhci-tmode-multi-blk+     (ash 1 5))

;;; Command register response flags (0x0E).
(defconstant +sdhci-cmd-resp-none+       #x00)
(defconstant +sdhci-cmd-resp-136+        #x01)
(defconstant +sdhci-cmd-resp-48+         #x02)
(defconstant +sdhci-cmd-resp-48-busy+    #x03)
(defconstant +sdhci-cmd-crc-check+       (ash 1 3))
(defconstant +sdhci-cmd-index-check+     (ash 1 4))
(defconstant +sdhci-cmd-data-present+    (ash 1 5))

;;; Combined SD/MMC response types.
(defconstant +resp-none+ +sdhci-cmd-resp-none+)
(defconstant +resp-r1+   (logior +sdhci-cmd-resp-48+ +sdhci-cmd-crc-check+ +sdhci-cmd-index-check+))
(defconstant +resp-r1b+  (logior +sdhci-cmd-resp-48-busy+ +sdhci-cmd-crc-check+ +sdhci-cmd-index-check+))
(defconstant +resp-r2+   (logior +sdhci-cmd-resp-136+ +sdhci-cmd-crc-check+))
(defconstant +resp-r3+   +sdhci-cmd-resp-48+)
(defconstant +resp-r6+   (logior +sdhci-cmd-resp-48+ +sdhci-cmd-crc-check+ +sdhci-cmd-index-check+))
(defconstant +resp-r7+   (logior +sdhci-cmd-resp-48+ +sdhci-cmd-crc-check+ +sdhci-cmd-index-check+))

;;; SD / MMC Command Indices.
(defconstant +cmd-go-idle-state+         0)
(defconstant +cmd-mmc-send-op-cond+      1)
(defconstant +cmd-all-send-cid+          2)
(defconstant +cmd-send-relative-addr+    3)
(defconstant +cmd-switch+                6)
(defconstant +cmd-select-card+           7)
(defconstant +cmd-send-if-cond+          8)  ; SD CMD8 / MMC SEND_EXT_CSD
(defconstant +cmd-send-csd+              9)
(defconstant +cmd-stop-transmission+     12)
(defconstant +cmd-send-status+           13)
(defconstant +cmd-set-blocklen+          16)
(defconstant +cmd-read-single-block+     17)
(defconstant +cmd-read-multiple-block+   18)
(defconstant +cmd-write-single-block+    24)
(defconstant +cmd-write-multiple-block+  25)
(defconstant +cmd-app-cmd+               55)
(defconstant +acmd-sd-send-op-cond+      41)

;;; Capabilities bits (CAP0 at 0x40).
(defconstant +sdhci-cap0-8bit+           (ash 1 18))
(defconstant +sdhci-cap0-adma2+          (ash 1 19))
(defconstant +sdhci-cap0-hispd+          (ash 1 21))
(defconstant +sdhci-cap0-sdma+           (ash 1 22))
(defconstant +sdhci-cap0-v33+            (ash 1 24))
(defconstant +sdhci-cap0-v30+            (ash 1 25))
(defconstant +sdhci-cap0-v18+            (ash 1 26))

;;; Transfer constants.
(defconstant +sdhci-sector-size+         512)
(defconstant +sdhci-bounce-bytes+        (* 256 1024)) ; 256 KiB = 512 sectors
(defconstant +sdhci-max-chunk-sectors+   512)
(defconstant +sdhci-sdma-boundary-512k+  (ash 7 12))  ; Block Size bits [14:12] = 7 (512 KiB)
(defconstant +sdhci-poll-limit+          20000000)

(sys.int::defglobal *sdhci-controllers* '())

(defstruct (sdhci-controller
             (:area :wired))
  pci-device
  regs
  (spec-version 0 :type fixnum)
  (cap0 0 :type fixnum)
  (cap1 0 :type fixnum)
  (base-clock-hz 200000000 :type fixnum)
  (clock-hz 0 :type fixnum)
  (emmc-p nil)
  (card-present-p nil)
  (card-type nil) ; :mmc or :sd
  (high-capacity-p nil)
  (high-speed-p nil)
  (rca 0 :type fixnum)
  (n-sectors 0 :type fixnum)
  (sector-size +sdhci-sector-size+ :type fixnum)
  (bus-width 1 :type fixnum)
  (transfer-mode :sdma) ; :sdma or :pio
  (bounce-dma nil)
  (bounce-virt 0 :type fixnum)
  (bounce-phys 0 :type fixnum)
  (cid nil)
  (disk nil)
  (lock (sup:make-mutex "SDHCI controller")))

(defun pci::sdhci-initialize ()
  "Called each boot from INITIALIZE-PCI."
  (setf *sdhci-controllers* '()))

;;; MMIO accessors.

(declaim (inline sdhci-reg/8 (setf sdhci-reg/8)
                 sdhci-reg/16 (setf sdhci-reg/16)
                 sdhci-reg/32 (setf sdhci-reg/32)))

(defun sdhci-reg/8 (ctrl offset)
  (pci:pci-io-region/8 (sdhci-controller-regs ctrl) offset))

(defun (setf sdhci-reg/8) (value ctrl offset)
  (setf (pci:pci-io-region/8 (sdhci-controller-regs ctrl) offset)
        (logand value #xFF)))

(defun sdhci-reg/16 (ctrl offset)
  (pci:pci-io-region/16 (sdhci-controller-regs ctrl) offset))

(defun (setf sdhci-reg/16) (value ctrl offset)
  (setf (pci:pci-io-region/16 (sdhci-controller-regs ctrl) offset)
        (logand value #xFFFF)))

(defun sdhci-reg/32 (ctrl offset)
  (pci:pci-io-region/32 (sdhci-controller-regs ctrl) offset))

(defun (setf sdhci-reg/32) (value ctrl offset)
  (setf (pci:pci-io-region/32 (sdhci-controller-regs ctrl) offset)
        (logand value #xFFFFFFFF)))

;;; Early-boot-safe microsecond delay (no allocation, works before/after PIT init).

(defun sdhci-delay-us (us)
  (let ((start (sup:get-high-precision-timer)))
    (if (and (boundp 'sup::*cpu-speed*)
             (plusp sup::*cpu-speed*))
        (let ((deadline (+ (sup:high-precision-time-units-to-internal-time-units start)
                           us)))
          (loop
             (when (>= (sup:high-precision-time-units-to-internal-time-units
                        (sup:get-high-precision-timer))
                       deadline)
               (return))
             (sys.int::cpu-relax)))
        ;; Conservative fallback before TSC calibration.
        (dotimes (i (* us 200))
          (sys.int::cpu-relax)))))

;;; PCI power management helper (ensure device is in D0).

(defun sdhci-ensure-d0 (device)
  (let ((pm-cap (pci:pci-find-capability device +pci-cap-id-pm+)))
    (when pm-cap
      (let ((pmcsr (pci:pci-config/16 device (+ pm-cap 4))))
        (when (not (zerop (logand pmcsr #x3)))
          (setf (pci:pci-config/16 device (+ pm-cap 4))
                (logand pmcsr (lognot #x3)))
          (sdhci-delay-us 10000))))))

;;; Controller reset, power, and clock control.

(defun sdhci-sw-reset (ctrl mask)
  (setf (sdhci-reg/8 ctrl +sdhci-reg-sw-reset+) mask)
  (dotimes (i 10000 nil)
    (when (zerop (logand (sdhci-reg/8 ctrl +sdhci-reg-sw-reset+) mask))
      (return t))
    (sdhci-delay-us 10)))

(defun sdhci-set-clock (ctrl target-hz)
  ;; Disable SD clock first.
  (setf (sdhci-reg/16 ctrl +sdhci-reg-clock-ctrl+) 0)
  (sdhci-delay-us 100)
  (when (zerop target-hz)
    (setf (sdhci-controller-clock-hz ctrl) 0)
    (return-from sdhci-set-clock t))
  (let* ((base (sdhci-controller-base-clock-hz ctrl))
         (spec (sdhci-controller-spec-version ctrl))
         (div 0)
         (clk-reg 0))
    (cond ((>= spec 2) ; SDHCI 3.00+: 10-bit divided clock mode (divisor = 2*div, or 1 if div=0)
           (if (<= base target-hz)
               (setf div 0)
               (setf div (min #x3FF (ceiling base (* 2 target-hz)))))
           (setf clk-reg (logior (ash (logand div #xFF) 8)
                                 (ash (ldb (byte 2 8) div) 6)
                                 +sdhci-clk-int-en+)))
          (t ; SDHCI 1.0/2.0: power-of-two divider in bits [15:8]
           (let ((d 1))
             (loop while (and (< d 256) (> (truncate base d) target-hz))
                   do (setf d (* d 2)))
             (setf div (ash d -1)
                   clk-reg (logior (ash (logand div #xFF) 8)
                                   +sdhci-clk-int-en+)))))
    (setf (sdhci-reg/16 ctrl +sdhci-reg-clock-ctrl+) clk-reg)
    ;; Wait for Internal Clock Stable (bit 1).
    (let ((stable nil))
      (dotimes (i 10000)
        (when (logtest (sdhci-reg/16 ctrl +sdhci-reg-clock-ctrl+) +sdhci-clk-int-stable+)
          (setf stable t)
          (return))
        (sdhci-delay-us 10))
      (when (not stable)
        (sup:debug-print-line "SDHCI: internal clock failed to stabilize")
        (return-from sdhci-set-clock nil)))
    ;; Enable SD Clock (bit 2).
    (setf (sdhci-reg/16 ctrl +sdhci-reg-clock-ctrl+)
          (logior clk-reg +sdhci-clk-card-en+))
    (sdhci-delay-us 500)
    (setf (sdhci-controller-clock-hz ctrl)
          (if (zerop div) base (truncate base (* 2 div))))
    t))

(defun sdhci-set-power (ctrl)
  (let* ((cap0 (sdhci-controller-cap0 ctrl))
         (voltage (cond ((logtest cap0 +sdhci-cap0-v33+) +sdhci-power-330+)
                        ((logtest cap0 +sdhci-cap0-v30+) +sdhci-power-300+)
                        ((logtest cap0 +sdhci-cap0-v18+) +sdhci-power-180+)
                        (t +sdhci-power-330+))))
    (setf (sdhci-reg/8 ctrl +sdhci-reg-power-ctrl+) 0)
    (sdhci-delay-us 1000)
    (setf (sdhci-reg/8 ctrl +sdhci-reg-power-ctrl+) (logior voltage +sdhci-power-on+))
    (sdhci-delay-us 10000)
    t))

;;; Command execution helpers.

(defun sdhci-wait-inhibit (ctrl need-dat-p)
  (let ((mask (if need-dat-p
                  (logior +sdhci-state-cmd-inhibit+ +sdhci-state-dat-inhibit+)
                  +sdhci-state-cmd-inhibit+)))
    (dotimes (i 100000 nil)
      (when (zerop (logand (sdhci-reg/32 ctrl +sdhci-reg-present-state+) mask))
        (return t))
      (sdhci-delay-us 5))))

(defun sdhci-recover-error (ctrl)
  (let ((err (sdhci-reg/16 ctrl +sdhci-reg-err-status+)))
    (setf (sdhci-reg/16 ctrl +sdhci-reg-int-status+) #xFFFF
          (sdhci-reg/16 ctrl +sdhci-reg-err-status+) #xFFFF)
    (sdhci-sw-reset ctrl (logior +sdhci-reset-cmd+ +sdhci-reset-dat+))
    err))

(defun sdhci-send-command (ctrl cmd-index arg resp-flags &key (data-p nil) (transfer-mode 0))
  "Issue an SD/MMC command and wait for Command Complete.
Returns (VALUES OK RESP0 RESP1 RESP2 RESP3 ERR-STATUS)."
  (let ((need-dat (or data-p (eql (logand resp-flags #x3) +sdhci-cmd-resp-48-busy+))))
    (when (not (sdhci-wait-inhibit ctrl need-dat))
      (sdhci-recover-error ctrl)
      (return-from sdhci-send-command (values nil 0 0 0 0 #xFFFF)))
    ;; Clear pending status bits.
    (setf (sdhci-reg/16 ctrl +sdhci-reg-int-status+) #xFFFF
          (sdhci-reg/16 ctrl +sdhci-reg-err-status+) #xFFFF)
    ;; Write argument and transfer mode.
    (setf (sdhci-reg/32 ctrl +sdhci-reg-argument+) (logand arg #xFFFFFFFF))
    (when data-p
      (setf (sdhci-reg/16 ctrl +sdhci-reg-transfer-mode+) transfer-mode))
    ;; Compose and write Command register (triggers command transmission).
    (let ((cmd-reg (logior (ash (logand cmd-index #x3F) 8)
                           (logand resp-flags #x1F)
                           (if data-p +sdhci-cmd-data-present+ 0))))
      (setf (sdhci-reg/16 ctrl +sdhci-reg-command+) cmd-reg))
    ;; Poll for Command Complete or Error.
    (let ((ok nil)
          (err 0))
      (dotimes (i +sdhci-poll-limit+)
        (let ((sts (sdhci-reg/16 ctrl +sdhci-reg-int-status+)))
          (when (logtest sts +sdhci-int-error+)
            (setf err (sdhci-recover-error ctrl))
            (return))
          (when (logtest sts +sdhci-int-cmd-complete+)
            ;; Clear CMD_COMPLETE only (keep XFER_COMPLETE/DMA/BUF bits intact for data phase).
            (setf (sdhci-reg/16 ctrl +sdhci-reg-int-status+) +sdhci-int-cmd-complete+)
            (setf ok t)
            (return)))
        (sys.int::cpu-relax))
      (when (not ok)
        (when (zerop err)
          (setf err #xFFFE)
          (sdhci-recover-error ctrl))
        (return-from sdhci-send-command (values nil 0 0 0 0 err)))
      ;; For R1b commands without a data phase, wait for Transfer Complete (busy clear).
      (when (and (not data-p)
                 (eql (logand resp-flags #x3) +sdhci-cmd-resp-48-busy+))
        (let ((busy-ok nil))
          (dotimes (i +sdhci-poll-limit+)
            (let ((sts (sdhci-reg/16 ctrl +sdhci-reg-int-status+)))
              (when (logtest sts +sdhci-int-error+)
                (setf err (sdhci-recover-error ctrl))
                (return))
              (when (logtest sts +sdhci-int-xfer-complete+)
                (setf (sdhci-reg/16 ctrl +sdhci-reg-int-status+) +sdhci-int-xfer-complete+)
                (setf busy-ok t)
                (return)))
            (sys.int::cpu-relax))
          (when (not busy-ok)
            (sdhci-recover-error ctrl)
            (return-from sdhci-send-command (values nil 0 0 0 0 (if (zerop err) #xFFFD err))))))
      (values t
              (sdhci-reg/32 ctrl +sdhci-reg-response-0+)
              (sdhci-reg/32 ctrl +sdhci-reg-response-1+)
              (sdhci-reg/32 ctrl +sdhci-reg-response-2+)
              (sdhci-reg/32 ctrl +sdhci-reg-response-3+)
              0))))

;;; PIO & SDMA data block transfer engines.

(defun sdhci-pio-transfer-blocks (ctrl n-blocks virt-addr read-p)
  "Transfer N-BLOCKS 512-byte sectors via 32-bit BUFFER_DATA_PORT PIO."
  (let ((ready-bit (if read-p +sdhci-int-buf-rd-ready+ +sdhci-int-buf-wr-ready+))
        (dwords-per-block (truncate +sdhci-sector-size+ 4)))
    (dotimes (blk n-blocks)
      (let ((ready nil))
        (dotimes (i +sdhci-poll-limit+)
          (let ((sts (sdhci-reg/16 ctrl +sdhci-reg-int-status+)))
            (when (logtest sts +sdhci-int-error+)
              (sdhci-recover-error ctrl)
              (return-from sdhci-pio-transfer-blocks nil))
            (when (logtest sts ready-bit)
              (setf (sdhci-reg/16 ctrl +sdhci-reg-int-status+) ready-bit)
              (setf ready t)
              (return)))
          (sys.int::cpu-relax))
        (when (not ready)
          (sdhci-recover-error ctrl)
          (return-from sdhci-pio-transfer-blocks nil)))
      (let ((blk-virt (+ virt-addr (* blk +sdhci-sector-size+))))
        (if read-p
            (dotimes (w dwords-per-block)
              (setf (sys.int::memref-unsigned-byte-32 blk-virt w)
                    (sdhci-reg/32 ctrl +sdhci-reg-buffer-data+)))
            (dotimes (w dwords-per-block)
              (setf (sdhci-reg/32 ctrl +sdhci-reg-buffer-data+)
                    (sys.int::memref-unsigned-byte-32 blk-virt w))))))
    ;; Wait for Transfer Complete.
    (dotimes (i +sdhci-poll-limit+ nil)
      (let ((sts (sdhci-reg/16 ctrl +sdhci-reg-int-status+)))
        (when (logtest sts +sdhci-int-error+)
          (sdhci-recover-error ctrl)
          (return nil))
        (when (logtest sts +sdhci-int-xfer-complete+)
          (setf (sdhci-reg/16 ctrl +sdhci-reg-int-status+) +sdhci-int-xfer-complete+)
          (return t)))
      (sys.int::cpu-relax))))

(defun sdhci-sdma-wait-complete (ctrl)
  "Wait for SDMA transfer completion, reloading SDMA_ADDR on any 512 KiB boundary."
  (dotimes (i +sdhci-poll-limit+ nil)
    (let ((sts (sdhci-reg/16 ctrl +sdhci-reg-int-status+)))
      (when (logtest sts +sdhci-int-error+)
        (sdhci-recover-error ctrl)
        (return nil))
      (when (logtest sts +sdhci-int-xfer-complete+)
        (setf (sdhci-reg/16 ctrl +sdhci-reg-int-status+)
              (logior +sdhci-int-xfer-complete+ +sdhci-int-dma-int+))
        (return t))
      (when (logtest sts +sdhci-int-dma-int+)
        ;; Clear DMA_INT and write back updated SDMA address to resume across boundary.
        (let ((next-addr (sdhci-reg/32 ctrl +sdhci-reg-sdma-addr+)))
          (setf (sdhci-reg/16 ctrl +sdhci-reg-int-status+) +sdhci-int-dma-int+
                (sdhci-reg/32 ctrl +sdhci-reg-sdma-addr+) next-addr))))
    (sys.int::cpu-relax)))

(defun sdhci-copy-bytes (dst-virt src-virt n-bytes)
  (let ((n-qwords (truncate n-bytes 8)))
    (sys.int::%copy-words dst-virt src-virt n-qwords)))

(defun sdhci-transfer-chunk (ctrl lba count virt-addr read-p use-dma-p)
  "Transfer COUNT (1..128) 512-byte sectors starting at LBA using SDMA or PIO."
  (let* ((n-bytes (* count +sdhci-sector-size+))
         (arg (if (sdhci-controller-high-capacity-p ctrl)
                  lba
                  (* lba +sdhci-sector-size+)))
         (cmd (cond ((and read-p (eql count 1)) +cmd-read-single-block+)
                    (read-p +cmd-read-multiple-block+)
                    ((eql count 1) +cmd-write-single-block+)
                    (t +cmd-write-multiple-block+)))
         (tmode (logior (if use-dma-p +sdhci-tmode-dma-en+ 0)
                        (if read-p +sdhci-tmode-read+ 0)
                        (if (> count 1)
                            (logior +sdhci-tmode-multi-blk+ +sdhci-tmode-blk-cnt-en+)
                            0))))
    (when (not (sdhci-wait-inhibit ctrl t))
      (sdhci-recover-error ctrl)
      (return-from sdhci-transfer-chunk nil))
    (when use-dma-p
      ;; Use the wired 32-bit contiguous bounce buffer so SDMA never crosses 4 GiB.
      (when (not read-p)
        (sdhci-copy-bytes (sdhci-controller-bounce-virt ctrl) virt-addr n-bytes))
      (sup:write-fence)
      ;; Select SDMA mode in Host Control 1.
      (let ((c1 (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)))
        (setf (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)
              (logior (logand c1 (lognot +sdhci-ctrl1-dma-mask+))
                      +sdhci-ctrl1-dma-sdma+)))
      (setf (sdhci-reg/32 ctrl +sdhci-reg-sdma-addr+)
            (sdhci-controller-bounce-phys ctrl)))
    ;; Program Block Size (+ 512 KiB SDMA boundary) and Block Count.
    (setf (sdhci-reg/16 ctrl +sdhci-reg-block-size+)
          (logior +sdhci-sdma-boundary-512k+ +sdhci-sector-size+)
          (sdhci-reg/16 ctrl +sdhci-reg-block-count+) count)
    ;; Issue read/write command.
    (multiple-value-bind (ok r0 r1 r2 r3 err)
        (sdhci-send-command ctrl cmd arg +resp-r1+ :data-p t :transfer-mode tmode)
      (declare (ignore r0 r1 r2 r3))
      (when (not ok)
        (sup:debug-print-line "SDHCI: CMD" cmd " lba=" lba " count=" count " failed err=" err)
        (return-from sdhci-transfer-chunk nil)))
    ;; Complete data phase.
    (let ((data-ok (if use-dma-p
                       (sdhci-sdma-wait-complete ctrl)
                       (sdhci-pio-transfer-blocks ctrl count virt-addr read-p))))
      (when (> count 1)
        ;; Explicit CMD12 STOP_TRANSMISSION for clean multi-block termination.
        (sdhci-send-command ctrl +cmd-stop-transmission+ 0 +resp-r1b+))
      (when (not data-ok)
        (return-from sdhci-transfer-chunk nil))
      (when (and use-dma-p read-p)
        (sup:write-fence)
        (sdhci-copy-bytes virt-addr (sdhci-controller-bounce-virt ctrl) n-bytes))
      t)))

(defun sdhci-rw-sectors (ctrl lba count virt-addr read-p &key force-pio-p)
  "Read or write COUNT sectors at LBA into/from VIRT-ADDR.
Automatically retries once in PIO mode if SDMA encounters an error."
  (let ((offset-lba lba)
        (offset-virt virt-addr)
        (remaining count)
        (use-dma (and (not force-pio-p)
                      (eql (sdhci-controller-transfer-mode ctrl) :sdma)
                      (not (zerop (sdhci-controller-bounce-phys ctrl))))))
    (loop while (plusp remaining)
          do (let* ((chunk (min remaining +sdhci-max-chunk-sectors+))
                    (ok (sdhci-transfer-chunk ctrl offset-lba chunk offset-virt read-p use-dma)))
               (when (and (not ok) use-dma)
                 ;; Fall back to PIO on SDMA error for rock-solid bringup.
                 (sup:debug-print-line "SDHCI: SDMA failed at lba=" offset-lba ", falling back to PIO")
                 (setf use-dma nil
                       (sdhci-controller-transfer-mode ctrl) :pio
                       ok (sdhci-transfer-chunk ctrl offset-lba chunk offset-virt read-p nil)))
               (when (not ok)
                 (return-from sdhci-rw-sectors nil))
               (incf offset-lba chunk)
               (incf offset-virt (* chunk +sdhci-sector-size+))
               (decf remaining chunk)))
    t))

;;; Raw unlocked PIO helpers (usable by panic telemetry writer).

(defun sdhci-read-sectors-pio (ctrl lba count virt-addr)
  (sdhci-rw-sectors ctrl lba count virt-addr t :force-pio-p t))

(defun sdhci-write-sectors-pio (ctrl lba count virt-addr)
  (sdhci-rw-sectors ctrl lba count virt-addr nil :force-pio-p t))

;;; Mezzano disk.lisp callbacks.

(defun sdhci-disk-read (ctrl lba count buffer)
  (when (zerop count)
    (return-from sdhci-disk-read (values t :no-error)))
  (sup:with-mutex ((sdhci-controller-lock ctrl))
    (if (sdhci-rw-sectors ctrl lba count buffer t)
        (values t :no-error)
        (values nil :io-error))))

(defun sdhci-disk-write (ctrl lba count buffer)
  (when (zerop count)
    (return-from sdhci-disk-write (values t :no-error)))
  (sup:with-mutex ((sdhci-controller-lock ctrl))
    (if (sdhci-rw-sectors ctrl lba count buffer nil)
        (values t :no-error)
        (values nil :io-error))))

(defun sdhci-disk-flush (ctrl)
  ;; Poll CMD13 SEND_STATUS until card reports READY_FOR_DATA (bit 8) and TRAN state (4).
  (sup:with-mutex ((sdhci-controller-lock ctrl))
    (dotimes (i 10000 (values t :no-error))
      (multiple-value-bind (ok r0)
          (sdhci-send-command ctrl +cmd-send-status+
                              (ash (sdhci-controller-rca ctrl) 16)
                              +resp-r1+)
        (when (and ok
                   (logbitp 8 r0)
                   (eql (ldb (byte 4 9) r0) 4))
          (return (values t :no-error))))
      (sdhci-delay-us 100))))

;;; CSD / EXT_CSD parsing.
;;;
;;; NOTE: SDHCI strips the trailing 8-bit CRC+end bit from R2 responses,
;;; so JEDEC CSD bit N sits at bit (N - 8) in the 128-bit RESP0..RESP3 block!

(defun sdhci-csd-bits (r0 r1 r2 r3 msb lsb)
  "Extract bitfield [MSB:LSB] from a 128-bit CSD shifted down by 8 bits in R0..R3."
  (let ((shift-lsb (- lsb 8))
        (width (1+ (- msb lsb)))
        (val 0))
    (dotimes (i width val)
      (let* ((bit-pos (+ shift-lsb i))
             (word-idx (truncate bit-pos 32))
             (word-bit (rem bit-pos 32))
             (word (ecase word-idx (0 r0) (1 r1) (2 r2) (3 r3))))
        (when (logbitp word-bit word)
          (setf val (logior val (ash 1 i))))))))

(defun sdhci-decode-csd-sectors (card-type r0 r1 r2 r3)
  (let ((csd-struct (sdhci-csd-bits r0 r1 r2 r3 127 126)))
    (cond
      ((and (eql card-type :sd) (eql csd-struct 1))
       ;; SDHC / SDXC (CSD v2.0): capacity = (C_SIZE + 1) * 512 KiB = (C_SIZE + 1) * 1024 sectors.
       (let ((c-size (sdhci-csd-bits r0 r1 r2 r3 69 48)))
         (* (1+ c-size) 1024)))
      (t
       ;; CSD v1.0 (SDSC or MMC <= 2 GiB; for eMMC > 2 GiB EXT_CSD overrides this).
       (let* ((read-bl-len (sdhci-csd-bits r0 r1 r2 r3 83 80))
              (c-size (sdhci-csd-bits r0 r1 r2 r3 73 62))
              (c-size-mult (sdhci-csd-bits r0 r1 r2 r3 49 47))
              (block-len (ash 1 read-bl-len))
              (mult (ash 1 (+ c-size-mult 2)))
              (bytes (* (1+ c-size) mult block-len)))
         (truncate bytes +sdhci-sector-size+))))))

(defun sdhci-mmc-read-ext-csd (ctrl)
  "Read 512-byte eMMC EXT_CSD via CMD8 (PIO) into bounce buffer.
Returns (VALUES OK SEC-COUNT DEVICE-TYPE EXT-CSD-REV)."
  (let ((buf (sdhci-controller-bounce-virt ctrl)))
    (when (not (sdhci-wait-inhibit ctrl t))
      (return-from sdhci-mmc-read-ext-csd (values nil 0 0 0)))
    (setf (sdhci-reg/16 ctrl +sdhci-reg-block-size+) +sdhci-sector-size+
          (sdhci-reg/16 ctrl +sdhci-reg-block-count+) 1)
    (multiple-value-bind (ok r0 r1 r2 r3 err)
        (sdhci-send-command ctrl +cmd-send-if-cond+ 0 +resp-r1+
                            :data-p t :transfer-mode +sdhci-tmode-read+)
      (declare (ignore r0 r1 r2 r3 err))
      (when (not ok)
        (return-from sdhci-mmc-read-ext-csd (values nil 0 0 0))))
    (when (not (sdhci-pio-transfer-blocks ctrl 1 buf t))
      (return-from sdhci-mmc-read-ext-csd (values nil 0 0 0)))
    ;; EXT_CSD[212..215] = SEC_COUNT (u32 LE), [196] = DEVICE_TYPE, [192] = EXT_CSD_REV.
    (let ((sec-count (sys.int::memref-unsigned-byte-32 (+ buf 212) 0))
          (dev-type  (sys.int::memref-unsigned-byte-8  (+ buf 196) 0))
          (rev       (sys.int::memref-unsigned-byte-8  (+ buf 192) 0)))
      (values t sec-count dev-type rev))))

(defun sdhci-mmc-switch (ctrl index value)
  "Issue eMMC CMD6 SWITCH (Access=Write Byte 3, Index, Value)."
  (let ((arg (logior (ash 3 24)
                     (ash (logand index #xFF) 16)
                     (ash (logand value #xFF) 8))))
    (multiple-value-bind (ok r0)
        (sdhci-send-command ctrl +cmd-switch+ arg +resp-r1b+)
      (declare (ignore r0))
      (when (not ok)
        (return-from sdhci-mmc-switch nil))
      ;; Verify switch succeeded via CMD13 SEND_STATUS (bit 7 = SWITCH_ERROR).
      (multiple-value-bind (sok sr0)
          (sdhci-send-command ctrl +cmd-send-status+
                              (ash (sdhci-controller-rca ctrl) 16)
                              +resp-r1+)
        (and sok (not (logbitp 7 sr0)))))))

;;; Card identification state machine (eMMC + SD).

(defun sdhci-init-mmc (ctrl)
  "Identify an eMMC/MMC card via CMD0 + CMD1 OCR polling."
  (sdhci-send-command ctrl +cmd-go-idle-state+ 0 +resp-none+)
  (sdhci-delay-us 2000)
  ;; Initial CMD1 with sector-mode (bit 30) + 2.7-3.6V + 1.7-1.95V dual-voltage OCR.
  (let ((ocr-arg #x40FF8080)
        (final-ocr nil))
    (dotimes (attempt 1500)
      (multiple-value-bind (ok r0)
          (sdhci-send-command ctrl +cmd-mmc-send-op-cond+ ocr-arg +resp-r3+)
        (when (not ok)
          (return-from sdhci-init-mmc nil))
        (when (logbitp 31 r0) ; Power-up complete (busy=1)
          (setf final-ocr r0)
          (return))
        ;; Echo back supported voltage window + sector-mode request on subsequent polls.
        (setf ocr-arg (logior #x40000000 (logand r0 #x00FF8080))))
      (sdhci-delay-us 1000))
    (when (not final-ocr)
      (sup:debug-print-line "SDHCI: eMMC CMD1 OCR poll timed out")
      (return-from sdhci-init-mmc nil))
    (setf (sdhci-controller-card-type ctrl) :mmc
          (sdhci-controller-high-capacity-p ctrl) (logbitp 30 final-ocr))
    t))

(defun sdhci-init-sd (ctrl)
  "Identify an SD/SDHC/SDXC card via CMD0 + CMD8 + CMD55/ACMD41."
  (sdhci-send-command ctrl +cmd-go-idle-state+ 0 +resp-none+)
  (sdhci-delay-us 2000)
  (let ((sd-v2 nil))
    (multiple-value-bind (ok r0)
        (sdhci-send-command ctrl +cmd-send-if-cond+ #x000001AA +resp-r7+)
      (when (and ok (eql (logand r0 #xFFF) #x1AA))
        (setf sd-v2 t)))
    (let ((acmd41-arg (logior (if sd-v2 (ash 1 30) 0) #x00FF8000))
          (final-ocr nil))
      (dotimes (attempt 1000)
        (multiple-value-bind (ok55)
            (sdhci-send-command ctrl +cmd-app-cmd+ 0 +resp-r1+)
          (when (not ok55)
            (return-from sdhci-init-sd nil)))
        (multiple-value-bind (ok41 r0)
            (sdhci-send-command ctrl +acmd-sd-send-op-cond+ acmd41-arg +resp-r3+)
          (when (not ok41)
            (return-from sdhci-init-sd nil))
          (when (logbitp 31 r0)
            (setf final-ocr r0)
            (return)))
        (sdhci-delay-us 1000))
      (when (not final-ocr)
        (return-from sdhci-init-sd nil))
      (setf (sdhci-controller-card-type ctrl) :sd
            (sdhci-controller-high-capacity-p ctrl) (logbitp 30 final-ocr))
      t)))

(defun %sdhci-probe-checksum (ctrl use-dma-p)
  "Read LBA 0 and LBA 1 (1024 bytes) into the tail of bounce-virt and return a
simple zero-alloc 32-bit FNV-1a checksum, or NIL on I/O failure."
  (let ((dst (+ (sdhci-controller-bounce-virt ctrl) 4096)))
    (when (not (sdhci-transfer-chunk ctrl 0 2 dst t use-dma-p))
      (return-from %sdhci-probe-checksum nil))
    (let ((h #x811C9DC5))
      (dotimes (i 1024 h)
        (let ((b (sys.int::memref-unsigned-byte-8 dst i)))
          (setf h (logand (* (logxor h b) #x01000193) #xFFFFFFFF)))))))

(defun sdhci-identify-card (ctrl)
  "Identify card, determine sector count, select card, configure bus width & clock."
  ;; Non-eMMC slots: check Card Inserted bit 16.
  (when (not (sdhci-controller-emmc-p ctrl))
    (let ((state (sdhci-reg/32 ctrl +sdhci-reg-present-state+)))
      (when (not (logtest state +sdhci-state-card-inserted+))
        (sup:debug-print-line "SDHCI: SD slot empty (PRESENT_STATE=" state ")")
        (return-from sdhci-identify-card nil))))
  ;; Try MMC first on eMMC controller, SD first on SD slot (with fallback).
  (let ((identified (if (sdhci-controller-emmc-p ctrl)
                        (or (sdhci-init-mmc ctrl) (sdhci-init-sd ctrl))
                        (or (sdhci-init-sd ctrl) (sdhci-init-mmc ctrl)))))
    (when (not identified)
      (return-from sdhci-identify-card nil)))
  ;; CMD2: ALL_SEND_CID.
  (multiple-value-bind (ok c0 c1 c2 c3)
      (sdhci-send-command ctrl +cmd-all-send-cid+ 0 +resp-r2+)
    (when (not ok)
      (sup:debug-print-line "SDHCI: CMD2 ALL_SEND_CID failed")
      (return-from sdhci-identify-card nil))
    (let ((cid (sys.int::make-simple-vector 4 :wired)))
      (setf (svref cid 0) c0 (svref cid 1) c1 (svref cid 2) c2 (svref cid 3) c3
            (sdhci-controller-cid ctrl) cid)))
  ;; CMD3: SET_RELATIVE_ADDR (MMC) or SEND_RELATIVE_ADDR (SD).
  (if (eql (sdhci-controller-card-type ctrl) :mmc)
      (let ((rca 1))
        (when (not (sdhci-send-command ctrl +cmd-send-relative-addr+ (ash rca 16) +resp-r1+))
          (sup:debug-print-line "SDHCI: MMC CMD3 SET_RELATIVE_ADDR failed")
          (return-from sdhci-identify-card nil))
        (setf (sdhci-controller-rca ctrl) rca))
      (multiple-value-bind (ok r0)
          (sdhci-send-command ctrl +cmd-send-relative-addr+ 0 +resp-r6+)
        (when (not ok)
          (sup:debug-print-line "SDHCI: SD CMD3 SEND_RELATIVE_ADDR failed")
          (return-from sdhci-identify-card nil))
        (setf (sdhci-controller-rca ctrl) (ldb (byte 16 16) r0))))
  ;; CMD9: SEND_CSD.
  (multiple-value-bind (ok r0 r1 r2 r3)
      (sdhci-send-command ctrl +cmd-send-csd+
                          (ash (sdhci-controller-rca ctrl) 16)
                          +resp-r2+)
    (when (not ok)
      (sup:debug-print-line "SDHCI: CMD9 SEND_CSD failed")
      (return-from sdhci-identify-card nil))
    (setf (sdhci-controller-n-sectors ctrl)
          (sdhci-decode-csd-sectors (sdhci-controller-card-type ctrl) r0 r1 r2 r3)))
  ;; CMD7: SELECT_CARD.
  (when (not (sdhci-send-command ctrl +cmd-select-card+
                                 (ash (sdhci-controller-rca ctrl) 16)
                                 +resp-r1b+))
    (sup:debug-print-line "SDHCI: CMD7 SELECT_CARD failed")
    (return-from sdhci-identify-card nil))
  ;; Set block length 512 for byte-addressed cards (also harmless on HC cards).
  (when (not (sdhci-controller-high-capacity-p ctrl))
    (sdhci-send-command ctrl +cmd-set-blocklen+ +sdhci-sector-size+ +resp-r1+))
  ;; Ramp clock to 25 MHz baseline first.
  (sdhci-set-clock ctrl 25000000)
  ;; For eMMC: read EXT_CSD for exact SEC_COUNT (> 2 GiB, e.g. 14.7 GiB DB4016)
  ;; and safely upgrade to 4-bit -> 8-bit -> High-Speed 50 MHz with live readback verification!
  (let ((mmc-dev-type 0))
    (when (eql (sdhci-controller-card-type ctrl) :mmc)
      (multiple-value-bind (ok sec-count dev-type rev)
          (sdhci-mmc-read-ext-csd ctrl)
        (when (and ok (plusp sec-count))
          (setf (sdhci-controller-n-sectors ctrl) sec-count
                mmc-dev-type dev-type)
          (sup:debug-print-line "SDHCI: eMMC EXT_CSD rev=" rev
                                " dev-type=" dev-type
                                " sec-count=" sec-count)))
      ;; Establish known-good 4-bit 25 MHz baseline first.
      (when (sdhci-mmc-switch ctrl 183 1)
        (let ((c1 (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)))
          (setf (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)
                (logior (logand c1 (lognot +sdhci-ctrl1-8bit+))
                        +sdhci-ctrl1-4bit+)
                (sdhci-controller-bus-width ctrl) 4)))
      ;; Capture baseline LBA 0..1 checksum so higher-speed upgrades can be verified bit-exact.
      (let ((base-sum (%sdhci-probe-checksum ctrl nil)))
        (when base-sum
          ;; Upgrade 1: 8-bit bus width (EXT_CSD[183] = 2) if controller supports 8-bit.
          (when (and (logtest (sdhci-controller-cap0 ctrl) +sdhci-cap0-8bit+)
                     (sdhci-mmc-switch ctrl 183 2))
            (let ((c1 (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)))
              (setf (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)
                    (logior (logand c1 (lognot +sdhci-ctrl1-4bit+))
                            +sdhci-ctrl1-8bit+)))
            (let ((sum8 (%sdhci-probe-checksum ctrl nil)))
              (cond ((eql sum8 base-sum)
                     (setf (sdhci-controller-bus-width ctrl) 8)
                     (sup:debug-print-line "SDHCI: eMMC verified 8-bit bus width!"))
                    (t
                     (sup:debug-print-line "SDHCI: 8-bit verify failed, reverting to 4-bit")
                     (sdhci-recover-error ctrl)
                     (sdhci-mmc-switch ctrl 183 1)
                     (let ((c1 (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)))
                       (setf (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)
                             (logior (logand c1 (lognot +sdhci-ctrl1-8bit+))
                                     +sdhci-ctrl1-4bit+)
                             (sdhci-controller-bus-width ctrl) 4))))))
          ;; Upgrade 2: High-Speed 50/52 MHz (EXT_CSD[185] = 1) if card & host support HS.
          (when (and (logtest mmc-dev-type #x02)
                     (logtest (sdhci-controller-cap0 ctrl) +sdhci-cap0-hispd+)
                     (sdhci-mmc-switch ctrl 185 1))
            (let ((c1 (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)))
              (setf (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)
                    (logior c1 +sdhci-ctrl1-hispd+)))
            (sdhci-set-clock ctrl 50000000)
            (let* ((sum-pio (%sdhci-probe-checksum ctrl nil))
                   (sum-dma (when (and (eql sum-pio base-sum)
                                       (eql (sdhci-controller-transfer-mode ctrl) :sdma))
                              (%sdhci-probe-checksum ctrl t))))
              (cond ((and (eql sum-pio base-sum)
                          (or (not (eql (sdhci-controller-transfer-mode ctrl) :sdma))
                              (eql sum-dma base-sum)))
                     (setf (sdhci-controller-high-speed-p ctrl) t)
                     (sup:debug-print-line "SDHCI: eMMC verified High-Speed 50MHz ("
                                           (sdhci-controller-bus-width ctrl) "-bit)!"))
                    (t
                     (sup:debug-print-line "SDHCI: HS50 verify failed, reverting to 25MHz")
                     (sdhci-recover-error ctrl)
                     (sdhci-set-clock ctrl 25000000)
                     (let ((c1 (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)))
                       (setf (sdhci-reg/8 ctrl +sdhci-reg-host-ctrl1+)
                             (logand c1 (lognot +sdhci-ctrl1-hispd+))))
                     (sdhci-mmc-switch ctrl 185 0)
                     (setf (sdhci-controller-high-speed-p ctrl) nil)))))))))
  (when (zerop (sdhci-controller-n-sectors ctrl))
    (sup:debug-print-line "SDHCI: card reported 0 sectors")
    (return-from sdhci-identify-card nil))
  (setf (sdhci-controller-card-present-p ctrl) t)
  t)

(defun sdhci-next-disk-name (emmc-p)
  (let ((prefix (if emmc-p "mmcblk" "sd"))
        (idx 0))
    (dolist (c *sdhci-controllers*)
      (when (eql (not (null (sdhci-controller-emmc-p c))) (not (null emmc-p)))
        (incf idx)))
    (case idx
      (0 (if emmc-p "mmcblk0" "sd0"))
      (1 (if emmc-p "mmcblk1" "sd1"))
      (2 (if emmc-p "mmcblk2" "sd2"))
      (3 (if emmc-p "mmcblk3" "sd3"))
      (t prefix))))

(defun sdhci-find-registered-disk (ctrl)
  (dolist (d (sup:all-disks) nil)
    (when (eq (sup::disk-device d) ctrl)
      (return d))))

(defun sdhci-poll-sd-hotplug ()
  "Check removable SDHCI slots (e.g., 8086:2296 SD card reader) for newly inserted cards.
Returns the newly registered controller or NIL."
  (dolist (ctrl *sdhci-controllers* nil)
    (when (and (not (sdhci-controller-emmc-p ctrl))
               (not (sdhci-controller-card-present-p ctrl)))
      (let ((state (sdhci-reg/32 ctrl +sdhci-reg-present-state+)))
        (when (logtest state +sdhci-state-card-inserted+)
          (sup:with-mutex ((sdhci-controller-lock ctrl))
            (sdhci-set-power ctrl)
            (sdhci-set-clock ctrl 400000)
            (when (sdhci-identify-card ctrl)
              (sup:register-disk ctrl
                                 t
                                 (sdhci-controller-n-sectors ctrl)
                                 +sdhci-sector-size+
                                 +sdhci-max-chunk-sectors+
                                 #'sdhci-disk-read
                                 #'sdhci-disk-write
                                 #'sdhci-disk-flush
                                 (sdhci-next-disk-name nil))
              (setf (sdhci-controller-disk ctrl) (sdhci-find-registered-disk ctrl))
              (sup:debug-print-line "SDHCI: hotplugged SD card ("
                                    (sdhci-controller-n-sectors ctrl) " sectors)")
              (return ctrl))))))))

;;; Controller probe & PCI registration.

(defun sdhci-probe-controller (device)
  (when (logbitp 0 (pci:pci-bar device 0))
    ;; BAR0 must be MMIO.
    (return-from sdhci-probe-controller nil))
  (let ((bar-size (pci:pci-bar-size device 0)))
    (when (or (not bar-size) (< bar-size #x100))
      (return-from sdhci-probe-controller nil)))
  (sdhci-ensure-d0 device)
  ;; Allocate bounce buffer BEFORE mapping MMIO so failure cannot leak a physical-region slot.
  (let* ((vid (pci:pci-config/16 device pci:+pci-config-vendorid+))
         (did (pci:pci-config/16 device pci:+pci-config-deviceid+))
         (emmc-p (and (eql vid +pci-vendor-intel+)
                      (eql did +pci-device-bsw-emmc+)))
         (bounce (sup:make-dma-buffer +sdhci-bounce-bytes+
                                      :name "SDHCI bounce buffer"
                                      :contiguous t
                                      :32-bit t
                                      :cache-mode :write-back
                                      :errorp nil)))
    (when (not bounce)
      (sup:debug-print-line "SDHCI: failed to allocate 256K 32-bit bounce DMA buffer")
      (return-from sdhci-probe-controller nil))
    (let ((regs (pci:pci-map-bar-region device 0 0 (min #x1000 (pci:pci-bar-size device 0))
                                        :cache-mode :uncached
                                        :name "SDHCI registers")))
      (pci::pci-update-command device
                               (logior (ash 1 pci:+pci-command-bus-master+)
                                       (ash 1 pci:+pci-command-interrupt-disable+))
                               t)
      (let* ((ctrl (make-sdhci-controller
                    :pci-device device
                    :regs regs
                    :emmc-p emmc-p
                    :bounce-dma bounce
                    :bounce-virt (sup:dma-buffer-virtual-address bounce)
                    :bounce-phys (sup:dma-buffer-physical-address bounce))))
        ;; Reset controller completely.
        (when (not (sdhci-sw-reset ctrl +sdhci-reset-all+))
          (sup:debug-print-line "SDHCI: SW_RESET_ALL timed out on " vid ":" did)
          (pci::pci-update-command device (ash 1 pci:+pci-command-bus-master+) nil)
          (sup:release-dma-buffer bounce)
          (return-from sdhci-probe-controller nil))
        (let* ((ver (logand (sdhci-reg/16 ctrl +sdhci-reg-host-version+) #xFF))
               (cap0 (sdhci-reg/32 ctrl +sdhci-reg-cap0+))
               (cap1 (sdhci-reg/32 ctrl +sdhci-reg-cap1+))
               (base-mhz (if (>= ver 2)
                             (ldb (byte 8 8) cap0)
                             (ldb (byte 6 8) cap0)))
               (base-hz (* (if (zerop base-mhz) 200 base-mhz) 1000000)))
          (setf (sdhci-controller-spec-version ctrl) ver
                (sdhci-controller-cap0 ctrl) cap0
                (sdhci-controller-cap1 ctrl) cap1
                (sdhci-controller-base-clock-hz ctrl) base-hz
                (sdhci-controller-transfer-mode ctrl)
                (if (logtest cap0 +sdhci-cap0-sdma+) :sdma :pio))
          (sup:debug-print-line "SDHCI: " vid ":" did
                                (if emmc-p " [eMMC]" " [SD]")
                                " ver=3." ver
                                " cap0=" cap0
                                " base-clk=" base-mhz "MHz"
                                " mode=" (sdhci-controller-transfer-mode ctrl)))
        ;; Configure power, max data timeout, 400 kHz identification clock, and status enables.
        (sdhci-set-power ctrl)
        (setf (sdhci-reg/8 ctrl +sdhci-reg-timeout-ctrl+) #x0E
              (sdhci-reg/16 ctrl +sdhci-reg-int-en+) #x01FF
              (sdhci-reg/16 ctrl +sdhci-reg-err-en+) #xFFFF
              (sdhci-reg/16 ctrl +sdhci-reg-int-sig-en+) 0
              (sdhci-reg/16 ctrl +sdhci-reg-err-sig-en+) 0)
        (when (not (sdhci-set-clock ctrl 400000))
          (pci::pci-update-command device (ash 1 pci:+pci-command-bus-master+) nil)
          (sup:release-dma-buffer bounce)
          (return-from sdhci-probe-controller nil))
        ;; Compute unique disk name before pushing controller into *SDHCI-CONTROLLERS*.
        (let ((disk-name (sdhci-next-disk-name emmc-p)))
          ;; Record controller regardless of whether a removable SD card is inserted.
          (sup::push-wired ctrl *sdhci-controllers*)
          ;; Identify card and register block device with Mezzano's supervisor disk layer.
          (when (sdhci-identify-card ctrl)
            (sup:register-disk ctrl
                               t
                               (sdhci-controller-n-sectors ctrl)
                               +sdhci-sector-size+
                               +sdhci-max-chunk-sectors+
                               #'sdhci-disk-read
                               #'sdhci-disk-write
                               #'sdhci-disk-flush
                               disk-name)
            (setf (sdhci-controller-disk ctrl) (sdhci-find-registered-disk ctrl))
            (sup:debug-print-line "SDHCI: registered " disk-name
                                  " type=" (sdhci-controller-card-type ctrl)
                                  " sectors=" (sdhci-controller-n-sectors ctrl)
                                  " width=" (sdhci-controller-bus-width ctrl) "bit"
                                  " clk=" (sdhci-controller-clock-hz ctrl) "Hz")))
        ctrl))))

(defun pci::sdhci-pci-register (device)
  "Probe and initialize a PCI SDHCI 3.0 controller (called from PCI-DETECT)."
  (declare (mezzano.compiler::closure-allocation :wired))
  ;; Skip SDIO-only controller (8086:2295) if present.
  (when (and (eql (pci:pci-config/16 device pci:+pci-config-vendorid+) +pci-vendor-intel+)
             (eql (pci:pci-config/16 device pci:+pci-config-deviceid+) +pci-device-bsw-sdio+))
    (return-from pci::sdhci-pci-register nil))
  (sdhci-probe-controller device))

(defun sdhci-find-emmc ()
  "Return the active Intel eMMC SDHCI controller if probed and card-ready, or NIL."
  (dolist (ctrl *sdhci-controllers* nil)
    (when (and (sdhci-controller-card-present-p ctrl)
               (or (sdhci-controller-emmc-p ctrl)
                   (eql (sdhci-controller-card-type ctrl) :mmc)))
      (return ctrl))))

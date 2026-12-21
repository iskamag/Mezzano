;;;; 16550A UART driver

(in-package :mezzano.supervisor)

;;; Serial registers.
(defconstant +serial-RBR+ 0 "Receive buffer, R/O, DLAB=0.")
(defconstant +serial-THR+ 0 "Transmitter holding, W/O, DLAB=0.")
(defconstant +serial-IER+ 1 "Interrupt enable, R/W, DLAB=0.")
(defconstant +serial-IIR+ 2 "Interrupt identification, R/O.")
(defconstant +serial-FCR+ 2 "FIFO control, W/O.")
(defconstant +serial-LCR+ 3 "Line control, R/W.")
(defconstant +serial-MCR+ 4 "Modem control, R/W.")
(defconstant +serial-LSR+ 5 "Line status, R/O.")
(defconstant +serial-MSR+ 6 "Modem status, R/O.")
(defconstant +serial-SCR+ 7 "Scratch, R/W.")
(defconstant +serial-DLL+ 0 "Divisor latch LSB, R/W, DLAB=1.")
(defconstant +serial-DLH+ 1 "Divisor latch MSB, R/W, DLAB=1.")

;;; Interrupt enable bits.
(defconstant +serial-ier-received-data-available+ #x01)
(defconstant +serial-ier-transmitter-holding-register-empty+ #x02)
(defconstant +serial-ier-receiver-line-status-register-change+ #x04)
(defconstant +serial-ier-modem-status-register-change+ #x08)
(defconstant +serial-ier-sleep-mode+ #x10)
(defconstant +serial-ier-low-power-mode+ #x20)

;;; Interrupt identification bits.
(defconstant +serial-iir-interrupt-not-pending+ #x01)
(defconstant +serial-iir-interrupt+ #b00001110)
(defconstant +serial-iir-interrupt-modem-status-change+ #b00000000)
(defconstant +serial-iir-interrupt-transmitter-holding-register-empty+ #b00000010)
(defconstant +serial-iir-interrupt-received-data-available+ #b00000100)
(defconstant +serial-iir-interrupt-line-status-change+ #b00000110)
(defconstant +serial-iir-interrupt-character-timeout+ #b00001100)
(defconstant +serial-iir-64-byte-fifo-enabled+ #x20)
(defconstant +serial-iir-fifo-status+ #b11000000)
(defconstant +serial-iir-no-fifo+ #b00000000)
(defconstant +serial-iir-unusable-fifo+ #b10000000)
(defconstant +serial-iir-fifo-enabled+ #b11000000)

;;; FIFO control bits.
(defconstant +serial-fcr-enable+ #x01)
(defconstant +serial-fcr-clear-rx+ #x02)
(defconstant +serial-fcr-clear-tx+ #x04)
(defconstant +serial-fcr-dma-mode-0+ #x00)
(defconstant +serial-fcr-dma-mode-1+ #x08)
(defconstant +serial-fcr-enable-64-byte-fifo+ #x20)
(defconstant +serial-fcr-rx-trigger-level+ #b11000000)
(defconstant +serial-rx-trigger-1-byte+ #b00000000)
(defconstant +serial-rx-trigger-4-bytes+ #b01000000)
(defconstant +serial-rx-trigger-8-bytes+ #b10000000)
(defconstant +serial-rx-trigger-14-bytes+ #b11000000)

;;; Line control bits.
(defconstant +serial-lcr-data+ #b00000011
  "Data size bits in LCR.")
(defconstant +serial-lcr-data-5+ 0 "5 data bits.")
(defconstant +serial-lcr-data-6+ 1 "6 data bits.")
(defconstant +serial-lcr-data-7+ 2 "7 data bits.")
(defconstant +serial-lcr-data-8+ 3 "8 data bits.")
(defconstant +serial-lcr-stop-2+ #x04
  "Use 2 stop bits (or 1.5 with 5 bit words).")
(defconstant +serial-lcr-parity+ #b00111000
  "Parity bits in LCR.")
(defconstant +serial-lcr-no-parity+   #b00000000)
(defconstant +serial-lcr-odd-parity+  #b00001000)
(defconstant +serial-lcr-even-parity+ #b00011000)
(defconstant +serial-lcr-high-parity+ #b00101000)
(defconstant +serial-lcr-low-parity+  #b00111000)
(defconstant +serial-lcr-break-signal-enable+ #x40)
(defconstant +serial-lcr-dlab+ #x80
  "Enable access to config registers.")

;;; Modem control bits.
(defconstant +serial-mcr-data-terminal-ready+ #x01)
(defconstant +serial-mcr-request-to-send+ #x02)
(defconstant +serial-mcr-auxiliary-output-1+ #x04)
(defconstant +serial-mcr-auxiliary-output-2+ #x08)
(defconstant +serial-mcr-loopback-mode+ #x10)
(defconstant +serial-mcr-autoflow-control+ #x20)

;;; Line status bits.
(defconstant +serial-lsr-data-available+ 0)
(defconstant +serial-lsr-overrun-error+ 1)
(defconstant +serial-lsr-parity-error+ 2)
(defconstant +serial-lsr-framing-error+ 3)
(defconstant +serial-lsr-break-signal+ 4)
(defconstant +serial-lsr-thr-empty+ 5)
(defconstant +serial-lsr-thr-empty-line-idle+ 6)
(defconstant +serial-lsr-bad-fifo-data+ 7)

;;; Modem status bits.
(defconstant +serial-msr-clear-to-send-change+ 0)
(defconstant +serial-msr-data-set-ready-change+ 1)
(defconstant +serial-msr-ring-indicator-trailing-edge+ 2)
(defconstant +serial-msr-carrier-detect-change+ 3)
(defconstant +serial-msr-clear-to-send+ 4)
(defconstant +serial-msr-data-set-ready+ 5)
(defconstant +serial-msr-ring-indicator+ 6)
(defconstant +serial-msr-carrier-detect+ 7)

(defconstant +bochs-log-port+ #xE9)

(defconstant +debug-serial-tx-fifo-size+ 16)

(sys.int::defglobal *debug-serial-io-port*)
(sys.int::defglobal *debug-serial-io-shift*)
(sys.int::defglobal *debug-serial-read-fn*)
(sys.int::defglobal *debug-serial-write-fn*)
(sys.int::defglobal *debug-serial-lock*)
(sys.int::defglobal *debug-serial-at-line-start*)
(sys.int::defglobal *debug-serial-column*)
(sys.int::defglobal *debug-serial-irq*)
(sys.int::defglobal *debug-serial-irq-attachment*)
(sys.int::defglobal *debug-serial-baud*)

;; Low-level byte functions.

(defun uart-16550-reg-address (reg)
  (+ *debug-serial-io-port* (ash reg *debug-serial-io-shift*)))

(defun uart-16550-reg (reg)
  (funcall *debug-serial-read-fn* (uart-16550-reg-address reg)))

(defun (setf uart-16550-reg) (value reg)
  (funcall *debug-serial-write-fn*
           value
           (uart-16550-reg-address reg)))

(defun debug-serial-write-byte-1 (byte)
  #+x86-64
  (setf (sys.int::io-port/8 +bochs-log-port+) byte)
  ;; Wait for the TX FIFO to empty.
  (loop
     until (logbitp +serial-lsr-thr-empty+
                    (uart-16550-reg +serial-LSR+)))
  ;; Write byte.
  (setf (uart-16550-reg +serial-THR+) byte))

;; High-level character functions. These assume that whatever is on the other
;; end of the port uses UTF-8 with CRLF newlines.

(defun debug-serial-write-char (char)
  (safe-without-interrupts (char)
    (with-symbol-spinlock (*debug-serial-lock*)
      (cond ((eql char #\Newline)
             (setf *debug-serial-at-line-start* t
                   *debug-serial-column* 0)
             ;; Turn #\Newline into CRLF
             (debug-serial-write-byte-1 #x0D)
             (debug-serial-write-byte-1 #x0A))
            (t
             (setf *debug-serial-at-line-start* nil)
             (incf *debug-serial-column*)
             (with-utf-8-bytes (char byte)
               (debug-serial-write-byte-1 byte)))))))

(defun debug-serial-write-string (string)
  (safe-without-interrupts (string)
    (with-symbol-spinlock (*debug-serial-lock*)
      (dotimes (i (string-length string))
        (let ((char (char string i)))
          (cond ((eql char #\Newline)
                 (setf *debug-serial-at-line-start* t
                       *debug-serial-column* 0)
                 ;; Turn #\Newline into CRLF
                 (debug-serial-write-byte-1 #x0D)
                 (debug-serial-write-byte-1 #x0A))
                (t
                 (setf *debug-serial-at-line-start* nil)
                 (incf *debug-serial-column*)
                 (with-utf-8-bytes (char byte)
                   (debug-serial-write-byte-1 byte)))))))))

(defun debug-serial-flush-buffer (buf)
  (safe-without-interrupts (buf)
    (with-symbol-spinlock (*debug-serial-lock*)
      (let ((buf-data (car buf)))
        ;; To get inline wired accessors....
        (declare (type (simple-array (unsigned-byte 8) (*)) buf-data)
                 (optimize speed (safety 0)))
        (dotimes (i (cdr buf))
          (let ((byte (aref buf-data (the fixnum i))))
            (cond ((eql byte #.(char-code #\Newline))
                   (setf *debug-serial-at-line-start* t
                         *debug-serial-column* 0)
                   ;; Turn #\Newline into CRLF
                   (debug-serial-write-byte-1 #x0D)
                   (debug-serial-write-byte-1 #x0A))
                  (t
                   (setf *debug-serial-at-line-start* nil)
                   ;; Continuation bytes do not start a new character.
                   (unless (eql (logand byte #xC0) #x80)
                     (incf *debug-serial-column*))
                   (debug-serial-write-byte-1 byte)))))))))

(defun debug-serial-stream (op &optional arg)
  (ecase op
    (:read-char (debug-serial-read-char))
    (:clear-input (debug-serial-clear-input))
    (:write-char (debug-serial-write-char arg))
    (:write-string (debug-serial-write-string arg))
    (:flush-buffer (debug-serial-flush-buffer arg))
    (:force-output)
    (:start-line-p *debug-serial-at-line-start*)))

(sys.int::defglobal *debug-serial-reinit* nil)

(defun initialize-debug-serial (io-port io-shift io-read-fn io-write-fn irq baud &optional (reinit t))
  (setf *debug-serial-io-port* io-port
        *debug-serial-io-shift* io-shift
        *debug-serial-read-fn* io-read-fn
        *debug-serial-irq* irq
        *debug-serial-irq-attachment* nil
        *debug-serial-rx-fifo* nil
        *debug-serial-reinit* reinit
        *debug-serial-baud* baud
        *debug-serial-write-fn* io-write-fn
        *debug-serial-lock* :unlocked
        *debug-serial-at-line-start* t
        *debug-serial-column* 0)
  ;; Initialize port.
  (when reinit
    (let ((divisor (truncate 115200 baud)))
      (setf
       ;; Turn interrupts off until INITIALIZE-DEBUG-SERIAL-READS attaches the IRQ.
       (uart-16550-reg +serial-IER+) #x00
       ;; DLAB on.
       (uart-16550-reg +serial-LCR+) +serial-lcr-dlab+
       ;; Set divisor low/high bytes.
       (uart-16550-reg +serial-DLL+) (ldb (byte 8 0) divisor)
       (uart-16550-reg +serial-DLH+) (ldb (byte 8 8) divisor)
       ;; 8N1, DLAB off.
       (uart-16550-reg +serial-LCR+) (logior +serial-lcr-data-8+
                                             +serial-lcr-no-parity+)
       ;; Enable FIFOs, clear them and use the 14-byte threshold.
       (uart-16550-reg +serial-FCR+) (logior +serial-fcr-enable+
                                             +serial-fcr-clear-rx+
                                             +serial-fcr-clear-tx+
                                             +serial-rx-trigger-14-bytes+)
       ;; Enable RTS, DTR, and enable aux output 2, required for IRQs.
       (uart-16550-reg +serial-MCR+) (logior +serial-mcr-data-terminal-ready+
                                             +serial-mcr-request-to-send+
                                             +serial-mcr-auxiliary-output-2+))))
  (debug-set-output-pseudostream #'debug-serial-stream))

(defun debug-serial-read-byte-1-blocking ()
  ;; Wait for the RX FIFO to have data available.
  (loop
        until (logbitp +serial-lsr-data-available+
                       (uart-16550-reg +serial-LSR+)))
  ;; Read byte.
  (uart-16550-reg +serial-RBR+))

;;; Receive buffering.
;;;
;;; The UART asserts a level-triggered interrupt while its receive FIFO has
;;; data. The FIFO holds 16 bytes, so it must be drained inside the interrupt
;;; handler: the reader thread is busy evaluating while input is arriving and
;;; cannot be relied on to empty it in time.

(defconstant +debug-serial-rx-fifo-size+ 1024)

(sys.int::defglobal *debug-serial-rx-fifo* nil)

(defun initialize-debug-serial-reads ()
  ;; IRQ setup cannot be done in initialize-debug-serial because that runs
  ;; very early during boot, before interrupt objects exist.
  (unless *debug-serial-irq-attachment*
    (setf *debug-serial-rx-fifo* (make-irq-fifo +debug-serial-rx-fifo-size+
                                               :element-type '(unsigned-byte 8)
                                               :name "Debug serial receive"))
    ;; Attach and unmask the IRQ while UART RX interrupts are disabled so no
    ;; rising edge is lost on edge-triggered ISA IRQs.
    (setf (uart-16550-reg +serial-IER+) #x00)
    (setf *debug-serial-irq-attachment*
          (irq-attach (platform-irq *debug-serial-irq*)
                      'debug-serial-irq-handler
                      'debug-serial-irq))
    ;; Discard stale bytes and enable RX interrupts atomically relative to the
    ;; local CPU so any subsequent arrival raises a clean edge.
    (safe-without-interrupts ()
      (loop
         (when (not (logbitp +serial-lsr-data-available+
                              (uart-16550-reg +serial-LSR+)))
           (return))
         (uart-16550-reg +serial-RBR+))
      (setf (uart-16550-reg +serial-IER+) +serial-ier-received-data-available+))))

(defun debug-serial-rx-fill ()
  "Drain the UART receive FIFO into the software FIFO. Runs in IRQ context."
  (loop
     (when (not (logbitp +serial-lsr-data-available+
                          (uart-16550-reg +serial-LSR+)))
       (return))
     ;; Always consume the byte, even when the software FIFO is full; the
     ;; interrupt stays asserted until the hardware FIFO is drained.
     (irq-fifo-push (uart-16550-reg +serial-RBR+) *debug-serial-rx-fifo*)))

(defun debug-serial-irq-handler (interrupt-frame irq)
  (declare (ignore interrupt-frame irq))
  (debug-serial-rx-fill)
  :completed)

(defun debug-serial-read-byte ()
  (cond (*debug-serial-rx-fifo*
         (irq-fifo-pop *debug-serial-rx-fifo*))
        (t
         ;; Interrupts are not up yet.
         (debug-serial-read-byte-1-blocking))))

(defun debug-serial-clear-input ()
  "Discard bytes received but not yet read."
  (when *debug-serial-rx-fifo*
    (irq-fifo-reset *debug-serial-rx-fifo*)))

(defun utf8-sequence-length (byte)
  (cond
    ((eql (logand byte #x80) #x00)
     (values 1 byte))
    ((eql (logand byte #xE0) #xC0)
     (values 2 (logand byte #x1F)))
    ((eql (logand byte #xF0) #xE0)
     (values 3 (logand byte #x0F)))
    ((eql (logand byte #xF8) #xF0)
     (values 4 (logand byte #x07)))
    (t (values nil nil))))

(defun debug-serial-read-char ()
  (multiple-value-bind (length value)
      (utf8-sequence-length (debug-serial-read-byte))
    (let ((result
            (cond ((null length)
                   (code-char #xFFFD))
                  (t
                   ;; Read remaining bytes. They must all be continuation bytes.
                   (dotimes (i (1- length)
                             (or (and (not (<= #xD800 value #xDFFF))
                                      (code-char value))
                                 (code-char #xFFFD)))
                     (let ((byte (debug-serial-read-byte)))
                       (unless (eql (logand byte #xC0) #x80)
                         (return (code-char #xFFFD)))
                       (setf value (logior (ash value 6) (logand byte #x3F)))))))))
      (debug-serial-write-char result)
      result)))

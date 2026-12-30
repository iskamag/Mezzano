;;;; Opt-in ACPI C2 for AMD systems with a common SystemIO entry port.
;;;; No port is inferred from CPU family or copied from another machine.

(in-package :mezzano.supervisor)

(defun cst-io-port (descriptor)
  ;; ACPI Generic Register Descriptor: large item, 12 byte payload.
  ;; Require an 8-bit SystemIO register with a 16-bit I/O address.
  (when (aml-buffer-p descriptor)
    (let ((bytes (aml-buffer-bytes descriptor)))
      (when (and (>= (length bytes) 15)
                 (eql (svref bytes 0) #x82)
                 (eql (svref bytes 1) 12)
                 (eql (svref bytes 2) 0)
                 (eql (svref bytes 3) 1)
                 (eql (svref bytes 4) 8)
                 (eql (svref bytes 5) 0)
                 (member (svref bytes 6) '(0 1))
                 (loop for i from 9 below 15 always (eql (svref bytes i) 0)))
        (let ((port (+ (svref bytes 7) (ash (svref bytes 8) 8))))
          (when (<= #x100 port #xFFFE) port))))))

(defun cst-c2-port (package)
  (when (aml-package-p package)
    (let ((states (aml-package-elements package)))
      (when (and (> (length states) 1)
                 (eql (svref states 0) (1- (length states))))
        (loop for i from 1 below (length states)
              for entry = (aml-deref (svref states i))
              for fields = (and (aml-package-p entry) (aml-package-elements entry))
              when (and (eql (length fields) 4)
                        (eql (svref fields 1) 2)
                        (typep (svref fields 2) '(integer 0 100)))
                return (cst-io-port (aml-deref (svref fields 0))))))))

(defun common-c2-port ()
  ;; Reject partial or heterogeneous tables. This driver has no CPU-local
  ;; _CST binding or _CSD coordinated idle implementation.
  (let ((count 0) (port nil))
    (labels ((visit (node)
               (let ((cst (aml-find-child node (aml-tag "_CST"))))
                 (when cst
                   (when (aml-find-child node (aml-tag "_CSD"))
                     (return-from common-c2-port nil))
                   (let ((address (cst-c2-port (aml-eval-node cst))))
                     (when (or (not address) (and port (/= port address)))
                       (return-from common-c2-port nil))
                     (incf count)
                     (setf port address))))
               (dolist (child (aml-node-children node))
                 (visit child))))
      (visit *acpi-aml-root*))
    (when (= count (count :online *cpus* :key #'x86-64-cpu-state)) port)))

(defun amd-idle-capable-p ()
  ;; CPUID clobbers EBX, so use the GC-deferring wrapper at runtime.
  (multiple-value-bind (max-leaf ebx ecx edx) (sys.int::cpuid 0)
    (and (= ebx #x68747541) (= edx #x69746E65) (= ecx #x444D4163)
         (>= max-leaf 6)
         (not (logbitp 31 (nth-value 2 (sys.int::cpuid 1))))
         ;; Always-running APIC timer and invariant timestamp counter.
         (logbitp 2 (nth-value 0 (sys.int::cpuid 6)))
         (>= (nth-value 0 (sys.int::cpuid #x80000000)) #x80000007)
         (logbitp 8 (nth-value 3 (sys.int::cpuid #x80000007))))))

(defun acpi-c2-configuration ()
  "Return the common C2 port and PM timer port, or NIL if unsupported."
  (with-snapshot-inhibited ()
    (when (and *acpi-aml-root* *acpi-aml-lock* (amd-idle-capable-p))
      (let* ((fadt (acpi-get-table 'acpi-fadt-table-p))
             (timer (and fadt (acpi-fadt-table-pm-tmr-blk fadt))))
        (when (and timer (<= #x100 timer #xFFFC) (= (acpi-fadt-table-pm-tmr-len fadt) 4))
          (with-mutex (*acpi-aml-lock*)
            (let ((port (common-c2-port)))
              (when (and port (not (<= timer port (+ timer 3))))
                (values port timer)))))))))

(defun enable-acpi-c2 ()
  "Use firmware C2 until reboot. Returns NIL without changing policy if unsupported."
  (with-snapshot-inhibited ()
    (multiple-value-bind (port timer) (acpi-c2-configuration)
      (when port
        ;; A write to IDLE-P cannot wake a SystemIO sleeper. Switch the
        ;; scheduler to directed wakeup IPIs before admitting any C2 waits.
        (safe-without-interrupts (port timer)
          (with-global-thread-lock ()
            (setf *mwait-supported-p* nil
                  *acpi-c2-timer* timer
                  *acpi-c2-port* port)))
        (broadcast-wakeup-ipi)
        t))))

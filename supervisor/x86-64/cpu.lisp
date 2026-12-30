(in-package :mezzano.supervisor)

(defconstant +msr-ia32-apic-base+ #x0000001B)
(defconstant +msr-ia32-efer+      #xC0000080)
(defconstant +msr-ia32-fs-base+   #xC0000100)
(defconstant +msr-ia32-gs-base+   #xC0000101)
(defconstant +msr-ia32-kernel-gs+ #xC0000102)
(defconstant +msr-ia32-pat+       #x00000277)
(defconstant +msr-ia32-tsc-deadline+ #x000006E0)

(sys.int::defglobal *n-up-cpus*)
(sys.int::defglobal *cpus*)
(sys.int::defglobal *bsp-cpu*)

(sys.int::defglobal *lapic-address*)
(sys.int::defglobal *lapic-x2apic-mode*)
(sys.int::defglobal *mwait-supported-p*)
(sys.int::defglobal *acpi-c2-port*)
(sys.int::defglobal *acpi-c2-timer*)

(defconstant +lapic-reg-id+ #x02)
(defconstant +lapic-reg-version+ #x03)
(defconstant +lapic-reg-task-priority+ #x08)
(defconstant +lapic-reg-arbitration-priority+ #x09)
(defconstant +lapic-reg-processor-priority+ #x0A)
(defconstant +lapic-reg-eoi+ #x0B)
(defconstant +lapic-reg-logical-destination+ #x0D)
(defconstant +lapic-reg-destination-format+ #x0E)
(defconstant +lapic-reg-spurious-interrupt-vector+ #x0F)
(defconstant +lapic-reg-in-service-0+ #x10)
(defconstant +lapic-reg-trigger-mode-0+ #x18)
(defconstant +lapic-reg-interrupt-request-0+ #x20)
(defconstant +lapic-reg-error-status+ #x28)
(defconstant +lapic-reg-interrupt-command-low+ #x30)
(defconstant +lapic-reg-interrupt-command-high+ #x31)
(defconstant +lapic-reg-lvt-timer+ #x32)
(defconstant +lapic-reg-lvt-thermal-sensor+ #x33)
(defconstant +lapic-reg-lvt-performance-monitoring-counters+ #x34)
(defconstant +lapic-reg-lvt-lint0+ #x35)
(defconstant +lapic-reg-lvt-lint1+ #x36)
(defconstant +lapic-reg-lvt-error+ #x37)
(defconstant +lapic-reg-timer-initial-count+ #x38)
(defconstant +lapic-reg-timer-current-count+ #x39)
(defconstant +lapic-reg-timer-divide-configuration+ #x3E)

;; Interrupt vectors for the local apic
(defconstant +lapic-vector-timer+ #xFD)
(defconstant +lapic-vector-err+ #xFE)
(defconstant +lapic-vector-svr+ #xFF) ; bits 0-3 hardwired to 1 on some CPUs

(defconstant +lapic-svr-enable+ #x100)
(defconstant +lapic-lvt-mask+ #x10000)
(defconstant +lapic-lvt-timer-tsc-deadline+ #x40000)

(defconstant +lapic-icr-delivery-pending+ #x1000)

(defconstant +ipi-type-fixed+ 0)
(defconstant +ipi-type-lowest-priority+ 1)
(defconstant +ipi-type-smi+ 2)
(defconstant +ipi-type-nmi+ 4)
(defconstant +ipi-type-init+ 5)
(defconstant +ipi-type-sipi+ 6)

;; x2APIC, TSC-Deadline & MONITOR/MWAIT constants.
(defconstant +cpuid-feature-monitor+ 3)
(defconstant +cpuid-feature-x2apic+ 21)
(defconstant +cpuid-feature-tsc-deadline+ 24)
(defconstant +cpuid-mwait-leaf+ 5)
(defconstant +cpuid-mwait-extensions+ 0) ; CPUID.05H ECX bit 0
(defconstant +cpuid-mwait-interrupt-break+ 1) ; CPUID.05H ECX bit 1
(defconstant +msr-ia32-apic-base-x2apic-enable+ #x400)
(defconstant +msr-ia32-apic-base-enable+ #x800)
(defconstant +x2apic-msr-base+ #x800)
(defconstant +x2apic-msr-icr+ #x830)
(defconstant +icr-level-assert+ #x4000)

;; Cold generator provided objects.
(sys.int::defglobal sys.int::*interrupt-service-routines*)

(sys.int::defglobal sys.int::*bsp-wired-stack*)
(sys.int::defglobal sys.int::*exception-stack*)
(sys.int::defglobal sys.int::*irq-stack*)
(sys.int::defglobal sys.int::*page-fault-stack*)

(defconstant +tss-ist-1+ 36)
(defconstant +tss-ist-2+ 44)
(defconstant +tss-ist-3+ 52)
(defconstant +tss-ist-4+ 60)
(defconstant +tss-ist-5+ 68)
(defconstant +tss-ist-6+ 76)
(defconstant +tss-ist-7+ 84)

(defconstant +tss-io-map-base+ 102)

(defconstant +ist-disabled+ 0)
(defconstant +ist-exception-stack+ 1)
(defconstant +ist-interrupt-stack+ 2)
(defconstant +ist-page-fault-stack+ 3)

(defconstant +tss-size+ 104)

(defstruct (x86-64-cpu
            (:area :wired)
            (:include cpu)
            :slot-locations)
  self
  ;; The IDT. 32 bit entries are used here to prevent bignums.
  (idt 0 :fixed-vector 1024 :type (unsigned-byte 32) :align 16)
  ;; The GDT.
  (gdt-null #x0000000000000000 :type (unsigned-byte 64))
  (gdt-cs-r0 #x00209A0000000000 :type (unsigned-byte 64))
  (gdt-tss-w0 #x0000000000000000 :type (unsigned-byte 32))
  (gdt-tss-w1 #x0000000000000000 :type (unsigned-byte 32))
  (gdt-tss-w2 #x0000000000000000 :type (unsigned-byte 32))
  (gdt-tss-w3 #x0000000000000000 :type (unsigned-byte 32))
  ;; The TSS.
  ;; The prefix pad field is to deal with the odd alignment of the TSS.
  (tss-prefix-pad 0 :type (unsigned-byte 32) :align 16)
  (tss-reserved-1 0 :type (unsigned-byte 32)) ; Actual start
  (tss-rsp0 0 :type (unsigned-byte 64))
  (tss-rsp1 0 :type (unsigned-byte 64))
  (tss-rsp2 0 :type (unsigned-byte 64))
  (tss-reserved-2 0 :type (unsigned-byte 64))
  (tss-ist 0 :fixed-vector 7 :type (unsigned-byte 64))
  (tss-reserved-3 0 :type (unsigned-byte 64))
  (tss-reserved-4 0 :type (unsigned-byte 16))
  (tss-io-map-base 104 :type (unsigned-byte 16)) ; Past the end of the TSS limit.
  state
  apic-id
  idle-thread
  wired-stack
  (wired-stack-pointer 0 :type (signed-byte 64))
  exception-stack
  irq-stack
  page-fault-stack
  lapic-timer-active
  page-fault-hook
  timer-queue
  preemption-deadline
  timer-wheel-deadline
  housekeeping-deadline
  profile-deadline)

(sys.int::defglobal *ap-trampoline-physical-address*)

(defconstant +wakeup-ipi-vector+ #x80
  "This interrupt is sent to idle CPUs when a thread becomes runnable.")

(defconstant +panic-ipi-vector+ #x81
  "Broadcast to all CPUs when a panic occurs.")

(defconstant +quiesce-ipi-vector+ #x82
  "Sent to CPUs to bring them to a quiescent state.")

(defconstant +tlb-shootdown-ipi-vector+ #x83
  "Sent to CPUs to prepare them for TLB shootdown.")

(defconstant +magic-button-ipi-vector+ #x84
  "Sent to CPUs when the magic debug button is pressed.")

;; Symmetric per-CPU tickless LAPIC timer state (reset unconditionally on boot).
(sys.int::defglobal *timer-wheel-enabled* nil)
(sys.int::defglobal *lapic-tsc-deadline-mode* nil)
(sys.int::defglobal *profile-owner-cpu* nil)
(sys.int::defglobal *bsp-timer-rearm-pending* nil)

(defun set-idt-entry (cpu idt-index
                      &key (offset 0) (segment #x0008)
                        (present t) (dpl 0) (ist nil)
                        (interrupt-gate-p t))
  "Set an IDT entry in the CPU info vector."
  ;; Be careful and avoid bignums.
  (setf (x86-64-cpu-idt cpu (+ (* idt-index 4) 0))
        (logior (ldb (byte 16 0) offset)
                (ash segment 16)))
  (setf (x86-64-cpu-idt cpu (+ (* idt-index 4) 1))
        (logior (or ist 0)
                (ash (if interrupt-gate-p #b1110 #b1111) 8)
                (ash dpl 13)
                (if present (ash 1 15) 0)
                (ash (ldb (byte 16 16) offset) 16)))
  (setf (x86-64-cpu-idt cpu (+ (* idt-index 4) 2))
        (ldb (byte 32 32) offset))
  (setf (x86-64-cpu-idt cpu (+ (* idt-index 4) 3))
        0)
  (values))

(defun lapic-reg (register)
  (if *lapic-x2apic-mode*
      (ldb (byte 32 0) (sys.int::msr (+ +x2apic-msr-base+ register)))
      (physical-memref-unsigned-byte-32 (+ *lapic-address* (ash register 4)))))

(defun (setf lapic-reg) (value register)
  (if *lapic-x2apic-mode*
      (setf (sys.int::msr (+ +x2apic-msr-base+ register))
            (logand value #xFFFFFFFF))
      (setf (physical-memref-unsigned-byte-32 (+ *lapic-address* (ash register 4))) value)))

(defun lapic-eoi ()
  "Issue an EOI to the Local APIC."
  (setf (lapic-reg +lapic-reg-eoi+) 0))

(sys.int::define-lap-function %read-x2apic-icr (())
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:mov32 :ecx #.+x2apic-msr-icr+)
  (sys.lap-x86:rdmsr)
  (sys.lap-x86:shl64 :rdx #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :r8 :rdx)
  (sys.lap-x86:shl64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :r9 :rax)
  (sys.lap-x86:mov32 :ecx #.(ash 2 #.sys.int::+n-fixnum-bits+))
  (sys.lap-x86:ret))

(sys.int::define-lap-function %write-x2apic-icr ((target command))
  (:gc :no-frame :layout #*0)
  ;; Keep the full 32-bit destination in EDX; constructing the 64-bit ICR
  ;; as a Lisp integer can allocate a bignum with interrupts disabled.
  ;; Intel SDM vol. 3A 12.12.3: MFENCE; LFENCE orders prior stores before x2APIC ICR WRMSR.
  (sys.lap-x86:mfence)
  (sys.lap-x86:lfence)
  (sys.lap-x86:mov64 :rdx :r8)
  (sys.lap-x86:shr64 :rdx #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :rax :r9)
  (sys.lap-x86:shr64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov32 :ecx #.+x2apic-msr-icr+)
  (sys.lap-x86:wrmsr)
  (sys.lap-x86:mov64 :r8 :r14)
  (sys.lap-x86:xor32 :ecx :ecx)
  (sys.lap-x86:ret))

(defun send-ipi (target type vector)
  (safe-without-interrupts (target type vector)
    (let ((command (logior +icr-level-assert+ (ash type 8) vector)))
      (cond (*lapic-x2apic-mode*
             (%write-x2apic-icr target command))
            (t
             ;; Wait for the previous send to complete.
             (loop while (logtest +lapic-icr-delivery-pending+
                                  (lapic-reg +lapic-reg-interrupt-command-low+))
                   do (sys.int::cpu-relax))
             (setf (lapic-reg +lapic-reg-interrupt-command-high+) (ash target 24))
             (setf (lapic-reg +lapic-reg-interrupt-command-low+) command))))))

(defun broadcast-ipi (type vector &optional including-self)
  ;; BROADCAST-IPI can be called very early due to thread wakeups, before
  ;; the lapic is mapped by INITIALIZE-CPU.
  (when (and (boundp '*lapic-address*)
             *lapic-address*)
    ;; Disable interrupts to prevent cross-cpu migration from
    ;; fouling up behaviour of INCLUDING-SELF.
    (safe-without-interrupts (type vector including-self)
      (dolist (cpu *cpus*)
        (when (and (eql (x86-64-cpu-state cpu) :online)
                   (or including-self
                       (not (eql cpu (local-cpu)))))
          (send-ipi (x86-64-cpu-apic-id cpu) type vector))))))

(defun wake-idle-cpu (cpu)
  "Wake CPU after clearing its IDLE-P flag.
MWAIT CPUs are woken by the store to IDLE-P; others need an IPI."
  (unless *mwait-supported-p*
    (send-ipi (x86-64-cpu-apic-id cpu) +ipi-type-fixed+ +wakeup-ipi-vector+)))

(defun broadcast-wakeup-ipi ()
  (cond (*mwait-supported-p*
         ;; Idle MWAIT CPUs are woken by clearing IDLE-P; busy CPUs still
         ;; need an IPI so wakeup-ipi-handler can preempt them.
         (when (and (boundp '*lapic-address*) *lapic-address*)
           (safe-without-interrupts ()
             (let ((self (local-cpu)))
               (dolist (cpu *cpus*)
                 (when (eql (x86-64-cpu-state cpu) :online)
                   (cond ((cpu-idle-p cpu)
                          (setf (cpu-idle-p cpu) nil))
                         ((not (eql cpu self))
                          (send-ipi (x86-64-cpu-apic-id cpu) +ipi-type-fixed+ +wakeup-ipi-vector+)))))))))
        (t
         (broadcast-ipi +ipi-type-fixed+ +wakeup-ipi-vector+))))

(sys.int::define-lap-function %cpu-monitor-mwait ((cpu expected))
  "Wait for CPU's IDLE-P slot to change from EXPECTED, using MONITOR/MWAIT.
Must be called with interrupts disabled; returns on a store to the slot or
a pending interrupt."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:lea64 :rax (:object-location :r8 #.+x86-64-cpu-idle-p+))
  (sys.lap-x86:xor32 :ecx :ecx)
  (sys.lap-x86:xor32 :edx :edx)
  (sys.lap-x86:monitor)
  (sys.lap-x86:cmp64 (:rax) :r9)
  (sys.lap-x86:jne DONE)
  (sys.lap-x86:xor32 :eax :eax)
  (sys.lap-x86:mov32 :ecx 1)
  (sys.lap-x86:mwait)
  DONE
  (sys.lap-x86:mov64 :r8 :r14)
  (sys.lap-x86:xor32 :ecx :ecx)
  (sys.lap-x86:ret))

(defun cpu-idle-wait ()
  "Wait for a wakeup with interrupts disabled; returns with them disabled."
  (cond (*acpi-c2-port*
         ;; Enter with interrupts masked. A pending interrupt wakes C2.
         ;; HLT is a fallback if the register read returns without sleeping.
         (when (cpu-idle-p (local-cpu))
           (sys.int::io-port/8 *acpi-c2-port*)
           (sys.int::io-port/32 *acpi-c2-timer*))
         (%wait-for-interrupt))
        (*mwait-supported-p*
         (%cpu-monitor-mwait (local-cpu) t)
         ;; Let any interrupt that broke MWAIT run before disabling again.
         ;; CPU-RELAX gives STI's interrupt shadow an instruction boundary.
         (%enable-interrupts)
         (sys.int::cpu-relax))
        (t
         (%wait-for-interrupt)))
  (%disable-interrupts))

(defun wakeup-ipi-handler (interrupt-frame info)
  (declare (ignore info))
  (lapic-eoi)
  (when (and (eql (local-cpu) *bsp-cpu*)
             (eql (sys.int::cas (sys.int::symbol-global-value '*bsp-timer-rearm-pending*)
                                t nil)
                  t))
    (platform-rearm-local-timer-wheel))
  (maybe-preempt-via-interrupt interrupt-frame))

(defun broadcast-panic-ipi ()
  (broadcast-ipi +ipi-type-fixed+ +panic-ipi-vector+))

(defun panic-ipi-handler (interrupt-frame info)
  (declare (ignore interrupt-frame info))
  (lapic-eoi)
  (loop (%arch-panic-stop)))

(sys.int::defglobal *non-quiescent-cpus-remaining*)
(declaim (type fixnum *non-quiescent-cpus-remaining*))

;; FIXME: quiesce-cpus-for-world-stop needs to prevent migration across CPUs.
(defun quiesce-cpus-for-world-stop ()
  "Bring all CPUs to a consistent state to stop the world.
Protected by the world stop lock."
  (setf (sys.int::atomic *non-quiescent-cpus-remaining*) (1- *n-up-cpus*))
  (broadcast-ipi +ipi-type-fixed+ +quiesce-ipi-vector+)
  (loop
     (when (eql (sys.int::atomic *non-quiescent-cpus-remaining*) 0)
       (return))
     (sys.int::cpu-relax)))

;; Save the current thread's state and switch to the CPU's idle thread.
(defun quiesce-ipi-handler (interrupt-frame info)
  (declare (ignore info))
  (lapic-eoi)
  (let* ((current (current-thread))
         (idle (local-cpu-idle-thread))
         (was-active (not (eql current idle))))
    (when was-active
      (acquire-global-thread-lock)
      ;; Return this thread to the run queue.
      (setf (thread-state current) :runnable)
      (push-run-queue current)
      (preemption-timer-reset nil)
      ;; Save thread state.
      (save-fpu-state current)
      (save-interrupted-state current interrupt-frame)
      ;; Partially switch to the idle thread.
      (setf (thread-state idle) :active)
      (setf (cpu-idle-p (local-cpu)) t)
      (setf (sys.int::msr +msr-ia32-gs-base+) (sys.int::lisp-object-address idle)))
    ;; Have now reached a quiescent state.
    (sys.int::atomic-decf *non-quiescent-cpus-remaining*)
    (when was-active
      ;; Finally, return to the idle thread.
      (%%switch-to-thread-common idle
                                 idle))))

(sys.int::defglobal *debug-magic-button-owner* nil)
(sys.int::defglobal *debug-magic-button-hold-variable*)
(sys.int::defglobal *debug-magic-button-ready-variable*)
(declaim (type fixnum *debug-magic-button-ready-variable*))

(defun stop-other-cpus-for-debug-magic-button ()
  (let ((self (local-cpu)))
    ;; Serialize concurrent callers across CPUs (e.g. profiler + input IRQ);
    ;; losers service any active hold barrier so two CPUs can never deadlock.
    (loop
       (when (eql (sys.int::cas (sys.int::symbol-global-value '*debug-magic-button-owner*)
                                nil self)
                  nil)
         (return))
       (magic-button-poll-without-frame)
       (sys.int::cpu-relax)))
  (setf (sys.int::atomic *debug-magic-button-ready-variable*) (1- *n-up-cpus*)
        (sys.int::atomic *debug-magic-button-hold-variable*) t)
  (broadcast-ipi +ipi-type-fixed+ +magic-button-ipi-vector+)
  ;; Wait for other CPUs to arrive, this ensures the thread state is actually
  ;; consistent.
  (loop until (eql (sys.int::atomic *debug-magic-button-ready-variable*) 0)
        do (sys.int::cpu-relax)))

(defun resume-other-cpus-for-debug-magic-button ()
  (setf (sys.int::atomic *debug-magic-button-ready-variable*) (1- *n-up-cpus*)
        (sys.int::atomic *debug-magic-button-hold-variable*) nil)
  ;; Wait for other CPUs to leave, this ensures they've all seen
  ;; the hold variable going to NIL.
  (loop until (eql (sys.int::atomic *debug-magic-button-ready-variable*) 0)
        do (sys.int::cpu-relax))
  (setf (sys.int::atomic *debug-magic-button-owner*) nil))

(defun magic-button-ipi-handler (interrupt-frame info)
  (declare (ignore info))
  (magic-button-ipi-handler-1 interrupt-frame)
  (lapic-eoi))

(defun magic-button-ipi-handler-1 (interrupt-frame)
  (when (not (sys.int::atomic *debug-magic-button-hold-variable*))
    ;; Can happen due to double-entry from the TLB path.
    (return-from magic-button-ipi-handler-1))
  ;; Save the current thread state so it looks approximately correct.
  (let ((current (current-thread)))
    (save-fpu-state current)
    (save-interrupted-state current interrupt-frame))
  (sys.int::atomic-decf *debug-magic-button-ready-variable*)
  (loop while (sys.int::atomic *debug-magic-button-hold-variable*))
  (sys.int::atomic-decf *debug-magic-button-ready-variable*))

(defun magic-button-poll-without-frame ()
  (when (sys.int::atomic *debug-magic-button-hold-variable*)
    (sys.int::atomic-decf *debug-magic-button-ready-variable*)
    (loop while (sys.int::atomic *debug-magic-button-hold-variable*)
          do (sys.int::cpu-relax))
    (sys.int::atomic-decf *debug-magic-button-ready-variable*)))

(sys.int::defglobal *tlb-shootdown-in-progress* nil)
(sys.int::defglobal *tlb-shootdown-irq-state* nil)
(sys.int::defglobal *busy-tlb-shootdown-cpus*)
(declaim (type fixnum *busy-tlb-shootdown-cpus*))
(sys.int::defglobal *tlb-shootdown-base* 0)
(sys.int::defglobal *tlb-shootdown-pages* 0)
(declaim (type fixnum *tlb-shootdown-pages*))

(defconstant +tlb-shootdown-batch-size+ 64)

(defun check-tlb-shootdown-not-in-progress ()
  (ensure (not (sys.int::atomic *tlb-shootdown-in-progress*))
          "TLB shootdown in progress!"))

(defun wait-for-tlb-shootdown-cpus ()
  (loop
     (when (eql (sys.int::atomic *busy-tlb-shootdown-cpus*) 0)
       (return))
     (magic-button-poll-without-frame)
     (sys.int::cpu-relax)))

(defun begin-tlb-shootdown ()
  "Bring all CPUs to state ready for TLB shootdown.
TLB shootdown must be protected by the VM lock."
  (ensure (rw-lock-write-held-p *vm-lock*) "VM lock not held when doing TLB shootdown!")
  (ensure (not (sys.int::atomic *tlb-shootdown-in-progress*))
          "TLB shootdown already in progress!")
  ;; Disable local IRQs across the shootdown so this CPU cannot migrate or take
  ;; a quiesce IPI while holding remote peers in the shootdown IPI handler.
  (ensure-on-wired-stack)
  (let ((irq-state (sys.int::%save-irq-state)))
    (%disable-interrupts)
    (setf *tlb-shootdown-irq-state* irq-state
          *tlb-shootdown-base* 0
          *tlb-shootdown-pages* 0
          (sys.int::atomic *tlb-shootdown-in-progress*) t
          (sys.int::atomic *busy-tlb-shootdown-cpus*) (1- *n-up-cpus*))
    (broadcast-ipi +ipi-type-fixed+ +tlb-shootdown-ipi-vector+)
    (wait-for-tlb-shootdown-cpus)))

(defun tlb-shootdown-range (base length)
  (ensure (sys.int::atomic *tlb-shootdown-in-progress*))
  (ensure (>= length 0))
  (when (plusp length)
    (let* ((start (align-down base #x1000))
           (end (align-up (+ base length) #x1000))
           (pages (ash (- end start) -12)))
      (cond ((<= pages +tlb-shootdown-batch-size+)
             (cond ((eql *tlb-shootdown-pages* 0)
                    (setf *tlb-shootdown-base* start
                          *tlb-shootdown-pages* pages))
                   (t
                    (setf *tlb-shootdown-pages* -1)))
             (dotimes (i pages)
               (flush-tlb-single (+ start (* i #x1000)))))
            (t
             (setf *tlb-shootdown-pages* -1)
             (flush-tlb))))))

(defun tlb-shootdown-single (address)
  (tlb-shootdown-range (align-down address #x1000) #x1000))

(defun tlb-shootdown-all ()
  (ensure (sys.int::atomic *tlb-shootdown-in-progress*))
  (setf *tlb-shootdown-pages* -1)
  (flush-tlb))

(defun finish-tlb-shootdown ()
  (ensure (sys.int::atomic *tlb-shootdown-in-progress*))
  (setf (sys.int::atomic *busy-tlb-shootdown-cpus*) (1- *n-up-cpus*)
        (sys.int::atomic *tlb-shootdown-in-progress*) nil)
  ;; Wait for CPUs to leave the handler.
  (wait-for-tlb-shootdown-cpus)
  (let ((irq-state *tlb-shootdown-irq-state*))
    (setf *tlb-shootdown-irq-state* nil)
    (sys.int::%restore-irq-state irq-state)))

(defun tlb-shootdown-ipi-handler (interrupt-frame info)
  (declare (ignore info))
  (lapic-eoi)
  (sys.int::atomic-decf *busy-tlb-shootdown-cpus*)
  (loop
     (when (not (sys.int::atomic *tlb-shootdown-in-progress*))
       (return))
     ;; FIXME: hack... maybe this should sit with interrupts enabled?
     (when (sys.int::atomic *debug-magic-button-hold-variable*)
       (magic-button-ipi-handler-1 interrupt-frame))
     (sys.int::cpu-relax))
  (let ((pages *tlb-shootdown-pages*)
        (base *tlb-shootdown-base*))
    (cond ((minusp pages)
           (flush-tlb))
          ((plusp pages)
           (dotimes (i pages)
             (flush-tlb-single (+ base (* i #x1000)))))))
  (sys.int::atomic-decf *busy-tlb-shootdown-cpus*))

(sys.int::define-lap-function local-cpu (())
  "Return the address of the local CPU's info vector."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:fs)
  (sys.lap-x86:mov64 :r8 (:object-location nil #.+x86-64-cpu-self+))
  (sys.lap-x86:mov32 :ecx #.(ash 1 sys.int::+n-fixnum-bits+))
  (sys.lap-x86:ret))

(defun local-cpu-idle-thread ()
  "Return the idle thread associated with the local CPU."
  (x86-64-cpu-idle-thread (local-cpu)))

(defun local-cpu-page-fault-hook ()
  (x86-64-cpu-page-fault-hook (local-cpu)))

(defun (setf local-cpu-page-fault-hook) (value)
  (setf (x86-64-cpu-page-fault-hook (local-cpu)) value))

(sys.int::define-lap-function %lgdt ((length address))
  "Load a new GDT."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:sub64 :rsp 16)
  (:gc :no-frame :layout #*000)
  (sys.lap-x86:mov64 :rax :r8) ; length
  (sys.lap-x86:sar64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 (:rsp) :rax)
  (sys.lap-x86:mov64 :rax :r9) ; poiner
  (sys.lap-x86:sar64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 (:rsp 2) :rax)
  (sys.lap-x86:lgdt (:rsp))
  (sys.lap-x86:add64 :rsp 16)
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:ret))

(sys.int::define-lap-function %lidt ((length address))
  "Load a new IDT."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:sub64 :rsp 16)
  (:gc :no-frame :layout #*000)
  (sys.lap-x86:mov64 :rax :r8) ; length
  (sys.lap-x86:sar64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 (:rsp) :rax)
  (sys.lap-x86:mov64 :rax :r9) ; poiner
  (sys.lap-x86:sar64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 (:rsp 2) :rax)
  (sys.lap-x86:lidt (:rsp))
  (sys.lap-x86:add64 :rsp 16)
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:ret))

(sys.int::define-lap-function %ltr ((selector))
  "Load the task register."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:mov64 :rax :r8) ; selector
  (sys.lap-x86:sar64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:ltr :ax)
  (sys.lap-x86:ret))

(sys.int::define-lap-function %load-cs ((selector))
  "Load CS."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:mov64 :rax :r8) ; selector
  (sys.lap-x86:sar64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:push :rax)
  (sys.lap-x86:lea64 :rax (:rip next))
  (sys.lap-x86:push :rax)
  (sys.lap-x86:retf)
  next
  (sys.lap-x86:ret))

(sys.int::define-lap-function %wbinvd (())
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:wbinvd)
  (sys.lap-x86:ret))

(defun isr-thunk-address (vector)
  (+ (sys.int::%object-ref-signed-byte-64
      #'sys.int::%%interrupt-service-routines
      sys.int::+function-entry-point+)
     (svref sys.int::*interrupt-service-routines* vector)))

(defun populate-idt (vector)
  (dotimes (i 256)
    (cond ((svref sys.int::*interrupt-service-routines* i)
           (set-idt-entry vector i
                          :offset (isr-thunk-address i)
                          ;; Take CPU interrupts on the exception stack
                          ;; and IRQs on the interrupt stack.
                          :ist (cond ((eql i 14)
                                      +ist-page-fault-stack+)
                                     ((< i 32)
                                      +ist-exception-stack+)
                                     (t
                                      +ist-interrupt-stack+))))
          (t
           (set-idt-entry vector i :present nil)))))

(defun populate-gdt (cpu)
  (let* ((addr (- (sys.int::lisp-object-address cpu)
                  sys.int::+tag-object+))
         (tss-base (+ addr 8 (mezzano.runtime::location-offset +x86-64-cpu-tss-reserved-1+))))
    ;; GDT.
    (setf (x86-64-cpu-gdt-null cpu) 0 ; NULL seg.
          (x86-64-cpu-gdt-cs-r0 cpu) #x00209A0000000000 ; Kernel CS64
          ;; TSS low.
          ;; Does not fit in a fixnum when treated as a 64-bit value, depending on where the info page
          ;; was allocated. Use 32-bit accesses to work around.
          (x86-64-cpu-gdt-tss-w0 cpu) (logior (ldb (byte 16 0) +tss-size+)
                                              (ash (ldb (byte 16 0) tss-base) 16))
          (x86-64-cpu-gdt-tss-w1 cpu) (logior (ldb (byte 8 16) tss-base)
                                              (ash #x89 8)
                                              (ash (ldb (byte 4 16) +tss-size+) 16)
                                              (ash (ldb (byte 8 24) tss-base) 24))
          ;; TSS high.
          (x86-64-cpu-gdt-tss-w2 cpu) (ldb (byte 32 32) tss-base)
          (x86-64-cpu-gdt-tss-w3 cpu) 0)))

(defun populate-tss (cpu exception-stack-pointer irq-stack-pointer page-fault-stack-pointer)
  ;; TSS.
  ;; IST1.
  (setf (x86-64-cpu-tss-ist cpu (1- +ist-exception-stack+)) exception-stack-pointer)
  ;; IST2.
  (setf (x86-64-cpu-tss-ist cpu (1- +ist-interrupt-stack+)) irq-stack-pointer)
  ;; IST3.
  (setf (x86-64-cpu-tss-ist cpu (1- +ist-page-fault-stack+)) page-fault-stack-pointer)
  ;; I/O Map Base Address, follows TSS body.
  (setf (x86-64-cpu-tss-io-map-base cpu) +tss-size+))

(defun populate-cpu-info (cpu wired-stack-pointer exception-stack-pointer irq-stack-pointer page-fault-stack-pointer idle-thread)
  (populate-idt cpu)
  (populate-gdt cpu)
  (populate-tss cpu exception-stack-pointer irq-stack-pointer page-fault-stack-pointer)
  ;; Other stuff.
  (setf (x86-64-cpu-self cpu) cpu)
  (setf (x86-64-cpu-wired-stack-pointer cpu) wired-stack-pointer)
  (setf (x86-64-cpu-idle-thread cpu) idle-thread))

(defconstant +pat-encoding-uncached+        #x00)
(defconstant +pat-encoding-write-combining+ #x01)
(defconstant +pat-encoding-write-through+   #x04)
(defconstant +pat-encoding-write-back+      #x06)
(defconstant +pat-encoding-uncached-minus+  #x07)

;;; PAT slot index is (PAT << 2) | (PCD << 1) | PWT, matching the PTE bits.
;;; Slot 2 is UC (not UC-) so PCD alone means uncached; slot 4 is WC.
;;; See X86-64/MEMATTR-PTE-BITS.
(defconstant +x86-64-pat-slot-encodings+
  ;; Slot 0..7: WB, WT, UC, UC-, WC, WT, UC, UC-
  (if (boundp '+x86-64-pat-slot-encodings+)
      (symbol-value '+x86-64-pat-slot-encodings+)
      '(#x06 #x04 #x00 #x07 #x01 #x04 #x00 #x07)))

(defun x86-64-pat-msr-value ()
  ;; Expected value: #x0700040107000406.
  (let ((value 0)
        (slot 0))
    (dolist (encoding +x86-64-pat-slot-encodings+ value)
      (setf value (logior value (ash encoding (* slot 8))))
      (incf slot))))

(defun memattr-initialize-cpu ()
  "Program this CPU's memory attribute state.
Must run before any non-write-back mapping is installed."
  (setf (sys.int::msr +msr-ia32-pat+) (x86-64-pat-msr-value))
  (values))

(defun memattr-table ()
  "Return the PAT MSR contents as an alist of (slot . encoding) pairs."
  (let ((value (sys.int::msr +msr-ia32-pat+)))
    (loop for slot below 8
          collect (cons slot (ldb (byte 8 (* slot 8)) value)))))

(defun initialize-mwait ()
  ;; Never inherit I/O ports from the machine that wrote the snapshot.
  (setf *acpi-c2-port* nil *acpi-c2-timer* nil)
  (setf *mwait-supported-p*
        (and (>= (nth-value 0 (sys.int::%cpuid 0 0)) +cpuid-mwait-leaf+)
             (logbitp +cpuid-feature-monitor+
                      (nth-value 2 (sys.int::%cpuid 1 0)))
             ;; Line sizes are ignored; IDLE-P is padded for 64-byte lines.
             (let ((flags (nth-value 2 (sys.int::%cpuid +cpuid-mwait-leaf+ 0))))
               (and (logbitp +cpuid-mwait-extensions+ flags)
                    (logbitp +cpuid-mwait-interrupt-break+ flags))))))

(defun initialize-boot-cpu ()
  "Generate GDT, IDT and TSS for the boot CPU."
  (setf *cpus* '()
        *n-up-cpus* 1)
  (memattr-initialize-cpu)
  (initialize-mwait)
  (setf (sys.int::atomic *debug-magic-button-owner*) nil
        (sys.int::atomic *debug-magic-button-hold-variable*) nil)
  (setf (sys.int::atomic *tlb-shootdown-in-progress*) nil
        *tlb-shootdown-irq-state* nil)
  (populate-cpu-info *bsp-cpu*
                     (+ (car sys.int::*bsp-wired-stack*) (cdr sys.int::*bsp-wired-stack*))
                     (+ (car sys.int::*exception-stack*) (cdr sys.int::*exception-stack*))
                     (+ (car sys.int::*irq-stack*) (cdr sys.int::*irq-stack*))
                     (+ (car sys.int::*page-fault-stack*) (cdr sys.int::*page-fault-stack*))
                     sys.int::*bsp-idle-thread*)
  (setf (x86-64-cpu-state *bsp-cpu*) :online)
  (setf (cpu-idle-p *bsp-cpu*) nil)
  (initialize-platform-time-early)
  ;; Load various bits.
  (setf (sys.int::msr +msr-ia32-fs-base+)
        (sys.int::lisp-object-address *bsp-cpu*))
  (load-cpu-bits *bsp-cpu*))

(sys.int::defglobal *initial-pml4*)

(defconstant +ap-bootstrap-ap-entry-point-offset+ #x200)
(defconstant +ap-bootstrap-initial-pml4-offset+ #x208)
(defconstant +ap-bootstrap-real-pml4-offset+ #x210)
(defconstant +ap-bootstrap-cpu-vector-offset+ #x218)

;; This function gets copied to *AP-TRAMPOLINE-PHYSICAL-ADDRESS* and is used to boot the APs.
;; It needs the FREF for %%AP-ENTRY-POINT at base + #x200, the initial PML4 at +#x208,
;; the true PML4 at +#x210, and the CPU info pointer at +#x218.
(sys.int::define-lap-function %%ap-bootstrap ()
  ;; APs start in real mode, with RIP = 0, CS = bootstrap-vector,
  ;; and all other selectors = 0.
  ;; This code is position-independent.
  ;; Watch out - The assembler doesn't encode 16-bit effective addresses
  ;; properly. Liberal use of address-size-override and 32-bit addressing
  ;; modes are required in 16-bit code.
  (sys.lap-x86:!code16)
  (sys.lap-x86:wbinvd)
  ;; Unify segments.
  ;; All memory access must be relative to CS until in 64-bit mode.
  (sys.lap-x86:movseg :bx :cs)
  (sys.lap-x86:movseg :ds :bx)
  (sys.lap-x86:movseg :ss :bx)
  ;; Load the temporary stack pointer.
  (sys.lap-x86:mov16 :sp temporary-stack-top)
  ;; Convert segment to linear address.
  (sys.lap-x86:movzx16 :ebx :bx)
  (sys.lap-x86:shl32 :ebx 4)
  ;; Update the GDTR pointer.
  (sys.lap-x86:lea32 :eax (:ebx temporary-gdt))
  (sys.lap-x86:address-size-override)
  (sys.lap-x86:mov32 (gdtr-pointer) :eax)
  ;; Load the temporary GDT, and a null IDT.
  (sys.lap-x86:address-size-override)
  (sys.lap-x86:lgdt (gdtr))
  (sys.lap-x86:address-size-override)
  (sys.lap-x86:lidt (idtr))
  ;; Enable CR0.PE, protected mode.
  (sys.lap-x86:movcr :edx :cr0)
  (sys.lap-x86:or32 :edx 1)
  (sys.lap-x86:movcr :cr0 :edx)
  ;; Push the 32-bit CS segment.
  ;; Need to push 32 bits on the stack.
  ;; The assembler has no way to represent a 32-bit immediate push in 16-bit mode,
  ;; so use two 16-bit pushes.
  (sys.lap-x86:push 0)
  (sys.lap-x86:push #x10)
  ;; Push the linear address of PROT-MODE.
  (sys.lap-x86:lea32 :eax (:ebx prot-mode))
  ;; 32-bit override to push eax.
  (sys.lap-x86:operand-size-override)
  (sys.lap-x86:push :ax)
  ;; 32-bit far return to jump to the 32-bit code.
  (sys.lap-x86:operand-size-override)
  (sys.lap-x86:retf)
  prot-mode
  ;; Code here is running in 32-bit protected mode with flat segments.
  ;; EBX contains the base address of this code, and data accesses
  ;; should be relative to it.
  (sys.lap-x86:!code32)
  ;; Load the 32-bit data segment.
  (sys.lap-x86:mov32 :eax #x18)
  (sys.lap-x86:movseg :ds :ax)
  (sys.lap-x86:movseg :es :ax)
  (sys.lap-x86:movseg :ss :ax)
  ;; Load the temporary stack pointer again.
  ;; This time it's a 32-bit linear address relative to 0, not relative to the load base.
  (sys.lap-x86:lea32 :esp (:ebx temporary-stack-top))
  ;; Enable PAE, PGE, and SSE.
  (sys.lap-x86:movcr :eax :cr4)
  (sys.lap-x86:or32 :eax #.(logior (ash 1 5) ; PAE
                                   (ash 1 7) ; PGE
                                   (ash 1 9) ; OSFXSR
                                   (ash 1 10))) ; OSXMMEXCPT
  (sys.lap-x86:movcr :cr4 :eax)
  ;; Load the initial PML4.
  (sys.lap-x86:mov32 :eax (:ebx #.+ap-bootstrap-initial-pml4-offset+))
  (sys.lap-x86:movcr :cr3 :eax)
  ;; Set EFER.LME, long mode enable.
  (sys.lap-x86:mov32 :ecx #.+msr-ia32-efer+) ; EFER
  (sys.lap-x86:rdmsr)
  (sys.lap-x86:or32 :eax #.(ash 1 8)) ; LME
  (sys.lap-x86:wrmsr)
  ;; Enable CR0.PG to activate compatibility/long mode.
  ;; Enable a bunch of other stuff as well.
  (sys.lap-x86:movcr :eax :cr0)
  (sys.lap-x86:or32 :eax #.(logior (ash 1 31) ; PG
                                   (ash 1 1) ; MP
                                   (ash 1 5) ; NE
                                   (ash 1 16))) ; WP
  ;; Clear CD/NW. VirtualBox, KVM, and Bochs start CPUs with them set.
  (sys.lap-x86:and32 :eax #.(lognot #x60000000))
  (sys.lap-x86:movcr :cr0 :eax)
  ;; Clear EFLAGS.
  (sys.lap-x86:push 0)
  (sys.lap-x86:popf)
  ;; Push the temporary 64-bit code segment.
  (sys.lap-x86:push #x08)
  ;; And the address of LONG-MODE-64.
  (sys.lap-x86:lea32 :eax (:ebx long-mode-64))
  (sys.lap-x86:push :eax)
  ;; Return to 64-bit long mode.
  (sys.lap-x86:retf)
  long-mode-64
  (sys.lap-x86:!code64)
  ;; Load the null segment into the data segments.
  (sys.lap-x86:xor32 :eax :eax)
  (sys.lap-x86:movseg :ds :ax)
  (sys.lap-x86:movseg :es :ax)
  (sys.lap-x86:movseg :fs :ax)
  (sys.lap-x86:movseg :gs :ax)
  (sys.lap-x86:movseg :ss :ax)
  ;; Load FS.base with the CPU info.
  (sys.lap-x86:mov64 :rax (:rbx #.+ap-bootstrap-cpu-vector-offset+))
  (sys.lap-x86:mov64 :rdx :rax)
  (sys.lap-x86:shr64 :rdx 32)
  (sys.lap-x86:mov32 :ecx #.+msr-ia32-fs-base+)
  (sys.lap-x86:wrmsr)
  ;; This code is currently running identity-mapped, and
  ;; needs to move over to the real PML4.
  ;; The initial PML4 has an identity mapping for this page
  ;; and a mapping for this page in the physical map, which
  ;; is shared with the real PML4.
  ;; Jump there, then switch to the real PML4.
  ;; Update RBX so it points into the pmap.
  (sys.lap-x86:mov64 :rax #.+physical-map-base+)
  (sys.lap-x86:mov32 :ebx :ebx) ; Clear high bits of RBX, just in case.
  (sys.lap-x86:add64 :rbx :rax) ; RBX now relative to the pmap.
  ;; Get the address of JUMP-TO-PMAP in the physical map.
  (sys.lap-x86:lea64 :rax (:rbx jump-to-pmap))
  ;; Jump.
  (sys.lap-x86:jmp :rax)
  jump-to-pmap
  ;; Now safe to switch.
  (sys.lap-x86:mov64 :rax (:rbx #.+ap-bootstrap-real-pml4-offset+))
  (sys.lap-x86:movcr :cr3 :rax)
  ;; Load RSP with the wired stack.
  (sys.lap-x86:fs)
  (sys.lap-x86:mov64 :rsp (:object-location nil #.+x86-64-cpu-wired-stack-pointer+))
  ;; And finally, call %%AP-ENTRY-POINT.
  (sys.lap-x86:mov64 :rax (:rbx #.+ap-bootstrap-ap-entry-point-offset+))
  ;; Fake return address
  (sys.lap-x86:push 0)
  ;; Clear FP.
  (sys.lap-x86:xor32 :ebp :ebp)
  ;; No arguments
  (sys.lap-x86:xor32 :ecx :ecx)
  ;; Initialize the nil register.
  (sys.lap-x86:mov64 :r14 nil)
  (sys.lap-x86:lea64 :rax (:object :rax #.sys.int::+fref-code+))
  (sys.lap-x86:jmp :rax)
  (:align 16)
  gdtr
  (:d16/le (- temporary-gdt-end temporary-gdt 1)) ; Length
  gdtr-pointer
  (:d32/le 0) ; Pointer
  idtr
  (:d16/le 0)
  (:d32/le 0)
  (:align 16)
  temporary-gdt
  (:d64/le 0)
  (:d64/le #x00209A0000000000)
  (:d64/le #x00CF9A000000FFFF)
  (:d64/le #x00CF92000000FFFF)
  temporary-gdt-end
  (:align 16)
  temporary-stack
  (:d32/le 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)
  temporary-stack-top)

;; This code is called by %%AP-BOOTSTRAP after it has booted the AP and
;; done minimal configuration on it.
;; The state it gets:
;; 64-bit CS, exact value undefined.
;; DS/ES/FS/GS/SS loaded with 0.
;; FS.base set to the CPU info vector.
;; RSP set to the CPU's wired stack.
;; Other GPRs, x87, SSE, etc state undefined.
;; CR0 configured to enable native FPU exception handling.
;; CR4 configured to enable SSE.
(defun %%ap-entry-point ()
  ;; CPU vector has been configured for us, just load the required bits.
  (memattr-initialize-cpu)
  (load-cpu-bits (local-cpu))
  ;; Enable x2APIC on APs if the BSP enabled it.
  (when *lapic-x2apic-mode*
    (enable-x2apic))
  (lapic-setup)
  ;; Signal that this CPU has booted successfully.
  (let ((old (sys.int::cas (x86-64-cpu-state (local-cpu)) :offline :online)))
    (when (not (eql old :offline))
      ;; The system decided that this CPU failed to come up for some reason.
      (loop
         (sys.int::%hlt))))
  ;; Perform the initial thread switch to the idle thread.
  (let ((idle-thread (local-cpu-idle-thread)))
    (setf (sys.int::msr +msr-ia32-gs-base+) (sys.int::lisp-object-address idle-thread))
    (increment-n-running-cpus)
    (acquire-global-thread-lock)
    (%%switch-to-thread-common idle-thread idle-thread)))

(defun generate-initial-pml4 ()
  ;; Generate the initial page tables used to bring APs up.
  ;; The PML4 must be 32-bit, as it is impossible to load CR3 with a 64-bit value in 32-bit mode.
  (let ((pml4 (* (allocate-physical-pages 1 :mandatory-p "AP initial PML4" :32-bit-only t) +4k-page-size+))
        (pml3 (* (allocate-physical-pages 1 :mandatory-p "AP initial PML3") +4k-page-size+))
        (pml2 (* (allocate-physical-pages 1 :mandatory-p "AP initial PML2") +4k-page-size+)))
    (zeroize-physical-page pml4)
    (zeroize-physical-page pml3)
    (zeroize-physical-page pml2)
    ;; Identity map the first 2MB.
    (setf (physical-memref-unsigned-byte-64 pml4 0) (logior pml3
                                                            +x86-64-pte-present+
                                                            +x86-64-pte-write+))
    ;; And map the first 2MB of the pmap.
    (setf (physical-memref-unsigned-byte-64 pml4 (address-l4-bits +physical-map-base+))
          (logior pml3
                  +x86-64-pte-present+
                  +x86-64-pte-write+))
    (setf (physical-memref-unsigned-byte-64 pml3 0) (logior pml2
                                                            +x86-64-pte-present+
                                                            +x86-64-pte-write+))
    (setf (physical-memref-unsigned-byte-64 pml2 0) (logior 0
                                                            +x86-64-pte-present+
                                                            +x86-64-pte-write+
                                                            +x86-64-pte-page-size+))
    pml4))

(defun copy-ap-trampoline (trampoline entry-fn-name physical-address initial-pml4)
  "Copy and initialize the AP trampoline."
  (check-type physical-address (unsigned-byte 20) "1MB")
  ;; Copy code.
  (dotimes (i (sys.int::function-code-size trampoline))
    (setf (physical-memref-unsigned-byte-8 physical-address i)
          (sys.int::function-code-byte trampoline i)))
  ;; Overwrite the function header with a nop-slide to the real code.
  (dotimes (i 16)
    (setf (physical-memref-unsigned-byte-8 physical-address i) #x90))
  ;; Fill in fields.
  (setf (physical-memref-t (+ physical-address +ap-bootstrap-ap-entry-point-offset+))
        ;; Get the fref for this symbol.
        (sys.int::%object-ref-t entry-fn-name sys.int::+symbol-function+))
  (setf (physical-memref-unsigned-byte-64 (+ physical-address +ap-bootstrap-real-pml4-offset+))
        (sys.int::%cr3))
  (setf (physical-memref-unsigned-byte-64 (+ physical-address +ap-bootstrap-initial-pml4-offset+))
        initial-pml4)
  ;; Make sure other CPUs see the trampoline before they receive INIT.
  (%wbinvd))

(defun lapic-tsc-deadline-supported-p ()
  (logbitp +cpuid-feature-tsc-deadline+
           (nth-value 2 (sys.int::%cpuid 1 0))))

(defun lapic-enable-tsc-deadline-on-local-cpu ()
  "Switch the local CPU's LAPIC timer into TSC-Deadline mode (disarmed)."
  (setf (lapic-reg +lapic-reg-lvt-timer+)
        (logior +lapic-vector-timer+ +lapic-lvt-timer-tsc-deadline+))
  ;; Intel SDM Vol. 3A 10.5.4.1: serialize LVT Timer mode switch before WRMSR.
  (sys.int::%mfence)
  (%disarm-tsc-deadline)
  (setf (x86-64-cpu-lapic-timer-active (local-cpu)) nil))

(defun lapic-setup ()
  (setf (x86-64-cpu-lapic-timer-active (local-cpu)) nil)
  ;; Enable LAPIC FIRST: per Intel SDM Vol. 3A 10.4.7.2, LVT mask bits are
  ;; forced to 1 while SVR[8]=0 (APs wake from INIT/SIPI software-disabled).
  (setf (lapic-reg +lapic-reg-spurious-interrupt-vector+)
        (logior +lapic-svr-enable+ +lapic-vector-svr+))
  (setf (lapic-reg +lapic-reg-lvt-error+) +lapic-vector-err+)
  (cond (*lapic-tsc-deadline-mode*
         (lapic-enable-tsc-deadline-on-local-cpu))
        (t
         ;; Configure one-shot timer to divide by 16.
         (setf (lapic-reg +lapic-reg-timer-initial-count+) 0)
         (setf (lapic-reg +lapic-reg-lvt-timer+) +lapic-vector-timer+)
         (setf (lapic-reg +lapic-reg-timer-divide-configuration+) #x03)))
  ;; Write to ESR to clear the error state.
  (setf (lapic-reg +lapic-reg-error-status+) 0))

(defun lapic-dump ()
  (debug-print-line "Local APIC at " *lapic-address*)
  (debug-print-line "  id: " (lapic-reg +lapic-reg-id+))
  (debug-print-line "  version: " (lapic-reg +lapic-reg-version+))
  (debug-print-line "  tpr: " (lapic-reg +lapic-reg-task-priority+))
  (unless *lapic-x2apic-mode*
    (debug-print-line "  arp: " (lapic-reg +lapic-reg-arbitration-priority+))
    (debug-print-line "  ppr: " (lapic-reg +lapic-reg-processor-priority+))
    (debug-print-line "  logical-destination: " (lapic-reg +lapic-reg-logical-destination+))
    (debug-print-line "  desination-format: " (lapic-reg +lapic-reg-destination-format+)))
  (debug-print-line "  svr: " (lapic-reg +lapic-reg-spurious-interrupt-vector+))
  (debug-print-line "  isr: "
                    (lapic-reg +lapic-reg-in-service-0+) " "
                    (lapic-reg (+ +lapic-reg-in-service-0+ 1)) " "
                    (lapic-reg (+ +lapic-reg-in-service-0+ 2)) " "
                    (lapic-reg (+ +lapic-reg-in-service-0+ 3)) " "
                    (lapic-reg (+ +lapic-reg-in-service-0+ 4)) " "
                    (lapic-reg (+ +lapic-reg-in-service-0+ 5)) " "
                    (lapic-reg (+ +lapic-reg-in-service-0+ 6)) " "
                    (lapic-reg (+ +lapic-reg-in-service-0+ 7)))
  (debug-print-line "  tmr: "
                    (lapic-reg +lapic-reg-trigger-mode-0+) " "
                    (lapic-reg (+ +lapic-reg-trigger-mode-0+ 1)) " "
                    (lapic-reg (+ +lapic-reg-trigger-mode-0+ 2)) " "
                    (lapic-reg (+ +lapic-reg-trigger-mode-0+ 3)) " "
                    (lapic-reg (+ +lapic-reg-trigger-mode-0+ 4)) " "
                    (lapic-reg (+ +lapic-reg-trigger-mode-0+ 5)) " "
                    (lapic-reg (+ +lapic-reg-trigger-mode-0+ 6)) " "
                    (lapic-reg (+ +lapic-reg-trigger-mode-0+ 7)))
  (debug-print-line "  irr: "
                    (lapic-reg +lapic-reg-interrupt-request-0+) " "
                    (lapic-reg (+ +lapic-reg-interrupt-request-0+ 1)) " "
                    (lapic-reg (+ +lapic-reg-interrupt-request-0+ 2)) " "
                    (lapic-reg (+ +lapic-reg-interrupt-request-0+ 3)) " "
                    (lapic-reg (+ +lapic-reg-interrupt-request-0+ 4)) " "
                    (lapic-reg (+ +lapic-reg-interrupt-request-0+ 5)) " "
                    (lapic-reg (+ +lapic-reg-interrupt-request-0+ 6)) " "
                    (lapic-reg (+ +lapic-reg-interrupt-request-0+ 7)))
  (debug-print-line "  esr: " (lapic-reg +lapic-reg-error-status+))
  (cond (*lapic-x2apic-mode*
         (multiple-value-bind (high low)
             (%read-x2apic-icr)
           (debug-print-line "  icr: " high ":" low)))
        (t
         (debug-print-line "  icr: " (lapic-reg +lapic-reg-interrupt-command-high+) ":" (lapic-reg +lapic-reg-interrupt-command-low+))))
  (debug-print-line "  lvt-timer: " (lapic-reg +lapic-reg-lvt-timer+))
  (debug-print-line "  lvt-thermal-sensor: " (lapic-reg +lapic-reg-lvt-thermal-sensor+))
  (debug-print-line "  lvt-pmc: " (lapic-reg +lapic-reg-lvt-performance-monitoring-counters+))
  (debug-print-line "  lvt-lint0: " (lapic-reg +lapic-reg-lvt-lint0+))
  (debug-print-line "  lvt-lint1: " (lapic-reg +lapic-reg-lvt-lint1+))
  (debug-print-line "  lvt-error: " (lapic-reg +lapic-reg-lvt-error+))
  (debug-print-line "  timer-initial: " (lapic-reg +lapic-reg-timer-initial-count+))
  (debug-print-line "  timer-current: " (lapic-reg +lapic-reg-timer-current-count+))
  (debug-print-line "  timer-divide: " (lapic-reg +lapic-reg-timer-divide-configuration+)))

(defun lapic-timer-active ()
  ;; Preemption timers are per-CPU...
  (x86-64-cpu-lapic-timer-active (local-cpu)))

(defun platform-attach-boot-timer-queue (queue)
  (setf (timer-queue-owner-cpu queue) *bsp-cpu*
        (x86-64-cpu-timer-queue *bsp-cpu*) queue))

(defun platform-local-timer-queue ()
  (or (x86-64-cpu-timer-queue (local-cpu))
      *active-timers*))

(defun platform-dump-active-timers ()
  (cond ((and (boundp '*cpus*) *cpus*)
         (dolist (cpu *cpus*)
           (let ((tq (x86-64-cpu-timer-queue cpu)))
             (when (and tq (not (timer-list-empty-p tq)))
               (debug-print-line " CPU " (x86-64-cpu-apic-id cpu) ":")
               (dump-timer-queue tq)))))
        ((boundp '*active-timers*)
         (dump-timer-queue *active-timers*))))

(defun platform-prepare-timers-for-snapshot ()
  "Safely migrate active timers from secondary CPUs into *ACTIVE-TIMERS* before snapshot.
Never mutates remote CPUs' deadline slots; re-arms *BSP-CPU* locally via wakeup IPI."
  (when (and (boundp '*active-timers*) (boundp '*cpus*))
    (safe-without-interrupts ()
      (let ((migrated nil))
        (dolist (cpu *cpus*)
          (let ((tq (x86-64-cpu-timer-queue cpu)))
            (when (and tq (not (eql tq *active-timers*)))
              (loop
                 (let ((timer nil))
                   (with-place-spinlock ((timer-queue-lock tq))
                     (unless (timer-list-empty-p tq)
                       (setf timer (timer-list-pop-front tq)
                             (sys.int::atomic (timer-owner-queue timer) :release) :busy)))
                   (when (null timer)
                     (return))
                   (with-place-spinlock ((timer-queue-lock *active-timers*))
                     (timer-insert-sorted-locked timer *active-timers*)
                     (setf (sys.int::atomic (timer-owner-queue timer) :release) *active-timers*
                           migrated t)))))))
        (when migrated
          (cond ((eql (local-cpu) *bsp-cpu*)
                 (platform-rearm-local-timer-wheel))
                (t
                 (setf (sys.int::atomic *bsp-timer-rearm-pending*) t)
                 (send-ipi (x86-64-cpu-apic-id *bsp-cpu*)
                           +ipi-type-fixed+
                           +wakeup-ipi-vector+))))))))

(defun lapic-rearm-local-cpu (cpu)
  "Program CPU's local LAPIC timer (TSC-Deadline or one-shot) to
min(preemption, timer-wheel, housekeeping, profile).
Must be called on CPU with interrupts disabled. Never touches paged bignums!"
  (let* ((p (x86-64-cpu-preemption-deadline cpu))
         (w (x86-64-cpu-timer-wheel-deadline cpu))
         (h (x86-64-cpu-housekeeping-deadline cpu))
         (pr (x86-64-cpu-profile-deadline cpu))
         (target nil))
    (when p (setf target p))
    ;; Any non-fixnum W is a far-future positive bignum (> any fixnum deadline);
    ;; test FIXNUMP in-register so we never call paged generic-< or fault on paged bignums.
    (when (and w (sys.int::fixnump w) (or (null target) (< w target)))
      (setf target w))
    (when (and h (or (null target) (< h target))) (setf target h))
    (when (and pr (or (null target) (< pr target))) (setf target pr))
    (cond ((or target w)
           (let ((now (get-internal-run-time)))
             (cond (*lapic-tsc-deadline-mode*
                    (let ((rem (if (null target)
                                   #.(* 3600 internal-time-units-per-second)
                                   (let ((cap (+ now #.(* 3600 internal-time-units-per-second))))
                                     (cond ((<= target now) 1)
                                           ((>= target cap) #.(* 3600 internal-time-units-per-second))
                                           (t (- target now)))))))
                      (setf (x86-64-cpu-lapic-timer-active cpu) t)
                      (%arm-tsc-deadline-us rem *tsc-cycles-per-us-q32*)))
                   (t
                    (let* ((rem (if (null target)
                                    #.(* 5 internal-time-units-per-second)
                                    (let ((cap (+ now #.(* 5 internal-time-units-per-second))))
                                      (cond ((<= target now) 1)
                                            ((>= target cap) #.(* 5 internal-time-units-per-second))
                                            (t (- target now))))))
                           (cycles (min #x7FFFFFFF
                                        (max 1 (lapic-timer-convert-from-internal-time-units rem)))))
                      (setf (x86-64-cpu-lapic-timer-active cpu) t
                            (lapic-reg +lapic-reg-timer-initial-count+) cycles))))))
          (t
           (setf (x86-64-cpu-lapic-timer-active cpu) nil)
           (cond (*lapic-tsc-deadline-mode*
                  (%disarm-tsc-deadline))
                 (t
                  (setf (lapic-reg +lapic-reg-timer-initial-count+) 0)))))))

(defun local-housekeeping-interval ()
  "Return the shortest active non-profiler housekeeping interval in us, or NIL."
  (cond ((not (null (wait-queue-head *heartbeat-wait-queue*)))
         1000)
        ((lights-decaying-p)
         20000)
        (t nil)))

(defun platform-rearm-local-timer-wheel ()
  "Recompute and program the local CPU's LAPIC timer from its own timer queue.
Called with interrupts disabled and local timer-queue lock NOT held."
  (when *timer-wheel-enabled*
    (let* ((cpu (local-cpu))
           (tq (platform-local-timer-queue))
           (now (get-internal-run-time)))
      (multiple-value-bind (next-deadline woke)
          (expire-timer-queue tq now)
        (declare (ignore woke))
        (setf (x86-64-cpu-timer-wheel-deadline cpu) next-deadline)
        (lapic-rearm-local-cpu cpu)))))

(defun platform-request-housekeeping (interval-us)
  "Lock-free request for a local-CPU housekeeping tick within INTERVAL-US microseconds.
Zero BSP dependency, zero cross-CPU IPIs, safe from *GLOBAL-THREAD-LOCK*, SET-LIGHT, and boot/STW."
  (when *timer-wheel-enabled*
    (safe-without-interrupts (interval-us)
      (let* ((cpu (local-cpu))
             (now (get-internal-run-time))
             (want (+ now interval-us))
             (cur (x86-64-cpu-housekeeping-deadline cpu)))
        (when (or (null cur) (< want cur))
          (setf (x86-64-cpu-housekeeping-deadline cpu) want)
          (lapic-rearm-local-cpu cpu))))))

(defun platform-request-profiling ()
  "Start independent 100 Hz profiler sampling on the calling CPU (zero IPIs, zero BSP crown)."
  (when *timer-wheel-enabled*
    (safe-without-interrupts ()
      (let ((cpu (local-cpu)))
        (setf *profile-owner-cpu* cpu
              (x86-64-cpu-profile-deadline cpu) (+ (get-internal-run-time) 10000))
        (lapic-rearm-local-cpu cpu)))))

(defun platform-stop-profiling ()
  "Invalidate profiling ownership so any stale deadline on an old CPU cannot collide."
  (setf *profile-owner-cpu* nil))

(defun platform-resume-profiling ()
  "Resume active profiling on warm boot strictly after secondary CPU bring-up completes."
  (when (and (boundp '*enable-profiling*) *enable-profiling*)
    (platform-request-profiling)))

(defun preemption-timer-reset (time-remaining)
  "Configure the preemption timer to go off after TIME-REMAINING internal time units.
If TIME-REMAINING is NIL, then the timer is disabled.
TIME-REMAINING must be a non-negative fixnum or NIL.
Returns the previous time remaining, or NIL if the timer was previously disabled.
This is a one-shot timer and must be reset after firing."
  (ensure (or (null time-remaining) (>= time-remaining 0)))
  (safe-without-interrupts (time-remaining)
    (let ((old-remaining (preemption-timer-remaining))
          (cpu (local-cpu)))
      (cond (*timer-wheel-enabled*
             (setf (x86-64-cpu-preemption-deadline cpu)
                   (if time-remaining
                       (+ (get-internal-run-time) time-remaining)
                       nil))
             (lapic-rearm-local-cpu cpu))
            (time-remaining
             (setf (lapic-reg +lapic-reg-timer-initial-count+)
                   (max 1 (lapic-timer-convert-from-internal-time-units time-remaining)))
             (setf (x86-64-cpu-lapic-timer-active cpu) t))
            (t
             (setf (lapic-reg +lapic-reg-timer-initial-count+) 0)
             (setf (x86-64-cpu-lapic-timer-active cpu) nil)))
      old-remaining)))

(defun preemption-timer-remaining ()
  (safe-without-interrupts ()
    (let ((cpu (local-cpu)))
      (cond (*timer-wheel-enabled*
             (let ((p (x86-64-cpu-preemption-deadline cpu)))
               (when p
                 (max 0 (- p (get-internal-run-time))))))
            ((x86-64-cpu-lapic-timer-active cpu)
             (lapic-timer-convert-to-internal-time-units
              (lapic-reg +lapic-reg-timer-current-count+)))
            (t nil)))))

(defun lapic-timer-handler (interrupt-frame info)
  (declare (ignore info))
  (lapic-eoi)
  (let ((cpu (local-cpu)))
    ;; Guard against stale pending timer IRQ delivered after rearm/disarm.
    (when (or (not (x86-64-cpu-lapic-timer-active cpu))
              (and (not *lapic-tsc-deadline-mode*)
                   (not (zerop (lapic-reg +lapic-reg-timer-current-count+)))))
      (return-from lapic-timer-handler))
    (when *timer-wheel-enabled*
      (let* ((now (get-internal-run-time))
             (p (x86-64-cpu-preemption-deadline cpu))
             (h (x86-64-cpu-housekeeping-deadline cpu))
             (pr (x86-64-cpu-profile-deadline cpu))
             (preempt-p (and p (>= now p)))
             (hk-due (and h (>= now h)))
             (prof-due (and pr (>= now pr)))
             (woke-any nil))
        (when preempt-p
          (setf (x86-64-cpu-preemption-deadline cpu) nil))
        (let ((tq (x86-64-cpu-timer-queue cpu)))
          (when tq
            (multiple-value-bind (next-deadline woke-timers)
                (expire-timer-queue tq now)
              (setf (x86-64-cpu-timer-wheel-deadline cpu) next-deadline)
              (when woke-timers
                (setf woke-any t)))))
        (when hk-due
          (setf (x86-64-cpu-housekeeping-deadline cpu) nil)
          (when (wake-heartbeat-waiters)
            (setf woke-any t))
          (decay-lights-at now)
          (let ((next-hk (local-housekeeping-interval)))
            (when next-hk
              (setf (x86-64-cpu-housekeeping-deadline cpu) (+ now next-hk)))))
        (when prof-due
          (setf (x86-64-cpu-profile-deadline cpu) nil)
          (when (and (boundp '*enable-profiling*)
                     *enable-profiling*
                     (eql *profile-owner-cpu* cpu))
            (profile-sample interrupt-frame)
            (when (and *enable-profiling*
                       (eql *profile-owner-cpu* cpu))
              ;; Use post-sample time so a slow profile sample cannot livelock back-to-back.
              (setf (x86-64-cpu-profile-deadline cpu) (+ (get-internal-run-time) 10000)))))
        (lapic-rearm-local-cpu cpu)
        (when (or preempt-p woke-any)
          (maybe-preempt-via-interrupt interrupt-frame)))
      (return-from lapic-timer-handler))
    (maybe-preempt-via-interrupt interrupt-frame)))

(defun lapic-svr-handler (interrupt-frame info)
  (declare (ignore interrupt-frame info))
  (panic "Got LAPIC spurious interrupt"))

(defun lapic-error-handler (interrupt-frame info)
  (declare (ignore interrupt-frame info))
  (panic "Got LAPIC error interrupt"))

;; Assume LAPIC timers across CPUs tick at the same rate.
;; This is a fixnum, timer cycles per second (calibrated jointly with TSC via ACPI PM Timer).
(sys.int::defglobal *lapic-timer-calibration*)

;; These two functions are interrupt-safe, they must not use
;; floats, bignums or ratios when converting.
(defun lapic-timer-convert-to-internal-time-units (duration-lapic-cycles)
  (values
   (truncate (* duration-lapic-cycles internal-time-units-per-second)
             *lapic-timer-calibration*)))

(defun lapic-timer-convert-from-internal-time-units (duration-internal-time-units)
  (values
   (truncate (* duration-internal-time-units *lapic-timer-calibration*)
             internal-time-units-per-second)))

(defun x2apic-supported-p ()
  (and (logbitp +cpuid-feature-x2apic+
                (nth-value 2 (sys.int::%cpuid 1 0)))
       (or (logtest (sys.int::msr +msr-ia32-apic-base+)
                    +msr-ia32-apic-base-x2apic-enable+)
           (not (acpi-x2apic-opt-out-p)))))

(defun enable-x2apic ()
  ;; Ensure xAPIC mode is enabled before transitioning to x2APIC.
  (let ((apic-base (sys.int::msr +msr-ia32-apic-base+)))
    (unless (logtest apic-base +msr-ia32-apic-base-enable+)
      (setf apic-base (logior apic-base +msr-ia32-apic-base-enable+)
            (sys.int::msr +msr-ia32-apic-base+) apic-base))
    (unless (logtest apic-base +msr-ia32-apic-base-x2apic-enable+)
      (setf (sys.int::msr +msr-ia32-apic-base+)
            (logior apic-base +msr-ia32-apic-base-x2apic-enable+)))))

(defun read-local-apic-id ()
  (if *lapic-x2apic-mode*
      (lapic-reg +lapic-reg-id+)
      (ldb (byte 8 24) (lapic-reg +lapic-reg-id+))))

(defun initialize-early-cpu ()
  (setf *lapic-address* nil
        *lapic-x2apic-mode* nil))

(defun initialize-cpu ()
  (let ((lapic-address (logand (sys.int::msr +msr-ia32-apic-base+)
                               (lognot #xFFF))))
    ;; Configure x2APIC before publishing *LAPIC-ADDRESS* so early panics
    ;; never see an initialized LAPIC with stale mode state.
    (cond ((x2apic-supported-p)
           (enable-x2apic)
           (setf *lapic-x2apic-mode* t)
           (debug-print-line "Using x2APIC"))
          (t
           (map-physical-memory-early lapic-address #x1000 "LAPIC" :uncached)
           (setf *lapic-x2apic-mode* nil)
           (debug-print-line "Using xAPIC MMIO")))
    (setf *lapic-address* lapic-address))
  (lapic-setup)
  (lapic-dump)
  (setf *ap-trampoline-physical-address*
        (sys.int::memref-unsigned-byte-64 (+ *boot-information-page*
                                              +boot-information-ap-trampoline+)))
  (when (zerop *ap-trampoline-physical-address*)
    (panic "Bootloader did not reserve an AP trampoline page."))
  (debug-print-line "AP trampoline at " *ap-trampoline-physical-address*)
  (map-physical-memory-early *ap-trampoline-physical-address* #x1000 "AP Bootstrap" :write-back)
  (setf *initial-pml4* (generate-initial-pml4))
  (copy-ap-trampoline #'%%ap-bootstrap '%%ap-entry-point *ap-trampoline-physical-address* *initial-pml4*)
  (setf (x86-64-cpu-page-fault-hook *bsp-cpu*) nil)
  (setf (x86-64-cpu-apic-id *bsp-cpu*) (read-local-apic-id))
  (debug-print-line "BSP has LAPIC ID " (x86-64-cpu-apic-id *bsp-cpu*))
  (push-wired *bsp-cpu* *cpus*)
  (hook-user-interrupt +lapic-vector-svr+ 'lapic-svr-handler)
  (hook-user-interrupt +lapic-vector-err+ 'lapic-error-handler)
  (hook-user-interrupt +lapic-vector-timer+ 'lapic-timer-handler)
  (hook-user-interrupt +wakeup-ipi-vector+ 'wakeup-ipi-handler)
  (hook-user-interrupt +panic-ipi-vector+ 'panic-ipi-handler)
  (hook-user-interrupt +quiesce-ipi-vector+ 'quiesce-ipi-handler)
  (hook-user-interrupt +tlb-shootdown-ipi-vector+ 'tlb-shootdown-ipi-handler)
  (hook-user-interrupt +magic-button-ipi-vector+ 'magic-button-ipi-handler))

(defun load-cpu-bits (cpu)
  (let* ((addr (- (sys.int::lisp-object-address cpu)
                  sys.int::+tag-object+)))
    (%lgdt (1- (* 4 8)) (+ addr 8 (mezzano.runtime::location-offset +x86-64-cpu-gdt-null+)))
    (%lidt (1- (* 256 16)) (+ addr 8 (mezzano.runtime::location-offset +x86-64-cpu-idt+)))
    (%ltr 16)
    (%load-cs 8)))

(defun page-fault-idt-entry-flags (cpu)
  (x86-64-cpu-idt cpu (+ (* 14 4) 1)))

(defun (setf page-fault-idt-entry-flags) (value cpu)
  (setf (x86-64-cpu-idt cpu (+ (* 14 4) 1)) value))

(defun disable-page-fault-ist ()
  (let* ((cpu (local-cpu))
         (current (page-fault-idt-entry-flags cpu)))
    (setf (page-fault-idt-entry-flags cpu)
          (dpb +ist-disabled+ (byte 3 0) current))
    (not (eql (ldb (byte 3 0) current) +ist-disabled+))))

(defun enable-page-fault-ist ()
  (let* ((cpu (local-cpu))
         (current (page-fault-idt-entry-flags cpu)))
    (ensure (eql (ldb (byte 3 0) current) +ist-disabled+) "page fault ist not disabled")
    (setf (page-fault-idt-entry-flags cpu)
          (dpb +ist-page-fault-stack+ (byte 3 0) current))))

(defun restore-page-fault-ist (ist-state)
  (when ist-state
    (enable-page-fault-ist)))

(defun arch-pre-panic ()
  ;; Disable all exception IST entries to make a token effort
  ;; at not clobbering any exception state if nested panics occur...
  (let ((cpu-vec (local-cpu)))
    (dotimes (i 32)
      (when (svref sys.int::*interrupt-service-routines* i)
        (set-idt-entry cpu-vec i
                       :offset (isr-thunk-address i)
                       :ist +ist-disabled+)))))

(defun register-secondary-cpu (apic-id)
  (when (>= apic-id (if *lapic-x2apic-mode* #xFFFFFFFF #xFF))
    (panic "Secondary CPU with unsupported APIC ID " apic-id))
  (let* ((idle-thread (make-ephemeral-thread #'idle-thread :runnable :name "AP Idle Thread" :priority :idle))
         (wired-stack (%allocate-stack (* 128 1024) t))
         (exception-stack (%allocate-stack (* 128 1024) t))
         (irq-stack (%allocate-stack (* 128 1024) t))
         (page-fault-stack (%allocate-stack (* 128 1024) t))
         (cpu (make-x86-64-cpu :state :offline
                               :apic-id apic-id
                               :idle-thread idle-thread
                               :wired-stack wired-stack
                               :exception-stack exception-stack
                               :irq-stack irq-stack
                               :page-fault-stack page-fault-stack)))
    (setf (x86-64-cpu-timer-queue cpu) (make-timer-queue :owner-cpu cpu))
    (populate-cpu-info cpu
                       (+ (stack-base wired-stack) (stack-size wired-stack))
                       (+ (stack-base exception-stack) (stack-size exception-stack))
                       (+ (stack-base irq-stack) (stack-size irq-stack))
                       (+ (stack-base page-fault-stack) (stack-size page-fault-stack))
                       idle-thread)
    (debug-print-line "Registered new CPU " cpu " " idle-thread " with APIC ID " apic-id)
    (push-wired cpu *cpus*)))

(defun boot-cpu (cpu)
  (debug-print-line "Booting CPU " cpu "/" (x86-64-cpu-apic-id cpu))
  (let ((boot-vector (ash *ap-trampoline-physical-address* -12)))
    (safe-without-interrupts (cpu)
      (setf (physical-memref-t (+ *ap-trampoline-physical-address* +ap-bootstrap-cpu-vector-offset+))
            cpu)
      ;; Flush the updated per-AP CPU pointer before sending INIT/SIPI.
      (%wbinvd)
      (send-ipi (x86-64-cpu-apic-id cpu) +ipi-type-init+ 0))
    (safe-sleep 0.01) ; 10ms
    (safe-without-interrupts (cpu boot-vector)
      (send-ipi (x86-64-cpu-apic-id cpu) +ipi-type-sipi+ boot-vector))
    (safe-sleep 0.0002) ; 200μs.
    (safe-without-interrupts (cpu boot-vector)
      (send-ipi (x86-64-cpu-apic-id cpu) +ipi-type-sipi+ boot-vector))
    (safe-sleep 0.0002))
  ;; Wait for the CPU to come up.
  (let ((start-time (get-internal-run-time)))
    (loop
       (when (eql (x86-64-cpu-state cpu) :online)
         (return))
       (when (> (- (get-internal-run-time) start-time)
                (* 5 internal-time-units-per-second))
         (sys.int::cas (x86-64-cpu-state cpu) :offline :timed-out)
         (return))))
  (case (x86-64-cpu-state cpu)
    (:online
     (incf *n-up-cpus*)
     (debug-print-line "CPU " cpu "/" (x86-64-cpu-apic-id cpu) " booted"))
    (t
     (debug-print-line "CPU " cpu "/" (x86-64-cpu-apic-id cpu) " timed out"))))

(defun cpu-registered-p (apic-id)
  (dolist (cpu *cpus* nil)
    (when (eql (x86-64-cpu-apic-id cpu) apic-id)
      (return t))))

(defun detect-secondary-cpus ()
  (let ((madt (acpi-get-table 'acpi-madt-table-p)))
    (when madt
      ;; Walk the ACPI MADT table looking for enabled CPUs.
      (dotimes (i (sys.int::simple-vector-length
                   (acpi-madt-table-controllers madt)))
        (let ((entry (svref (acpi-madt-table-controllers madt) i)))
          (multiple-value-bind (flags apic-id)
              (cond ((acpi-madt-processor-lapic-p entry)
                     (values (acpi-madt-processor-lapic-flags entry)
                             (acpi-madt-processor-lapic-apic-id entry)))
                    ((acpi-madt-processor-x2apic-p entry)
                     (values (acpi-madt-processor-x2apic-flags entry)
                             (acpi-madt-processor-x2apic-x2apic-id entry))))
            (when (and flags
                       (logbitp +acpi-madt-processor-lapic-flag-enabled+ flags)
                       (not (cpu-registered-p apic-id)))
              (register-secondary-cpu apic-id))))))))

(defun boot-secondary-cpus ()
  (detect-secondary-cpus)
  (dolist (cpu *cpus*)
    (when (eql (x86-64-cpu-state cpu) :offline)
      (boot-cpu cpu)))
  (rebalance-io-apic-irqs))

(defun logical-core-count ()
  (length *cpus*))

(in-package :mezzano.internals)

;; (%cpuid leaf ecx) -> eax ebx ecx edx
;; Must be called with the GC deferred as CPUID uses EBX.
(sys.int::define-lap-function %cpuid ()
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:mov64 :rax :r8)
  (sys.lap-x86:sar64 :rax #.+n-fixnum-bits+)
  (sys.lap-x86:mov64 :rcx :r9)
  (sys.lap-x86:sar64 :rcx #.+n-fixnum-bits+)
  (sys.lap-x86:cpuid)
  (sys.lap-x86:lea64 :r8 ((:rax #.(ash 1 +n-fixnum-bits+))))
  (sys.lap-x86:lea64 :r9 ((:rbx #.(ash 1 +n-fixnum-bits+))))
  (sys.lap-x86:lea64 :r10 ((:rcx #.(ash 1 +n-fixnum-bits+))))
  (sys.lap-x86:lea64 :r11 ((:rdx #.(ash 1 +n-fixnum-bits+))))
  (sys.lap-x86:xor32 :ebx :ebx)
  (sys.lap-x86:mov32 :ecx #.(ash 4 +n-fixnum-bits+))
  (sys.lap-x86:ret))

(defun cpuid (leaf &optional (rcx 0))
  (check-type leaf (unsigned-byte 32))
  (check-type rcx (unsigned-byte 32))
  (mezzano.supervisor:with-pseudo-atomic
    (%cpuid leaf rcx)))

(defun decode-cpuid-vendor (vendor-1 vendor-2 vendor-3)
  (let ((vendor (make-string (* 4 3))))
    (setf (char vendor 0) (code-char (ldb (byte 8 0) vendor-1))
          (char vendor 1) (code-char (ldb (byte 8 8) vendor-1))
          (char vendor 2) (code-char (ldb (byte 8 16) vendor-1))
          (char vendor 3) (code-char (ldb (byte 8 24) vendor-1))
          (char vendor 4) (code-char (ldb (byte 8 0) vendor-2))
          (char vendor 5) (code-char (ldb (byte 8 8) vendor-2))
          (char vendor 6) (code-char (ldb (byte 8 16) vendor-2))
          (char vendor 7) (code-char (ldb (byte 8 24) vendor-2))
          (char vendor 8) (code-char (ldb (byte 8 0) vendor-3))
          (char vendor 9) (code-char (ldb (byte 8 8) vendor-3))
          (char vendor 10) (code-char (ldb (byte 8 16) vendor-3))
          (char vendor 11) (code-char (ldb (byte 8 24) vendor-3)))
    vendor))

;; Other possible memory barrier instructions are lfence and sfence

(sys.int::define-lap-function %mfence ()
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:mfence)
  (sys.lap-x86:ret))

(sys.int::define-lap-function %sfence ()
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:sfence)
  (sys.lap-x86:ret))

(defun dma-write-barrier ()
  (%mfence))

(defun write-combining-fence ()
  (%sfence))

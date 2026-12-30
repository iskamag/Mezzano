(in-package :mezzano.supervisor)

(sys.int::defglobal *rtc-lock*)

(sys.int::defglobal *cpu-speed*)

(defconstant +acpi-pm-timer-hz+ 3579545)
(defconstant +acpi-pm-timer-mask+ #xFFFFFF)
(defconstant +acpi-pm-calibration-ticks+ 35795) ; ~10 ms
(defconstant +acpi-fadt-flag-hw-reduced-acpi+ #x100000)

;; Continuous lockless monotonic TSC clock state (reset unconditionally on every boot).
(sys.int::defglobal *tsc-clock-active* nil)
(sys.int::defglobal *tsc-boot-base-lo* 0)
(sys.int::defglobal *tsc-boot-base-hi* 0)
(sys.int::defglobal *run-time-boot-base* 0)
(sys.int::defglobal *tsc-us-mul* 0)
(sys.int::defglobal *tsc-cycles-per-us-q32* 0)

(sys.int::define-lap-function %rdtsc-split (())
  "Read serialized 64-bit TSC as (values lo32 hi32) fixnums without boxing bignums."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:lfence)
  (sys.lap-x86:rdtsc)
  (sys.lap-x86:shl64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :r8 :rax)
  (sys.lap-x86:shl64 :rdx #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :r9 :rdx)
  (sys.lap-x86:mov32 :ecx #.(ash 2 #.sys.int::+n-fixnum-bits+))
  (sys.lap-x86:ret))

(sys.int::define-lap-function %tsc-delta-fixnum ((base-lo base-hi))
  "Return serialized wrapping (rdtsc - base) clamped to [0, 2^61-1] as a fixnum.
Raw unboxed values live strictly in non-GC registers (:rax :rcx :rdx :rsi :rdi)."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:lfence)
  (sys.lap-x86:rdtsc)
  (sys.lap-x86:shl64 :rdx 32)
  (sys.lap-x86:or64 :rax :rdx)
  (sys.lap-x86:mov64 :rcx :r8)
  (sys.lap-x86:shr64 :rcx #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :rsi :r9)
  (sys.lap-x86:shr64 :rsi #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:shl64 :rsi 32)
  (sys.lap-x86:or64 :rcx :rsi)
  (sys.lap-x86:sub64 :rax :rcx)
  (sys.lap-x86:test64 :rax :rax)
  (sys.lap-x86:jle ZERO)
  (sys.lap-x86:mov64 :rsi #x1FFFFFFFFFFFFFFF)
  (sys.lap-x86:cmp64 :rax :rsi)
  (sys.lap-x86:jbe IN-RANGE)
  (sys.lap-x86:mov64 :rax :rsi)
  IN-RANGE
  (sys.lap-x86:shl64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :r8 :rax)
  (sys.lap-x86:mov32 :ecx #.(ash 1 #.sys.int::+n-fixnum-bits+))
  (sys.lap-x86:ret)
  ZERO
  (sys.lap-x86:xor64 :r8 :r8)
  (sys.lap-x86:mov32 :ecx #.(ash 1 #.sys.int::+n-fixnum-bits+))
  (sys.lap-x86:ret))

(sys.int::define-lap-function %tsc-elapsed-us ((base-lo base-hi mul))
  "Compute ((rdtsc - base) * mul) >> 32 in full 128-bit arithmetic.
Lockless, GC-safe (raw integers only in :rax/:rcx/:rdx/:rsi), and interrupt-safe:
never allocates bignums, handles 64-bit TSC wraparound, and stays fixnum-safe >80 yrs."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:lfence)
  (sys.lap-x86:rdtsc)
  (sys.lap-x86:shl64 :rdx 32)
  (sys.lap-x86:or64 :rax :rdx)
  (sys.lap-x86:mov64 :rcx :r8)
  (sys.lap-x86:shr64 :rcx #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :rsi :r9)
  (sys.lap-x86:shr64 :rsi #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:shl64 :rsi 32)
  (sys.lap-x86:or64 :rcx :rsi)
  (sys.lap-x86:sub64 :rax :rcx)
  (sys.lap-x86:test64 :rax :rax)
  (sys.lap-x86:jle ZERO)
  (sys.lap-x86:mov64 :rcx :r10)
  (sys.lap-x86:shr64 :rcx #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mul64 :rcx)
  (sys.lap-x86:shrd64 :rax :rdx 32)
  (sys.lap-x86:shl64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :r8 :rax)
  (sys.lap-x86:mov32 :ecx #.(ash 1 #.sys.int::+n-fixnum-bits+))
  (sys.lap-x86:ret)
  ZERO
  (sys.lap-x86:xor64 :r8 :r8)
  (sys.lap-x86:mov32 :ecx #.(ash 1 #.sys.int::+n-fixnum-bits+))
  (sys.lap-x86:ret))

(sys.int::define-lap-function %arm-tsc-deadline-us ((rem-us cycles-per-us-q32))
  "Arm IA32_TSC_DEADLINE (MSR 0x6E0) to rdtsc + ((rem-us * cycles-per-us-q32) >> 32).
Zero allocations, GC-safe (raw integers only in :rax/:rcx/:rdx/:rsi), full 64-bit wrap."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:lfence)
  (sys.lap-x86:rdtsc)
  (sys.lap-x86:shl64 :rdx 32)
  (sys.lap-x86:or64 :rax :rdx)
  (sys.lap-x86:mov64 :rsi :rax) ; rsi = now-tsc (non-GC scratch register!)
  (sys.lap-x86:mov64 :rax :r8)
  (sys.lap-x86:shr64 :rax #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mov64 :rcx :r9)
  (sys.lap-x86:shr64 :rcx #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:mul64 :rcx)
  (sys.lap-x86:shrd64 :rax :rdx 32)
  (sys.lap-x86:add64 :rax :rsi)
  ;; Saturate on 64-bit carry: IA32_TSC_DEADLINE compares unsigned TSC >= MSR,
  ;; so wrapping past 2^64 would fire an immediate IRQ storm.
  (sys.lap-x86:jnc CHECK-ZERO)
  (sys.lap-x86:mov64 :rax -1)
  CHECK-ZERO
  ;; Never write 0 (which disarms TSC-Deadline mode).
  (sys.lap-x86:test64 :rax :rax)
  (sys.lap-x86:jnz WRITE-MSR)
  (sys.lap-x86:mov32 :eax 1)
  WRITE-MSR
  (sys.lap-x86:mov64 :rdx :rax)
  (sys.lap-x86:shr64 :rdx 32)
  (sys.lap-x86:mov32 :ecx #.+msr-ia32-tsc-deadline+)
  (sys.lap-x86:wrmsr)
  (sys.lap-x86:mov64 :r8 :r14)
  (sys.lap-x86:xor32 :ecx :ecx)
  (sys.lap-x86:ret))

(sys.int::define-lap-function %disarm-tsc-deadline (())
  "Disarm IA32_TSC_DEADLINE (MSR 0x6E0) by writing 0."
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:xor32 :eax :eax)
  (sys.lap-x86:xor32 :edx :edx)
  (sys.lap-x86:mov32 :ecx #.+msr-ia32-tsc-deadline+)
  (sys.lap-x86:wrmsr)
  (sys.lap-x86:mov64 :r8 :r14)
  (sys.lap-x86:xor32 :ecx :ecx)
  (sys.lap-x86:ret))

(defun initialize-platform-time-early ()
  (setf *tsc-clock-active* nil
        *tsc-boot-base-lo* 0
        *tsc-boot-base-hi* 0
        *run-time-boot-base* 0
        *tsc-us-mul* 0
        *tsc-cycles-per-us-q32* 0
        *last-light-decay-time* 0
        *timer-wheel-enabled* nil
        *lapic-tsc-deadline-mode* nil
        *profile-owner-cpu* nil
        *bsp-timer-rearm-pending* nil)
  (when (boundp '*bsp-cpu*)
    (setf (x86-64-cpu-lapic-timer-active *bsp-cpu*) nil
          (x86-64-cpu-preemption-deadline *bsp-cpu*) nil
          (x86-64-cpu-timer-wheel-deadline *bsp-cpu*) nil
          (x86-64-cpu-housekeeping-deadline *bsp-cpu*) nil
          (x86-64-cpu-profile-deadline *bsp-cpu*) nil)))

(defun platform-internal-run-time ()
  (cond (*tsc-clock-active*
         (+ *run-time-boot-base*
            (%tsc-elapsed-us *tsc-boot-base-lo*
                             *tsc-boot-base-hi*
                             *tsc-us-mul*)))
        (t *run-time*)))

(defun silence-legacy-pit ()
  "Silence any firmware-armed 8254 PIT channel 0 on non-HW-reduced ACPI systems."
  (let* ((fadt (acpi-get-table 'acpi-fadt-table-p))
         (flags (and fadt (acpi-fadt-table-flags fadt))))
    (when (or (not flags)
              (not (logtest flags +acpi-fadt-flag-hw-reduced-acpi+)))
      ;; Mode 0 (interrupt on terminal count) without loading a count stops channel 0.
      (setf (sys.int::io-port/8 #x43) #x30))))

(defun acpi-pm-timer-port ()
  "Return the ACPI FADT PM Timer 16-bit I/O port (X_PM_TMR_BLK preferred per ACPI 5.2.9), or NIL."
  (let ((fadt (acpi-get-table 'acpi-fadt-table-p)))
    (when fadt
      (when (>= (acpi-table-header-revision fadt) 2)
        (let ((xblk (acpi-fadt-table-x-pm-tmr-blk fadt)))
          (when (and xblk
                     (eql (acpi-generic-address-address-space-id xblk) 1)
                     (acpi-generic-address-address xblk)
                     (<= 1 (acpi-generic-address-address xblk) #xFFFC))
            (return-from acpi-pm-timer-port (acpi-generic-address-address xblk)))))
      (let ((blk (acpi-fadt-table-pm-tmr-blk fadt)))
        (when (and blk
                   (<= 1 blk #xFFFC)
                   (eql (acpi-fadt-table-pm-tmr-len fadt) 4))
          blk)))))

(defun median-of-5 (a b c d e)
  "Zero-allocation median of 5 integers."
  (when (> a b) (rotatef a b))
  (when (> d e) (rotatef d e))
  (when (> a c) (rotatef a c))
  (when (> b c) (rotatef b c))
  (when (> a d) (rotatef a d))
  (when (> c d) (rotatef c d))
  (when (> b e) (rotatef b e))
  (when (> b c) (rotatef b c))
  (when (> c d) (rotatef c d))
  c)

(defun calibrate-tsc-and-lapic-pm-1 (pm-port)
  "Measure TSC and LAPIC timer frequencies jointly over ~10 ms using ACPI PM Timer."
  (multiple-value-bind (tsc-cycles lapic-cycles pm-delta)
      (safe-without-interrupts (pm-port)
        (let ((pm0 (sys.int::io-port/32 pm-port))
              (last-delta 0)
              (stuck-spins 0)
              (end-delta 0))
          (multiple-value-bind (tsc0-lo tsc0-hi) (%rdtsc-split)
            (setf (lapic-reg +lapic-reg-timer-initial-count+) #xFFFFFFFF)
            (loop
               (let ((delta (logand (- (sys.int::io-port/32 pm-port) pm0)
                                    +acpi-pm-timer-mask+)))
                 (when (>= delta +acpi-pm-calibration-ticks+)
                   (setf end-delta delta)
                   (return))
                 (cond ((eql delta last-delta)
                        (incf stuck-spins)
                        (when (> stuck-spins 1000000)
                          (setf (lapic-reg +lapic-reg-timer-initial-count+) 0)
                          (panic "ACPI PM timer at port " pm-port " is stuck at delta " delta)))
                       (t
                        (setf last-delta delta
                              stuck-spins 0))))
               (sys.int::cpu-relax))
            (let ((lapic-cur (lapic-reg +lapic-reg-timer-current-count+))
                  (tsc-cycles (%tsc-delta-fixnum tsc0-lo tsc0-hi)))
              (setf (lapic-reg +lapic-reg-timer-initial-count+) 0)
              (values tsc-cycles (- #xFFFFFFFF lapic-cur) end-delta)))))
    ;; Perform frequency division with interrupts enabled (guaranteed pm-delta >= 35795).
    (values (truncate (* tsc-cycles +acpi-pm-timer-hz+) pm-delta)
            (truncate (* lapic-cycles +acpi-pm-timer-hz+) pm-delta))))

(defun calibrate-tsc-and-lapic (pm-port)
  "Calibrate TSC and LAPIC frequencies in 50 ms via median of five 10 ms PM Timer windows."
  (multiple-value-bind (t0 l0) (calibrate-tsc-and-lapic-pm-1 pm-port)
    (multiple-value-bind (t1 l1) (calibrate-tsc-and-lapic-pm-1 pm-port)
      (multiple-value-bind (t2 l2) (calibrate-tsc-and-lapic-pm-1 pm-port)
        (multiple-value-bind (t3 l3) (calibrate-tsc-and-lapic-pm-1 pm-port)
          (multiple-value-bind (t4 l4) (calibrate-tsc-and-lapic-pm-1 pm-port)
            (setf *cpu-speed* (median-of-5 t0 t1 t2 t3 t4)
                  *lapic-timer-calibration* (median-of-5 l0 l1 l2 l3 l4))))))))

(defun high-precision-time-units-to-internal-time-units (tsc-time)
  (if (boundp '*cpu-speed*)
      ;; Do this to avoid producing intermediate bignum or ratio results.
      ;; This loses a bit of precision...
      (truncate tsc-time (truncate *cpu-speed* internal-time-units-per-second))
      0))

(defun get-high-precision-timer ()
  "Returns the current value of the platform's 'high precision' timer.
This timer will generally run at a faster rate the the standard internal-run-time
timer. However, this timer is non-monotonic. It may wrap at any time and can
warp backwards and forwards over a snapshot.
Returns the current value in high-precision time units.
They can be converted to internal time units using
HIGH-PRECISION-TIME-UNITS-TO-INTERNAL-TIME-UNITS."
  ;; This implementation assumes that TSCs are invariant and properly
  ;; synchronized across cores.
  (sys.int::tsc))

(defun initialize-platform-time ()
  (when (not (boundp '*rtc-lock*))
    (setf *rtc-lock* (place-spinlock-initializer)))
  (silence-legacy-pit)
  (let ((pm-port (acpi-pm-timer-port)))
    (when (not pm-port)
      (panic "ACPI PM timer (FADT PM_TMR_BLK) not found; cannot calibrate TSC/LAPIC."))
    (calibrate-tsc-and-lapic pm-port)
    (when (or (<= *cpu-speed* 1000000)
              (<= *lapic-timer-calibration* 10000))
      (panic "Invalid TSC/LAPIC calibration: TSC=" *cpu-speed* " LAPIC=" *lapic-timer-calibration*))
    (let* ((tsc-dl-p (lapic-tsc-deadline-supported-p))
           (mul (max 1 (truncate (+ (* internal-time-units-per-second (ash 1 32))
                                    (ash *cpu-speed* -1))
                                 *cpu-speed*)))
           (q (truncate *cpu-speed* internal-time-units-per-second))
           (r (rem *cpu-speed* internal-time-units-per-second))
           (cyc-per-us-q32 (+ (ash q 32)
                              (truncate (+ (ash r 32) (ash internal-time-units-per-second -1))
                                        internal-time-units-per-second))))
      (safe-without-interrupts (tsc-dl-p mul cyc-per-us-q32)
        (when tsc-dl-p
          (lapic-enable-tsc-deadline-on-local-cpu)
          (setf *lapic-tsc-deadline-mode* t))
        (multiple-value-bind (base-lo base-hi) (%rdtsc-split)
          (setf *tsc-us-mul* mul
                *tsc-cycles-per-us-q32* cyc-per-us-q32
                *tsc-boot-base-lo* base-lo
                *tsc-boot-base-hi* base-hi
                *run-time-boot-base* *run-time*
                *last-light-decay-time* *run-time*
                *tsc-clock-active* t
                *timer-wheel-enabled* t))
        (platform-rearm-local-timer-wheel)
        ;; Resume decaying status lights across warm snapshot restore.
        ;; (Profiling resumes via PLATFORM-RESUME-PROFILING after AP bring-up.)
        (when (lights-decaying-p)
          (platform-request-housekeeping 20000)))
      (debug-print-line "Using lockless monotonic TSC (" *cpu-speed* " Hz) and per-CPU "
                        (if tsc-dl-p "TSC-Deadline" "one-shot LAPIC")
                        " timers (LAPIC " *lapic-timer-calibration*
                        " Hz, ACPI PM port " pm-port ")."))))

;; RTC IO ports.
(defconstant +rtc-index-io-reg+ #x70)
(defconstant +rtc-data-io-reg+ #x71)
(defconstant +rtc-nmi-disable+ #x80)

;; RTC/CMOS registers.
(defconstant +rtc-second+   #x00)
(defconstant +rtc-minute+   #x02)
(defconstant +rtc-hour+     #x04)
(defconstant +rtc-hour-pm+ #x80
  "When the RTC uses 12-hour mode, this bit specifies PM.")
(defconstant +rtc-weekday+  #x06)
(defconstant +rtc-day+      #x07)
(defconstant +rtc-month+    #x08)
(defconstant +rtc-year+     #x09)
(defconstant +rtc-century+  #x32)
(defconstant +rtc-status-a+ #x0A)
(defconstant +rtc-status-a-update-in-progress+ #x80)
(defconstant +rtc-status-b+ #x0B)
(defconstant +rtc-status-b-24-hour-mode+ #x02)
(defconstant +rtc-status-b-binary-mode+ #x04)

(defun rtc (register)
  ;; Setting the high bit of the index register
  ;; will disable some types of NMI.
  (check-type register (unsigned-byte 7))
  (setf (sys.int::io-port/8 +rtc-index-io-reg+) register)
  (sys.int::io-port/8 +rtc-data-io-reg+))

(defun (setf rtc) (value register)
  ;; Setting the high bit of the index register
  ;; will disable some types of NMI.
  (check-type register (unsigned-byte 7))
  (setf (sys.int::io-port/8 +rtc-index-io-reg+) register
        (sys.int::io-port/8 +rtc-data-io-reg+) value))

(defun wait-for-rtc ()
  "Wait for the update-in-progress flag to clear. Returns false if the RTC times out."
  (dotimes (i 10000 nil)
    (when (zerop (logand (rtc +rtc-status-a+) +rtc-status-a-update-in-progress+))
      (return t))))

(defun read-rtc-time-1 ()
  "Read raw values from the RTC."
  ;; http://wiki.osdev.org/CMOS
  ;; This repeatedly reads the RTC until the values match.
  ;; Prevents reading a strange value when the RTC ticks.
  (safe-without-interrupts ()
    (with-symbol-spinlock (*rtc-lock*)
      ;; Don't care about failure here.
      (wait-for-rtc)
      (let ((second (rtc +rtc-second+))
            (minute (rtc +rtc-minute+))
            (hour (rtc +rtc-hour+))
            (day (rtc +rtc-day+))
            (month (rtc +rtc-month+))
            (year (rtc +rtc-year+))
            (status-b (rtc +rtc-status-b+)))
        ;; Keep rereading until we get two consistent times.
        (do ((last-second nil (prog1 second (setf second (rtc +rtc-second+))))
             (last-minute nil (prog1 minute (setf minute (rtc +rtc-minute+))))
             (last-hour   nil (prog1 hour   (setf hour   (rtc +rtc-hour+))))
             (last-day    nil (prog1 day    (setf day    (rtc +rtc-day+))))
             (last-month  nil (prog1 month  (setf month  (rtc +rtc-month+))))
             (last-year   nil (prog1 year   (setf year   (rtc +rtc-year+)))))
            ((and (eql second last-second)
                  (eql minute last-minute)
                  (eql hour   last-hour)
                  (eql day    last-day)
                  (eql month  last-month)
                  (eql year   last-year)))
          (when (not (wait-for-rtc))
            ;; RTC timed out, use these values anyway.
            (return)))
        (values second minute hour day month year status-b)))))

(defun read-rtc-time (&optional (century-boundary 2012))
  "Read the time values from the RTC.
CENTURY-BOUNDARY is used to calculate the full year.
It should be the current year, or earlier."
  (flet ((conv-bcd (v)
               "Convert a BCD byte to binary."
               (+ (ldb (byte 4 0) v)
                  (* (ldb (byte 4 4) v) 10))))
    (multiple-value-bind (second minute hour day month year status-b)
        (read-rtc-time-1)
      (when (zerop (logand status-b +rtc-status-b-binary-mode+))
        ;; RTC is running in BCD mode.
        (setf second (conv-bcd second)
              minute (conv-bcd minute)
              ;; Preserve the 12-hour AM/PM bit.
              hour (logior (conv-bcd (logand hour (lognot +rtc-hour-pm+)))
                           (logand hour +rtc-hour-pm+))
              day (conv-bcd day)
              month (conv-bcd month)
              year (conv-bcd year)))
      (when (and (not (logtest status-b +rtc-status-b-24-hour-mode+))
                 (logtest hour +rtc-hour-pm+))
        ;; RTC in 12-hour mode and it's PM.
        (setf hour (rem (+ (logand hour (lognot +rtc-hour-pm+)) 12) 24)))
      ;; Calculate the full year.
      (let ((century (* (truncate century-boundary 100) 100)))
        (incf year century)
        (when (< year century-boundary) (incf year 100)))
      (values second minute hour day month year))))

(defun get-universal-time ()
  (multiple-value-bind (second minute hour day month year)
      (read-rtc-time)
    (encode-universal-time second minute hour day month year
                           (if sys.int::*rtc-is-utc* 0 sys.int::*time-zone*))))

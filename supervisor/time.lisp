;;;; Time management

(in-package :mezzano.internals)

(defglobal *rtc-is-utc* t "True if the RTC holds UTC, not local time.")
(defglobal sys.int::*time-zone* 0 "CL time zone.")

(defglobal *days-before-month*)

(in-package :mezzano.supervisor)

(defconstant internal-time-units-per-second 1000000)

(sys.int::defglobal *heartbeat-wait-queue*)
;; Total time the system has run for, internal time units. Not reset on boot.
(sys.int::defglobal *run-time*)
;; Value of *RUN-TIME* when the system was last booted.
(sys.int::defglobal *run-time-at-boot*)
;; Universal time when the system was last booted.
(sys.int::defglobal *boot-time*)

(defun initialize-time ()
  (when (not (boundp '*run-time*))
    (setf *heartbeat-wait-queue* (make-wait-queue :name "Heartbeat wait queue"))
    (setf *run-time* 0)
    (setf sys.int::*rtc-is-utc* t
          sys.int::*time-zone* 0)
    (setf sys.int::*days-before-month*
          #.(let ((reversed-result nil)
                  (sum 0))
              (push nil reversed-result)
              (dolist (days-in-month '(31 28 31 30 31 30 31 31 30 31 30 31))
                (push sum reversed-result)
                (incf sum days-in-month))
              (coerce (nreverse reversed-result) 'simple-vector)))
    (setf *active-timers* (make-timer-queue)))
  ;; Unconditionally clear any snapshot-captured spinlock state on warm restore.
  (setf (timer-queue-lock *active-timers*) (place-spinlock-initializer))
  (platform-attach-boot-timer-queue *active-timers*)
  (setf *run-time-at-boot* *run-time*
        *boot-time* 0)
  (initialize-platform-time-early))

(defun initialize-time-late ()
  (setf *run-time-at-boot* (get-internal-run-time)
        *boot-time* (get-universal-time)))

(defun wake-heartbeat-waiters ()
  (let ((woke nil))
    (with-wait-queue-lock (*heartbeat-wait-queue*)
      (do ()
          ((null (wait-queue-head *heartbeat-wait-queue*)))
        (wake-thread (pop-wait-queue *heartbeat-wait-queue*))
        (setf woke t)))
    woke))

(defun expire-timer-queue (queue now)
  "Expire all timers in QUEUE whose deadline <= NOW.
Returns (values next-deadline woke-any-p)."
  (let ((woke nil)
        (next-deadline nil))
    (with-place-spinlock ((timer-queue-lock queue))
      (loop
         (when (timer-list-empty-p queue)
           (return))
         (let* ((head (timer-queue-head queue))
                (dl (timer-%deadline head)))
           ;; Any non-fixnum deadline in a timer queue is a far-future positive bignum;
           ;; avoid calling paged generic-< or dereferencing paged bignums in IRQ context!
           (when (or (not (sys.int::fixnump dl))
                     (> dl now))
             (setf next-deadline dl)
             (return))
           (let ((timer (timer-list-pop-front queue)))
             (when (timer-cvar timer)
               (condition-notify (timer-cvar timer) t))
             (setf (event-state (timer-event timer)) t
                   woke t)
             ;; Release queue ownership with :RELEASE ordering AFTER publishing
             ;; event-state = T so ARM64/x86-64 readers see event-state = T.
             (setf (sys.int::atomic (timer-owner-queue timer) :release) nil)))))
    (values next-deadline woke)))

(defun beat-heartbeat (run-time-advance)
  (incf *run-time* run-time-advance)
  (wake-heartbeat-waiters)
  ;; Walk the timer list, waking timers that have expired.
  (expire-timer-queue *active-timers* *run-time*)
  (decay-lights run-time-advance))

(defun wait-for-heartbeat-unsleep-helper (arg)
  (declare (ignore arg))
  nil)

(defun wait-for-heartbeat ()
  (ensure-interrupts-enabled)
  (%call-on-wired-stack-without-interrupts
   (lambda (sp fp)
     (let ((self (current-thread)))
       (lock-wait-queue *heartbeat-wait-queue*)
       (push-wait-queue self *heartbeat-wait-queue*)
       (acquire-global-thread-lock)
       (unlock-wait-queue *heartbeat-wait-queue*)
       (setf (thread-wait-item self) *heartbeat-wait-queue*
             (thread-state self) :sleeping
             (thread-unsleep-helper self) #'wait-for-heartbeat-unsleep-helper)
       (platform-request-housekeeping 1000)
       (%reschedule-via-wired-stack sp fp)))
   nil))

(defun get-internal-real-time ()
  (+ (- (get-internal-run-time) *run-time-at-boot*)
     (* *boot-time* internal-time-units-per-second)))

(defun get-internal-run-time ()
  (platform-internal-run-time))

(defun safe-sleep (seconds)
  "Sleep in a supervisor-safe way, no allocations."
  (let ((wake-internal-time (+ (get-internal-run-time)
                               (ceiling (* seconds internal-time-units-per-second)))))
     (loop
        (when (>= (get-internal-run-time) wake-internal-time)
          (return))
        (wait-for-heartbeat))
     nil))

;;; Derived from SBCL 1.0.55's time code.
(defun leap-years-before (year)
  (let ((years (- year 1901)))
    (+ (- (truncate years 4)
          (truncate years 100))
       (truncate (+ years 300) 400))))

(defun encode-universal-time (second minute hour date month year &optional time-zone)
  (check-type second (mod 60))
  (check-type minute (mod 60))
  (check-type hour (mod 24))
  (check-type date (integer 1 31))
  (check-type month (integer 1 12))
  (check-type year (integer 1900))
  (check-type time-zone (or null rational))
  (unless time-zone (setf time-zone sys.int::*time-zone*))
  (let* ((days (+ (1- date)
                  (svref sys.int::*days-before-month* month)
                  (if (> month 2)
                      (leap-years-before (1+ year))
                      (leap-years-before year))
                  (* (- year 1900) 365)))
         (hours (+ hour (* days 24)))
         (time (+ second (* (+ minute (* (+ hours time-zone) 60)) 60))))
    time))

(defstruct (timer-queue
             (:area :wired))
  head
  tail
  (lock (place-spinlock-initializer))
  owner-cpu)

(defstruct (timer
             (:constructor %make-timer)
             (:area :wired))
  name
  (next :unlinked)
  (prev :unlinked)
  %deadline
  event
  cvar
  owner-queue)

(sys.int::defglobal *active-timers*)

(define-doubly-linked-list-helpers timer-list
    timer-next timer-prev
    timer-queue-head timer-queue-tail)

(defun dump-timer-queue (queue)
  (do-timer-list (timer queue)
    (with-page-fault-hook
        (()
         (debug-print-line "<truncated>")
         (abandon-page-fault))
      (debug-print-line "  " timer "/" (timer-name timer) " @ " (timer-%deadline timer)))))

(defun dump-active-timers ()
  (debug-print-line "Active timers: (current time is "
                    (if (boundp '*run-time*)
                        (get-internal-run-time)
                        "unbound")
                    ")")
  (platform-dump-active-timers))

(defun make-timer (&key name relative deadline)
  (when (and relative deadline)
    (error "Relative and deadline time specified"))
  (let ((timer (%make-timer :name name)))
    (setf (timer-event timer) (make-event :name timer))
    (when relative
      (timer-arm relative timer))
    (when deadline
      (timer-arm-absolute deadline timer))
    timer))

(defun timer-arm (seconds timer)
  "Arm TIMER to go off in approximately SECONDS seconds from now.
SECONDS must be a REAL.
This is a convienence function wrapping TIMER-ARM-ABSOLUTE."
  (timer-arm-absolute (truncate
                             (+ (* seconds internal-time-units-per-second)
                                (get-internal-run-time)))
                      timer))

(defun timer-deadline<= (a b)
  "Interrupt-safe <= on timer deadlines where any non-fixnum is a positive bignum (> 146,000 yrs).
Never calls paged generic-<= or dereferences paged bignums with interrupts disabled."
  (cond ((sys.int::fixnump a)
         (if (sys.int::fixnump b)
             (<= a b)
             t))
        (t nil)))

(defun timer-insert-sorted-locked (timer queue)
  (let ((dl (timer-%deadline timer)))
    (do-timer-list (other queue
                          (timer-list-push-back timer queue))
      (when (timer-deadline<= dl (timer-%deadline other))
        (timer-list-insert-before timer other queue)
        (return)))))

(defun timer-unlink-locked (timer queue)
  (when (timer-%deadline timer)
    (setf (event-state (timer-event timer)) nil)
    (when (timer-list-linked-p timer)
      (timer-list-remove timer queue))
    (setf (timer-%deadline timer) nil)))

(defun timer-arm-absolute (internal-run-time timer)
  "Configure TIMER to go off at INTERNAL-RUN-TIME.
This is an absolute time specified in integer internal time units.
The current internal run time can be fetched with GET-INTERNAL-RUN-TIME."
  (check-type internal-run-time integer)
  (check-type timer timer)
  ;; Resolve negative bignums while interrupts/paging are enabled so any non-fixnum
  ;; inside SAFE-WITHOUT-INTERRUPTS is guaranteed to be a far-future positive bignum.
  (when (and (not (sys.int::fixnump internal-run-time))
             (minusp internal-run-time))
    (setf internal-run-time 0))
  (safe-without-interrupts (internal-run-time timer)
    (let ((local-q (platform-local-timer-queue))
          (need-rearm nil))
      (loop
         (let ((cur-q (sys.int::atomic (timer-owner-queue timer) :acquire)))
           (cond
             ;; Transiently claimed by a concurrent unlinked disarm/arm: spin briefly.
             ((eql cur-q :busy)
              (sys.int::cpu-relax))
             ;; Fast path 1: timer already owned by this CPU's local queue.
             ((eql cur-q local-q)
              (with-place-spinlock ((timer-queue-lock local-q))
                (when (eql (sys.int::atomic (timer-owner-queue timer) :acquire) local-q)
                  (let ((was-head (and (not (timer-list-empty-p local-q))
                                       (eql timer (timer-queue-head local-q)))))
                    (timer-unlink-locked timer local-q)
                    (setf (timer-%deadline timer) internal-run-time)
                    (cond ((or (not (sys.int::fixnump internal-run-time))
                               (> internal-run-time (get-internal-run-time)))
                           (timer-insert-sorted-locked timer local-q)
                           (when (or was-head (eql timer (timer-queue-head local-q)))
                             (setf need-rearm t)))
                          (t
                           (setf (event-state (timer-event timer)) t)
                           (setf (sys.int::atomic (timer-owner-queue timer) :release) nil)
                           (when was-head
                             (setf need-rearm t)))))
                  (return))))
             ;; Fast path 2: timer is unlinked; claim directly onto this CPU's local queue.
             ((null cur-q)
              (with-place-spinlock ((timer-queue-lock local-q))
                (when (eql (sys.int::cas (timer-owner-queue timer) nil local-q) nil)
                  (setf (event-state (timer-event timer)) nil
                        (timer-%deadline timer) internal-run-time)
                  (cond ((or (not (sys.int::fixnump internal-run-time))
                             (> internal-run-time (get-internal-run-time)))
                         (timer-insert-sorted-locked timer local-q)
                         (when (eql timer (timer-queue-head local-q))
                           (setf need-rearm t)))
                        (t
                         (setf (event-state (timer-event timer)) t)
                         (setf (sys.int::atomic (timer-owner-queue timer) :release) nil)))
                  (return))))
             ;; Remote re-arm: unlink under cur-q's lock while holding :busy so a
             ;; concurrent timer-disarm-absolute never sees a transient NIL gap.
             (t
              (let ((claimed-busy nil))
                (with-place-spinlock ((timer-queue-lock cur-q))
                  (when (eql (sys.int::atomic (timer-owner-queue timer) :acquire) cur-q)
                    (timer-unlink-locked timer cur-q)
                    (setf (sys.int::atomic (timer-owner-queue timer) :release) :busy
                          claimed-busy t)))
                (when claimed-busy
                  (with-place-spinlock ((timer-queue-lock local-q))
                    (setf (event-state (timer-event timer)) nil
                          (timer-%deadline timer) internal-run-time)
                    (cond ((or (not (sys.int::fixnump internal-run-time))
                               (> internal-run-time (get-internal-run-time)))
                           (timer-insert-sorted-locked timer local-q)
                           (setf (sys.int::atomic (timer-owner-queue timer) :release) local-q)
                           (when (eql timer (timer-queue-head local-q))
                             (setf need-rearm t)))
                          (t
                           (setf (event-state (timer-event timer)) t)
                           (setf (sys.int::atomic (timer-owner-queue timer) :release) nil))))
                  (return)))))))
      (when need-rearm
        (platform-rearm-local-timer-wheel))))
  (values))

(defun convert-deadline-to-remaining-time (deadline)
  (/ (max 0 (- deadline (get-internal-run-time)))
     internal-time-units-per-second))

(defun timer-disarm-absolute (timer)
  "Reset TIMER back to its a disarmed state.
Returns the TIMER's old deadline if was armed or NIL if it was disarmed."
  (check-type timer timer)
  (safe-without-interrupts (timer)
    (let ((local-q (platform-local-timer-queue))
          (old-deadline nil)
          (rearm-local nil))
      (loop
         (let ((cur-q (sys.int::atomic (timer-owner-queue timer) :acquire)))
           (cond
             ((eql cur-q :busy)
              (sys.int::cpu-relax))
             ((null cur-q)
              (when (eql (sys.int::cas (timer-owner-queue timer) nil :busy) nil)
                (setf old-deadline (timer-%deadline timer))
                (when old-deadline
                  (setf (event-state (timer-event timer)) nil
                        (timer-%deadline timer) nil))
                (setf (sys.int::atomic (timer-owner-queue timer) :release) nil)
                (return)))
             (t
              (with-place-spinlock ((timer-queue-lock cur-q))
                (when (eql (sys.int::atomic (timer-owner-queue timer) :acquire) cur-q)
                  (let ((was-head (and (eql cur-q local-q)
                                       (not (timer-list-empty-p cur-q))
                                       (eql timer (timer-queue-head cur-q)))))
                    (setf old-deadline (timer-%deadline timer))
                    (timer-unlink-locked timer cur-q)
                    (setf (sys.int::atomic (timer-owner-queue timer) :release) nil)
                    (when was-head
                      (setf rearm-local t)))
                  (return)))))))
      (when rearm-local
        (platform-rearm-local-timer-wheel))
      old-deadline)))

(defun timer-disarm (timer)
  "Reset TIMER back to its a disarmed state.
Returns the number of seconds remaining if was armed or NIL if it was disarmed.
This function may cons."
  (let ((deadline (timer-disarm-absolute timer)))
    (when deadline
      (convert-deadline-to-remaining-time deadline))))

(defun timer-remaining (timer)
  "Returns the number of seconds remaining if TIMER is armed or NIL if it is disarmed."
  (let ((deadline (timer-deadline timer)))
    (when deadline
      (convert-deadline-to-remaining-time deadline))))

(defun timer-deadline (timer)
  "Returns TIMER's internal run time deadline if is armed or NIL if it is disarmed."
  (timer-%deadline timer))

(defun timer-wait (timer)
  "Wait until TIMER's deadline has passed.
Will wait forever if TIMER has not been armed."
  (event-wait (timer-event timer)))

(defun timer-expired-p (timer)
  (event-state (timer-event timer)))

(sys.int::defglobal *timer-pool*
    (make-object-pool '*timer-pool* 1000
                      #'timer-next #'(setf timer-next)))

(defun push-timer-pool (timer)
  (timer-disarm-absolute timer) ; don't cons
  (setf (timer-name timer) 'pooled-timer)
  (object-pool-push *timer-pool* timer))

(defun pop-timer-pool ()
  (let ((timer (object-pool-pop *timer-pool*)))
    (cond (timer
           ;; This field is also used as the pool link.
           (setf (timer-next timer) :unlinked)
           timer)
          (t
           (make-timer :name 'pooled-timer)))))

(defmacro with-timer ((timer &key relative absolute name) &body body)
  "Allocate & arm a timer from the timer pool."
  (when (and relative absolute)
    (error "Both relative and absolute times supplied"))
  (let ((timer-actual (gensym "TIMER")))
    `(let ((,timer-actual (pop-timer-pool)))
       (setf (timer-name ,timer-actual) ,(or name `',timer))
       (unwind-protect
            (progn
              ,(when relative
                 `(timer-arm ,relative ,timer-actual))
              ,(when absolute
                 `(timer-arm-absolute ,absolute ,timer-actual))
              (let ((,timer ,timer-actual)) ,@body))
         (push-timer-pool ,timer-actual)))))

(defun timer-sleep (timer seconds)
  "Like SLEEP, but uses a pre-allocated timer."
  (check-type seconds (real 0))
  (unwind-protect
       (progn
         (timer-arm seconds timer)
         (timer-wait timer))
    (timer-disarm-absolute timer)) ; don't cons
  nil)

(defun sleep (seconds)
  (check-type seconds (real 0))
  (with-timer (sleep :relative seconds)
    (timer-wait sleep))
  nil)

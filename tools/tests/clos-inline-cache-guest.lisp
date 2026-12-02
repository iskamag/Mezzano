;;;; Guest regressions for inline-cache storage safety, invalidation, and publication.

(defpackage :clos-inline-cache-test
  (:use :cl))

(in-package :clos-inline-cache-test)

(defvar *supersede-target* nil)

(defclass ic-small ()
  ((only :initarg :only :initform :safe :accessor ic-only)))

(defun ic-supersede-pred (x)
  (when *supersede-target*
    (let ((target *supersede-target*))
      (setf *supersede-target* nil)
      (change-class target 'ic-small :only :untouched)
      (mezzano.extensions:gc :full t)))
  (integerp x))

(defclass ic-big ()
  ((a :initarg :a :initform 1 :accessor ic-a)
   (b :initarg :b :initform 2 :accessor ic-b)
   (c :initarg :c :initform 3 :type (satisfies ic-supersede-pred) :accessor ic-c)))

(defclass ic-base ()
  ((x :initarg :x :initform 10 :accessor ic-x)))

(defclass ic-sub (ic-base)
  ((y :initarg :y :initform 20)))

(defclass ic-fn ()
  ((slot :initarg :slot :initform :fn-val :accessor ic-fn-slot))
  (:metaclass mezzano.clos:funcallable-standard-class))

(defclass ic-missing () ())

(defun call-ic-c-writer (val obj)
  (setf (ic-c obj) val))

(defun call-ic-x-reader (obj)
  (ic-x obj))

(defun call-ic-fn-reader (obj)
  (ic-fn-slot obj))

(defun call-ic-fn-writer (val obj)
  (setf (ic-fn-slot obj) val))

(defun test-writer-supersession-safety ()
  ;; Populate inline cache for (setf ic-c) on ic-big, then trigger change-class + GC
  ;; inside the slot typecheck predicate. Must not corrupt ic-small's slot!
  (let ((warm (make-instance 'ic-big))
        (victim (make-instance 'ic-big)))
    (call-ic-c-writer 11 warm)
    (assert (eql (ic-c warm) 11))
    (let ((*supersede-target* victim))
      (call-ic-c-writer 99 victim))
    (assert (typep victim 'ic-small))
    (assert (eq (ic-only victim) :untouched))))

(defun test-class-redefinition-invalidation ()
  (let ((obj (make-instance 'ic-sub :x :initial)))
    (assert (eq (call-ic-x-reader obj) :initial))
    (assert (eq (call-ic-x-reader obj) :initial))
    ;; Redefine ic-sub so slot X moves after a newly prepended slot.
    (eval '(defclass ic-sub (ic-base)
             ((z :initform :inserted)
              (y :initarg :y :initform 20))))
    ;; Must migrate/read the right slot, not stale offset!
    (assert (eq (call-ic-x-reader obj) :initial))
    ;; Restore original definition.
    (eval '(defclass ic-sub (ic-base)
             ((y :initarg :y :initform 20))))))

(defun test-funcallable-standard-class-header ()
  (let ((fn (make-instance 'ic-fn :slot :alpha)))
    (assert (eq (call-ic-fn-reader fn) :alpha))
    (assert (eq (call-ic-fn-reader fn) :alpha))
    (call-ic-fn-writer :beta fn)
    (assert (eq (call-ic-fn-reader fn) :beta))))

(defun test-missing-slot-writer-does-not-crash-or-hijack ()
  ;; Attach a standard-writer-method to ic-missing (which lacks slot X), ensure
  ;; inline-cache-fast-writer does not crash on NIL effective-slot and does not
  ;; hijack calls for ic-base.
  (let* ((gf (ensure-generic-function 'ic-missing-writer :lambda-list '(val obj)))
         (base-cls (find-class 'ic-base))
         (miss-cls (find-class 'ic-missing))
         (slot-def (find 'x (mezzano.clos:class-direct-slots base-cls)
                         :key #'mezzano.clos:slot-definition-name))
         (caller (compile nil '(lambda (v o) (ic-missing-writer v o)))))
    (dolist (m (copy-list (mezzano.clos:generic-function-methods gf)))
      (mezzano.clos:remove-method gf m))
    (mezzano.clos:add-method
     gf (make-instance 'mezzano.clos:standard-writer-method
                       :lambda-list '(val obj) :qualifiers '()
                       :specializers (list (find-class 't) miss-cls)
                       :slot-definition slot-def
                       :fast-function (lambda (m n)
                                        (declare (ignore m n))
                                        (lambda (v o) (setf (slot-value o 'x) v)))))
    (mezzano.clos:add-method
     gf (make-instance 'mezzano.clos:standard-method
                       :lambda-list '(val obj) :qualifiers '()
                       :specializers (list (find-class 't) base-cls)
                       :function (lambda (args next)
                                   (declare (ignore args next))
                                   :custom-base)))
    (let ((missing-errored nil))
      (handler-case
          (funcall caller 1 (make-instance miss-cls))
        (error () (setf missing-errored t)))
      (assert missing-errored))
    ;; Calling with ic-base must still invoke its custom method, not (setf slot-value)!
    (assert (eq (funcall caller 1 (make-instance base-cls)) :custom-base))))

(defun test-populate-inline-cache-publication-race ()
  (let* ((gf (ensure-generic-function 'ic-race-gf :lambda-list '(x)))
         (cls (find-class 'ic-base))
         (obj (make-instance cls))
         (caller (compile nil '(lambda (o) (ic-race-gf o))))
         (reached (mezzano.supervisor:make-event :name "ic-reached"))
         (release (mezzano.supervisor:make-event :name "ic-release"))
         (paused nil)
         (worker-error nil))
    (dolist (m (copy-list (mezzano.clos:generic-function-methods gf)))
      (mezzano.clos:remove-method gf m))
    (mezzano.clos:add-method
     gf (make-instance 'mezzano.clos:standard-method
                       :lambda-list '(x) :qualifiers '()
                       :specializers (list cls)
                       :function (lambda (args next) (declare (ignore args next)) :old-ic)))
    (let ((worker
            (mezzano.supervisor:make-thread
             (lambda ()
               (let ((mezzano.clos::*gf-publication-hook*
                       (lambda (hook-gf kind)
                         (when (and (eq hook-gf gf)
                                    (eq kind :inline-cache)
                                    (not paused))
                           (setf paused t)
                           (setf (mezzano.supervisor:event-state reached) t)
                           (mezzano.supervisor:event-wait release)))))
                 (handler-case
                     (funcall caller obj)
                   (error (e) (setf worker-error e)))))
             :name "ic-pub-worker")))
      (mezzano.supervisor:event-wait reached)
      (unwind-protect
           (mezzano.clos:add-method
            gf (make-instance 'mezzano.clos:standard-method
                              :lambda-list '(x) :qualifiers '()
                              :specializers (list cls)
                              :function (lambda (args next) (declare (ignore args next)) :new-ic)))
        (setf (mezzano.supervisor:event-state release) t)
        (mezzano.supervisor:thread-join worker))
      (when worker-error (error "Worker error: ~A" worker-error))
      (assert paused)
      (dotimes (i 5)
        (assert (eq (funcall caller obj) :new-ic))))))

(defun test-weak-dependents ()
  (let* ((gf (ensure-generic-function 'ic-dep-test :lambda-list '(x)))
         (dep (list :dependent))
         (seen nil))
    (mezzano.clos:add-dependent gf dep :weak t)
    (mezzano.clos:map-dependents gf (lambda (d) (when (eq d dep) (setf seen t))))
    (assert seen)
    (mezzano.clos:remove-dependent gf dep)))

(defun run-all ()
  (test-writer-supersession-safety)
  (test-class-redefinition-invalidation)
  (test-funcallable-standard-class-header)
  (test-missing-slot-writer-does-not-crash-or-hijack)
  (test-populate-inline-cache-publication-race)
  (test-weak-dependents)
  (format t "CLOS INLINE CACHE PASS: 6 checks passed.~%")
  t)

(run-all)

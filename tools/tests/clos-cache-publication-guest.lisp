;;;; Deterministic CLOS cache publication concurrency regressions.
;;;; Run inside a Mezzano guest image.

(defpackage :clos-cache-publication-test
  (:use :cl))

(in-package :clos-cache-publication-test)

(defclass pub-box ()
  ((val :initarg :val :initform :slot-val)))

(defclass pub-other ()
  ((val :initarg :val :initform :other-val)))

(defun run-interleaving (gf expected-kind worker-fn mutate-fn)
  (let* ((reached (mezzano.supervisor:make-event :name "pub-reached"))
         (release (mezzano.supervisor:make-event :name "pub-release"))
         (worker-result nil)
         (worker-error nil)
         (paused nil)
         (worker nil))
    (setf worker
          (mezzano.supervisor:make-thread
           (lambda ()
             (let ((mezzano.clos::*gf-publication-hook*
                     (lambda (hook-gf kind)
                       (when (and (eq hook-gf gf)
                                  (eq kind expected-kind)
                                  (not paused))
                         (setf paused t)
                         (setf (mezzano.supervisor:event-state reached) t)
                         (mezzano.supervisor:event-wait release)))))
               (handler-case
                   (setf worker-result (funcall worker-fn))
                 (error (e)
                   (setf worker-error e)))))
           :name (format nil "pub-worker-~A" expected-kind)))
    (mezzano.supervisor:event-wait reached)
    (unwind-protect
         (funcall mutate-fn)
      (setf (mezzano.supervisor:event-state release) t)
      (mezzano.supervisor:thread-join worker))
    (when worker-error
      (error "Worker failed for ~S: ~A" expected-kind worker-error))
    (assert paused () "Hook did not fire for ~S" expected-kind)
    worker-result))

(defun test-reader-detached-table ()
  (let* ((gf (ensure-generic-function 'pub-reader-test :lambda-list '(x)))
         (cls (find-class 'pub-box))
         (other-cls (find-class 'pub-other))
         (box (make-instance cls :val :old-slot))
         (other (make-instance other-cls :val :other-slot)))
    (dolist (m (copy-list (mezzano.clos:generic-function-methods gf)))
      (mezzano.clos:remove-method gf m))
    (let* ((slot-def (find 'val (mezzano.clos:class-direct-slots cls)
                           :key #'mezzano.clos:slot-definition-name))
           (reader (make-instance 'mezzano.clos:standard-reader-method
                                  :lambda-list '(x)
                                  :qualifiers '()
                                  :specializers (list cls)
                                  :slot-definition slot-def
                                  :fast-function (lambda (m n)
                                                   (declare (ignore m n))
                                                   (lambda (x) (slot-value x 'val))))))
      (mezzano.clos:add-method gf reader))
    ;; Prime :never-called -> reader discriminator using OTHER-CLS? No, add reader on OTHER-CLS too
    ;; so the GF is in :reader mode while CLS still misses.
    (let* ((slot-def (find 'val (mezzano.clos:class-direct-slots other-cls)
                           :key #'mezzano.clos:slot-definition-name))
           (reader2 (make-instance 'mezzano.clos:standard-reader-method
                                   :lambda-list '(x)
                                   :qualifiers '()
                                   :specializers (list other-cls)
                                   :slot-definition slot-def
                                   :fast-function (lambda (m n)
                                                    (declare (ignore m n))
                                                    (lambda (x) (slot-value x 'val))))))
      (mezzano.clos:add-method gf reader2))
    (assert (eq (funcall gf other) :other-slot))
    (let ((old-table (mezzano.clos::classes-to-emf-table gf)))
      (assert (mezzano.clos::single-dispatch-emf-table-p old-table))
      (run-interleaving
       gf :reader-entry
       (lambda () (funcall gf box))
       (lambda ()
         (let ((new-method (make-instance 'mezzano.clos:standard-method
                                          :lambda-list '(x)
                                          :qualifiers '()
                                          :specializers (list cls)
                                          :function (lambda (args next)
                                                      (declare (ignore args next))
                                                      :new-reader))))
           (mezzano.clos:add-method gf new-method))))
      ;; Detached table must stay empty and never be repopulated.
      (assert (zerop (mezzano.clos::single-dispatch-emf-table-count old-table)))
      (assert (null (mezzano.clos::single-dispatch-emf-entry old-table cls)))
      (dotimes (i 5)
        (assert (eq (funcall gf box) :new-reader))))))

(defun test-1-effective-replaced-and-reused-table ()
  (let* ((gf (ensure-generic-function 'pub-1eff-test :lambda-list '(x)))
         (cls (find-class 'pub-box))
         (other-cls (find-class 'pub-other))
         (box (make-instance cls))
         (other (make-instance other-cls)))
    (dolist (m (copy-list (mezzano.clos:generic-function-methods gf)))
      (mezzano.clos:remove-method gf m))
    (mezzano.clos:add-method
     gf (make-instance 'mezzano.clos:standard-method
                       :lambda-list '(x) :qualifiers '()
                       :specializers (list other-cls)
                       :function (lambda (args next) (declare (ignore args next)) :other)))
    (mezzano.clos:add-method
     gf (make-instance 'mezzano.clos:standard-method
                       :lambda-list '(x) :qualifiers '()
                       :specializers (list cls)
                       :function (lambda (args next) (declare (ignore args next)) :old-1eff)))
    ;; Prime 1-effective discriminator with OTHER so CLS misses.
    (assert (eq (funcall gf other) :other))
    ;; Case B1: replace method (new table published).
    (let ((old-table (mezzano.clos::classes-to-emf-table gf)))
      (run-interleaving
       gf :1-effective-entry
       (lambda () (funcall gf box))
       (lambda ()
         (mezzano.clos:add-method
          gf (make-instance 'mezzano.clos:standard-method
                            :lambda-list '(x) :qualifiers '()
                            :specializers (list cls)
                            :function (lambda (args next) (declare (ignore args next)) :new-1eff)))))
      (assert (zerop (mezzano.clos::single-dispatch-emf-table-count old-table)))
      (dotimes (i 5)
        (assert (eq (funcall gf box) :new-1eff))))
    ;; Case B2: reset table in-place without replacing the table object.
    (mezzano.clos::reset-gf-emf-table gf)
    (let ((same-table (mezzano.clos::classes-to-emf-table gf)))
      (run-interleaving
       gf :1-effective-entry
       (lambda () (funcall gf box))
       (lambda ()
         (mezzano.clos::reset-gf-emf-table gf)))
      (assert (eq same-table (mezzano.clos::classes-to-emf-table gf)))
      (assert (null (mezzano.clos::single-dispatch-emf-entry same-table cls)))
      (dotimes (i 5)
        (assert (eq (funcall gf box) :new-1eff))))))

(defun test-unspecialized-emfun-publication ()
  (let ((gf (ensure-generic-function 'pub-unspec-test :lambda-list '(x))))
    (dolist (m (copy-list (mezzano.clos:generic-function-methods gf)))
      (mezzano.clos:remove-method gf m))
    (mezzano.clos:add-method
     gf (make-instance 'mezzano.clos:standard-method
                       :lambda-list '(x) :qualifiers '()
                       :specializers (list (find-class 't))
                       :function (lambda (args next) (declare (ignore args next)) :old-unspec)))
    (run-interleaving
     gf :unspecialized-emfun
     (lambda () (funcall gf 123))
     (lambda ()
       (mezzano.clos:add-method
        gf (make-instance 'mezzano.clos:standard-method
                          :lambda-list '(x) :qualifiers '()
                          :specializers (list (find-class 't))
                          :function (lambda (args next) (declare (ignore args next)) :new-unspec)))))
    (dotimes (i 5)
      (assert (eq (funcall gf 123) :new-unspec)))))

(defun test-multi-dispatch-emf-cache ()
  (let* ((gf (ensure-generic-function 'pub-multi-test :lambda-list '(x y)))
         (cls (find-class 'pub-box))
         (other-cls (find-class 'pub-other))
         (box (make-instance cls))
         (other (make-instance other-cls)))
    (dolist (m (copy-list (mezzano.clos:generic-function-methods gf)))
      (mezzano.clos:remove-method gf m))
    (mezzano.clos:add-method
     gf (make-instance 'mezzano.clos:standard-method
                       :lambda-list '(x y) :qualifiers '()
                       :specializers (list cls other-cls)
                       :function (lambda (args next) (declare (ignore args next)) :old-multi)))
    (mezzano.clos:add-method
     gf (make-instance 'mezzano.clos:standard-method
                       :lambda-list '(x y) :qualifiers '()
                       :specializers (list other-cls cls)
                       :function (lambda (args next) (declare (ignore args next)) :other-multi)))
    ;; Prime n-effective discriminator.
    (assert (eq (funcall gf other box) :other-multi))
    (run-interleaving
     gf :emf-cache-entry
     (lambda () (funcall gf box other))
     (lambda ()
       (mezzano.clos:add-method
        gf (make-instance 'mezzano.clos:standard-method
                          :lambda-list '(x y) :qualifiers '()
                          :specializers (list cls other-cls)
                          :function (lambda (args next) (declare (ignore args next)) :new-multi)))))
    (dotimes (i 5)
      (assert (eq (funcall gf box other) :new-multi)))))

(defun test-map-fast-class-hash-table-single-entry ()
  (let ((table (mezzano.clos::make-fast-class-hash-table))
        (cls (find-class 'pub-box))
        (seen '()))
    (setf (mezzano.clos::fast-class-hash-table-entry table cls) :only-val)
    (mezzano.clos::map-fast-class-hash-table
     (lambda (k v) (push (cons k v) seen))
     table)
    (assert (equal seen (list (cons cls :only-val))))))

(defun run-all ()
  (test-reader-detached-table)
  (test-1-effective-replaced-and-reused-table)
  (test-unspecialized-emfun-publication)
  (test-multi-dispatch-emf-cache)
  (test-map-fast-class-hash-table-single-entry)
  (format t "CLOS CACHE PUBLICATION PASS: 5 checks passed.~%")
  t)

(run-all)

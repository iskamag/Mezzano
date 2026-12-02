(in-package :mezzano.clos)

;;;; Generic-Function caching machinery.
;;;;
;;;; This currently specializes on 3 different styles of call:
;;;; 1) 1-effective dispatch.
;;;; 2) Reader methods.
;;;; 3) Writer methods.
;;;;
;;;; There are significant limitations, EQL specializers are not supported.
;;;; This only applies to exactly Standard-Generic-Functions, since subclasses
;;;; may override the dispatch mechanism. Any cache-miss will drop back to
;;;; the ordinary dispatch path, there's no profiling or polymorphic caching.
;;;; Dispatch arguments must also subclasses of Standard-Object
;;;;
;;;; Future directions will be to separate the cache dispatch machinery (as in
;;;; testing for cache hit) from the actual operation (emfun, read, write),
;;;; and compiling general purpose cache methods for various different combinations.
;;;; This will also allow type testing of builtin classes (instead of requring
;;;; instances)

(defparameter *enable-generic-function-inline-caching* t
  "Configure if inline caches attempt to optimize generic dispatch.

This does not control if inline caches are generated or not in compiled
code, it's a runtime flag that turns cache participation on or off.")

(defun inline-cache-known-header (class)
  (mezzano.runtime::%make-instance-header
   (class-layout class)
   (if (typep class 'funcallable-standard-class)
       sys.int::+object-tag-funcallable-instance+
       sys.int::+object-tag-instance+)))

(defun inline-cache-fast-reader (inline-cache gf class slot-definition)
  (let* ((slot-name (slot-definition-name slot-definition))
         (effective-slot (find slot-name (safe-class-slots class)
                               :key #'safe-slot-definition-name))
         (known-header (inline-cache-known-header class)))
    (cond (effective-slot
           (let ((location (safe-slot-definition-location effective-slot))
                 (unbound-value *secret-unbound-value*))
             (if (consp location)
                 ;; Class-allocation cell
                 (lambda (instance)
                   (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                       (let ((storage (sys.int::%instance-storage instance)))
                         (cond ((sys.int::%fast-storage-layout-eq-p storage known-header)
                                (let ((value (cdr location)))
                                  (if (eq unbound-value value)
                                      (values (slot-unbound
                                               (class-of instance)
                                               instance
                                               (car location)))
                                      value)))
                               (t
                                (inline-cache-miss inline-cache gf instance))))
                       (inline-cache-miss inline-cache gf instance)))
                 ;; inline cell
                 (let ((index (mezzano.runtime::location-offset-t location)))
                   (lambda (instance)
                     (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                         (let ((storage (sys.int::%instance-storage instance)))
                           (cond ((sys.int::%fast-storage-layout-eq-p storage known-header)
                                  (let ((value (sys.int::%storage-ref-t storage index)))
                                    (if (eq unbound-value value)
                                        (values (slot-unbound
                                                 (class-of instance)
                                                 instance
                                                 slot-name))
                                        value)))
                                 (t
                                  (inline-cache-miss inline-cache gf instance))))
                         (inline-cache-miss inline-cache gf instance)))))))
          (t
           ;; Slot not present on CLASS: guard on KNOWN-HEADER so other classes still dispatch via GF.
           (lambda (instance)
             (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                 (let ((storage (sys.int::%instance-storage instance)))
                   (if (sys.int::%fast-storage-layout-eq-p storage known-header)
                       (slot-value instance slot-name)
                       (inline-cache-miss inline-cache gf instance)))
                 (inline-cache-miss inline-cache gf instance)))))))

(defun inline-cache-fast-writer (inline-cache gf class slot-definition)
  (let* ((slot-name (slot-definition-name slot-definition))
         (effective-slot (find slot-name (safe-class-slots class)
                               :key #'safe-slot-definition-name))
         (known-header (inline-cache-known-header class)))
    (cond (effective-slot
           (let ((location (safe-slot-definition-location effective-slot))
                 (typecheck (safe-slot-definition-typecheck effective-slot))
                 (type (safe-slot-definition-type effective-slot)))
             (if (consp location)
                 ;; Class-allocation cell
                 (lambda (new-value instance)
                   (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                       (let ((storage (sys.int::%instance-storage instance)))
                         (cond ((sys.int::%fast-storage-layout-eq-p storage known-header)
                                (when (and typecheck (not (funcall typecheck new-value)))
                                  (error 'type-error
                                         :datum new-value
                                         :expected-type type))
                                (setf (cdr location) new-value))
                               (t
                                (inline-cache-miss inline-cache gf new-value instance))))
                       (inline-cache-miss inline-cache gf new-value instance)))
                 ;; inline cell
                 (let ((index (mezzano.runtime::location-offset-t location)))
                   (lambda (new-value instance)
                     (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                         (let ((storage (sys.int::%instance-storage instance)))
                           (cond ((sys.int::%fast-storage-layout-eq-p storage known-header)
                                  (when (and typecheck (not (funcall typecheck new-value)))
                                    (error 'type-error
                                           :datum new-value
                                           :expected-type type))
                                  (setf (sys.int::%storage-ref-t storage index) new-value))
                                 (t
                                  (inline-cache-miss inline-cache gf new-value instance))))
                         (inline-cache-miss inline-cache gf new-value instance)))))))
          (t
           ;; Slot not present on CLASS: guard on KNOWN-HEADER so other classes still dispatch via GF.
           (lambda (new-value instance)
             (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                 (let ((storage (sys.int::%instance-storage instance)))
                   (if (sys.int::%fast-storage-layout-eq-p storage known-header)
                       (setf (slot-value instance slot-name) new-value)
                       (inline-cache-miss inline-cache gf new-value instance)))
                 (inline-cache-miss inline-cache gf new-value instance)))))))

(defun inline-cache-fast-1-effective (inline-cache gf emfun argument-offset known-class)
  ;; Generate specialized dispatch functions for various combinations of
  ;; arguments.
  (macrolet ((gen-one (index n-required restp)
               (let ((req-args (loop
                                 for i below n-required
                                 collect (gensym)))
                     (rest-arg (when restp
                                 (gensym))))
                 `(when (and (eql ',index argument-offset)
                             (eql (length (gf-required-arglist gf)) ',n-required)
                             (or (and ',restp (or (gf-optional-arglist gf)
                                                  (gf-rest-arg-p gf)))
                                 (and (not ',restp) (not (or (gf-optional-arglist gf)
                                                             (gf-rest-arg-p gf))))))
                    (lambda (,@req-args ,@(if rest-arg
                                              `(&rest ,rest-arg)
                                              '()))
                      (declare (sys.int::lambda-name (1-effective-inline-cache ,index ,n-required ,restp))
                               ,@(if rest-arg
                                     `((dynamic-extent ,rest-arg))
                                     `()))
                      (block nil
                        (locally
                            (declare (optimize speed (safety 0))
                                     (type function emfun))
                          (cond ((and (sys.int::%value-has-tag-p ,(nth index req-args) sys.int::+tag-object+)
                                      (sys.int::%fast-instance-layout-eq-p ,(nth index req-args) known-header))
                                 ,(if rest-arg
                                      `(apply emfun ,@req-args ,rest-arg)
                                      `(funcall emfun ,@req-args)))
                                (t
                                 ,(if rest-arg
                                      `(apply #'inline-cache-miss inline-cache gf ,@req-args ,rest-arg)
                                      `(inline-cache-miss inline-cache gf ,@req-args))))))))))
             (gen-all ()
               `(or
                 ,@(loop
                     for idx from 0 below 5
                     appending
                     (loop
                       for req from 1 to 5
                       collect `(gen-one ,idx ,req nil)
                       collect `(gen-one ,idx ,req t))))))
    (let ((known-header (inline-cache-known-header known-class)))
      (or (gen-all)
          (lambda (&rest args)
            (declare (dynamic-extent args))
            (let* ((arg (nth argument-offset args)))
              (cond ((eq (class-of arg) known-class)
                     (apply emfun args))
                    (t
                     (apply #'inline-cache-miss inline-cache gf args)))))))))

(defparameter *in-populate-inline-cache* nil)

(defun make-unpopulated-inline-cache-thunk (inline-cache gf)
  (lambda (&rest args)
    (apply #'populate-inline-cache inline-cache gf args)
    (apply gf args)))

(defun reset-inline-cache (gf inline-cache)
  (let ((state (gf-publication-state gf))
        (thunk (make-unpopulated-inline-cache-thunk inline-cache gf)))
    (mezzano.supervisor:with-mutex ((gf-publication-state-lock state))
      (incf (gf-publication-state-epoch state))
      (set-funcallable-instance-function inline-cache thunk))))

(defun invalidate-gf-inline-caches (gf)
  (safe-map-dependents
   gf
   (lambda (dep)
     (when (typep dep 'mezzano.runtime::inline-cache)
       (reset-inline-cache gf dep)))))

(setf *gf-inline-cache-invalidator* #'invalidate-gf-inline-caches)

(defun publish-inline-cache-function (gf epoch inline-cache fn)
  (invoke-gf-publication-hook gf :inline-cache)
  (let ((state (gf-publication-state gf)))
    (mezzano.supervisor:with-mutex ((gf-publication-state-lock state))
      (when (eql (gf-publication-state-epoch state) epoch)
        (set-funcallable-instance-function inline-cache fn)
        t))))

(defun populate-inline-cache (inline-cache gf &rest args)
  (when *in-populate-inline-cache*
    (return-from populate-inline-cache))
  (let ((*in-populate-inline-cache* t)
        (classes (mapcar #'class-of (required-portion gf args))))
    (dolist (c classes)
      (register-redefinition-flusher gf c))
    (multiple-value-bind (epoch)
        (gf-publication-snapshot gf)
      ;; Figure out what kind of type checking to do.
      ;; This basically mirrors the existing dispatch but tries to be more clever
      ;; because we have more information (we know the exact values of the arguments).
      (multiple-value-bind (single-dispatch-p argument-offset)
          (generic-function-single-dispatch-p gf)
        (let* ((tracep (safe-generic-function-trace-p gf))
               (class (and argument-offset (nth argument-offset classes))))
          (multiple-value-bind (applicable-methods validp)
              (std-compute-applicable-methods-using-classes gf classes)
            (let ((emfun (if applicable-methods
                             (std-compute-effective-method-function
                              gf applicable-methods)
                             (lambda (&rest args)
                               (apply #'no-applicable-method gf args)))))
              (let ((fast-fn
                      (cond ((and applicable-methods
                                  validp
                                  (not tracep)
                                  single-dispatch-p
                                  (every 'primary-method-p applicable-methods)
                                  (eql (class-of (first applicable-methods))
                                       *the-class-standard-reader-method*)
                                  (std-class-instance-p class))
                             ;; Reader method.
                             (inline-cache-fast-reader
                              inline-cache gf class
                              (accessor-method-slot-definition
                               (first applicable-methods))))
                            ((and applicable-methods
                                  validp
                                  (not tracep)
                                  single-dispatch-p
                                  (every 'primary-method-p applicable-methods)
                                  (eql (class-of (first applicable-methods))
                                       *the-class-standard-writer-method*)
                                  (std-class-instance-p class))
                             ;; Writer method, use a fast accessor.
                             (inline-cache-fast-writer
                              inline-cache gf class
                              (accessor-method-slot-definition
                               (first applicable-methods))))
                            ((and applicable-methods
                                  validp
                                  (not tracep)
                                  single-dispatch-p
                                  (std-class-instance-p class))
                             ;; 1-effective dispatch
                             (inline-cache-fast-1-effective
                              inline-cache gf emfun argument-offset class))
                            (t
                             ;; otherwise punt
                             gf))))
                (publish-inline-cache-function gf epoch inline-cache fast-fn)))))))))

(defun inline-cache-miss (inline-cache gf &rest args)
  ;; Give up, call the function directly.
  (set-funcallable-instance-function inline-cache gf)
  (apply gf args))

(defmethod mezzano.runtime::deinitialize-inline-cache ((inline-cache mezzano.runtime::inline-cache) (function standard-generic-function))
  (remove-dependent function inline-cache))

;; Called when the generic function is changes, and also once on initialization of the
;; cache. This is where we set up our generic-function inline caching.
(defmethod update-dependent ((gf standard-generic-function) (dependent mezzano.runtime::inline-cache) &rest initargs)
  (declare (ignore initargs))
  (reset-inline-cache gf dependent))

(defmethod mezzano.runtime::initialize-inline-cache ((inline-cache mezzano.runtime::inline-cache) (gf standard-generic-function))
  (cond ((and *enable-generic-function-inline-caching*
              (eql (class-of gf) (find-class 'standard-generic-function)))
         ;; Register as a dependent of the gf here so that we can invalidate
         ;; when the gf has methods added/removed.
         (add-dependent gf inline-cache :weak t)
         (update-dependent gf inline-cache))
        (t
         ;; Don't enable caching for derived generic functions, since
         ;; they may have different resolution behaviour.
         (call-next-method))))

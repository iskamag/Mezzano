(in-package :mezzano.clos)

;;;; Generic-Function caching machinery (Monomorphic + Polymorphic Inline Caches).
;;;;
;;;; Supports up to *INLINE-CACHE-PIC-LIMIT* (default 6) distinct concrete
;;;; classes per call site before promoting to megamorphic generic dispatch:
;;;; 1) 1-effective dispatch (arbitrary single-dispatch methods)
;;;; 2) Reader methods (inline instance slot + class-allocated slot)
;;;; 3) Writer methods (inline instance slot + class-allocated slot)
;;;;
;;;; Keeping PIC entry lists inside immutable closure captures avoids adding
;;;; slots to MEZZANO.RUNTIME::INLINE-CACHE, preserving full cold-generator
;;;; compatibility and lock-free atomic cache upgrades.

(defparameter *enable-generic-function-inline-caching* t
  "Configure if inline caches attempt to optimize generic dispatch.

This does not control if inline caches are generated or not in compiled
code, it's a runtime flag that turns cache participation on or off.")

(defparameter *inline-cache-pic-limit* 6
  "Maximum number of concrete classes cached inline per polymorphic call site
before promoting the site to full generic-function dispatch.")

(defun %class-instance-header (class)
  (mezzano.runtime::%make-instance-header
   (class-layout class)
   (if (typep class 'funcallable-standard-class)
       sys.int::+object-tag-funcallable-instance+
       sys.int::+object-tag-instance+)))

(defun %make-reader-entry (class slot-definition)
  "Build a reader PIC entry (HEADER . LOCATION-OR-INDEX) for CLASS, or NIL."
  (let* ((slot-name (slot-definition-name slot-definition))
         (effective-slot (find slot-name (safe-class-slots class)
                               :key #'safe-slot-definition-name)))
    (when effective-slot
      (let ((location (safe-slot-definition-location effective-slot)))
        (list (%class-instance-header class)
              (if (consp location)
                  location
                  (mezzano.runtime::location-offset-t location))
              slot-name)))))

(defun %make-writer-entry (class slot-definition)
  "Build a writer PIC entry (HEADER LOCATION-OR-INDEX TYPECHECK TYPE) for CLASS, or NIL."
  (let* ((slot-name (slot-definition-name slot-definition))
         (effective-slot (find slot-name (safe-class-slots class)
                               :key #'safe-slot-definition-name)))
    (when effective-slot
      (let ((location (safe-slot-definition-location effective-slot)))
        (list (%class-instance-header class)
              (if (consp location)
                  location
                  (mezzano.runtime::location-offset-t location))
              (safe-slot-definition-typecheck effective-slot)
              (safe-slot-definition-type effective-slot))))))

(defun inline-cache-pic-reader (inline-cache gf entries)
  "Compile a fast monomorphic or polymorphic (up to 6-way) inline reader cache."
  (let ((unbound-value *secret-unbound-value*)
        (all-inline-p (every (lambda (e) (not (consp (second e)))) entries)))
    (flet ((read-inline (instance loc slot-name)
             (declare (optimize (speed 3) (safety 0) (debug 0)))
             (let ((value (sys.int::%object-ref-t instance loc)))
               (if (eq unbound-value value)
                   (values (slot-unbound (class-of instance) instance slot-name))
                   value)))
           (read-loc (instance loc slot-name)
             (declare (optimize (speed 3) (safety 0) (debug 0)))
             (let ((value (if (consp loc)
                              (cdr loc)
                              (sys.int::%object-ref-t instance loc))))
               (if (eq unbound-value value)
                   (values (slot-unbound (class-of instance) instance slot-name))
                   value))))
      (declare (inline read-inline read-loc))
      (macrolet ((gen-reader-pic (width)
                   (let ((hs (loop for k below width collect (gensym "H")))
                         (locs (loop for k below width collect (gensym "LOC")))
                         (sns (loop for k below width collect (gensym "SN"))))
                     `(destructuring-bind ,(loop for h in hs for l in locs for s in sns
                                                 collect (list h l s))
                          entries
                        (let (self)
                          (setf self
                                (if all-inline-p
                                    (lambda (instance)
                                      (declare (sys.int::lambda-name (reader-inline-cache ,width :instance)))
                                      (locally
                                          (declare (optimize (speed 3) (safety 0) (debug 0)))
                                        (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                                            (cond
                                              ,@(loop for h in hs for l in locs for s in sns
                                                      collect `((sys.int::%fast-instance-layout-eq-p instance ,h)
                                                                (read-inline instance ,l ,s)))
                                              (t (inline-cache-pic-miss inline-cache gf self :reader 0 entries instance)))
                                            (inline-cache-pic-miss inline-cache gf self :reader 0 entries instance))))
                                    (lambda (instance)
                                      (declare (sys.int::lambda-name (reader-inline-cache ,width :mixed)))
                                      (locally
                                          (declare (optimize (speed 3) (safety 0) (debug 0)))
                                        (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                                            (cond
                                              ,@(loop for h in hs for l in locs for s in sns
                                                      collect `((sys.int::%fast-instance-layout-eq-p instance ,h)
                                                                (read-loc instance ,l ,s)))
                                              (t (inline-cache-pic-miss inline-cache gf self :reader 0 entries instance)))
                                            (inline-cache-pic-miss inline-cache gf self :reader 0 entries instance))))))
                          self)))))
        (case (length entries)
          (1 (gen-reader-pic 1))
          (2 (gen-reader-pic 2))
          (3 (gen-reader-pic 3))
          (4 (gen-reader-pic 4))
          (5 (gen-reader-pic 5))
          (6 (gen-reader-pic 6))
          (otherwise gf))))))

(defun inline-cache-pic-writer (inline-cache gf entries)
  "Compile a fast monomorphic or polymorphic (up to 6-way) inline writer cache."
  (let ((all-fast-inline-p
          (every (lambda (e) (and (not (consp (second e))) (null (third e)))) entries)))
    (flet ((write-loc (new-value instance loc tc ty)
             (declare (optimize (speed 3) (safety 0) (debug 0)))
             (when (and tc (not (funcall tc new-value)))
               (error 'type-error :datum new-value :expected-type ty))
             (if (consp loc)
                 (setf (cdr loc) new-value)
                 (setf (sys.int::%object-ref-t instance loc) new-value))))
      (declare (inline write-loc))
      (macrolet ((gen-writer-pic (width)
                   (let ((hs (loop for k below width collect (gensym "H")))
                         (locs (loop for k below width collect (gensym "LOC")))
                         (tcs (loop for k below width collect (gensym "TC")))
                         (tys (loop for k below width collect (gensym "TY"))))
                     `(destructuring-bind ,(loop for h in hs for l in locs for tc in tcs for ty in tys
                                                 collect (list h l tc ty))
                          entries
                        (let (self)
                          (setf self
                                (if all-fast-inline-p
                                    (lambda (new-value instance)
                                      (declare (sys.int::lambda-name (writer-inline-cache ,width :fast-instance)))
                                      (locally
                                          (declare (optimize (speed 3) (safety 0) (debug 0)))
                                        (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                                            (cond
                                              ,@(loop for h in hs for l in locs
                                                      collect `((sys.int::%fast-instance-layout-eq-p instance ,h)
                                                                (setf (sys.int::%object-ref-t instance ,l) new-value)))
                                              (t (inline-cache-pic-miss inline-cache gf self :writer 1 entries new-value instance)))
                                            (inline-cache-pic-miss inline-cache gf self :writer 1 entries new-value instance))))
                                    (lambda (new-value instance)
                                      (declare (sys.int::lambda-name (writer-inline-cache ,width :mixed)))
                                      (locally
                                          (declare (optimize (speed 3) (safety 0) (debug 0)))
                                        (if (sys.int::%value-has-tag-p instance sys.int::+tag-object+)
                                            (cond
                                              ,@(loop for h in hs for l in locs for tc in tcs for ty in tys
                                                      collect `((sys.int::%fast-instance-layout-eq-p instance ,h)
                                                                (write-loc new-value instance ,l ,tc ,ty)))
                                              (t (inline-cache-pic-miss inline-cache gf self :writer 1 entries new-value instance)))
                                            (inline-cache-pic-miss inline-cache gf self :writer 1 entries new-value instance))))))
                          self)))))
        (case (length entries)
          (1 (gen-writer-pic 1))
          (2 (gen-writer-pic 2))
          (3 (gen-writer-pic 3))
          (4 (gen-writer-pic 4))
          (5 (gen-writer-pic 5))
          (6 (gen-writer-pic 6))
          (otherwise gf))))))

(defun inline-cache-fast-reader (inline-cache gf class slot-definition)
  (let ((entry (%make-reader-entry class slot-definition)))
    (if entry
        (inline-cache-pic-reader inline-cache gf (list entry))
        (let ((slot-name (slot-definition-name slot-definition)))
          (lambda (instance)
            (slot-value instance slot-name))))))

(defun inline-cache-fast-writer (inline-cache gf class slot-definition)
  (let ((entry (%make-writer-entry class slot-definition)))
    (if entry
        (inline-cache-pic-writer inline-cache gf (list entry))
        (let ((slot-name (slot-definition-name slot-definition)))
          (lambda (new-value instance)
            (setf (slot-value instance slot-name) new-value))))))

(defun inline-cache-pic-1-effective (inline-cache gf argument-offset entries)
  "Generate specialized monomorphic or polymorphic (up to 6-way) inline
dispatch functions for single-dispatch generic functions."
  (macrolet ((gen-one (index n-required restp width)
               (let ((req-args (loop for i below n-required collect (gensym "ARG")))
                     (rest-arg (when restp (gensym "REST")))
                     (hdrs (loop for k below width collect (gensym "HDR")))
                     (funs (loop for k below width collect (gensym "EMF"))))
                 `(when (and (eql ',index argument-offset)
                             (eql (length (gf-required-arglist gf)) ',n-required)
                             (eql (length entries) ',width)
                             (or (and ',restp (or (gf-optional-arglist gf)
                                                  (gf-rest-arg-p gf)))
                                 (and (not ',restp) (not (or (gf-optional-arglist gf)
                                                             (gf-rest-arg-p gf))))))
                    (destructuring-bind ,(loop for h in hdrs for f in funs collect (list h f))
                        entries
                      (let (self)
                        (setf self
                              (lambda (,@req-args ,@(when rest-arg `(&rest ,rest-arg)))
                                (declare (sys.int::lambda-name (1-effective-pic ,width ,index ,n-required ,restp))
                                         ,@(when rest-arg `((dynamic-extent ,rest-arg))))
                                (block nil
                                  (locally
                                      (declare (optimize (speed 3) (safety 0) (debug 0))
                                               (type function ,@funs))
                                    (let ((dispatch-arg ,(nth index req-args)))
                                      (if (sys.int::%value-has-tag-p dispatch-arg sys.int::+tag-object+)
                                          (cond
                                            ,@(loop for h in hdrs for f in funs
                                                    collect `((sys.int::%fast-instance-layout-eq-p dispatch-arg ,h)
                                                              ,(if rest-arg
                                                                   `(apply ,f ,@req-args ,rest-arg)
                                                                   `(funcall ,f ,@req-args))))
                                            (t
                                             ,(if rest-arg
                                                  `(apply #'inline-cache-pic-miss inline-cache gf self :1-effective ',index entries ,@req-args ,rest-arg)
                                                  `(inline-cache-pic-miss inline-cache gf self :1-effective ',index entries ,@req-args))))
                                          ,(if rest-arg
                                               `(apply #'inline-cache-pic-miss inline-cache gf self :1-effective ',index entries ,@req-args ,rest-arg)
                                               `(inline-cache-pic-miss inline-cache gf self :1-effective ',index entries ,@req-args))))))))
                        self)))))
             (gen-for-width (width)
               `(or
                 ,@(loop for idx from 0 below 3
                         appending
                         (loop for req from (1+ idx) to 4
                               collect `(gen-one ,idx ,req nil ,width)
                               collect `(gen-one ,idx ,req t ,width))))))
    (or (case (length entries)
          (1 (gen-for-width 1))
          (2 (gen-for-width 2))
          (3 (gen-for-width 3))
          (4 (gen-for-width 4))
          (5 (gen-for-width 5))
          (6 (gen-for-width 6)))
        ;; Generic fallback for uncommon arity / argument-offset
        (let (self)
          (setf self
                (lambda (&rest args)
                  (declare (dynamic-extent args))
                  (locally
                      (declare (optimize (speed 3) (safety 0) (debug 0)))
                    (let ((arg (nth argument-offset args)))
                      (if (sys.int::%value-has-tag-p arg sys.int::+tag-object+)
                          (dolist (entry entries
                                   (apply #'inline-cache-pic-miss inline-cache gf self :1-effective argument-offset entries args))
                            (when (sys.int::%fast-instance-layout-eq-p arg (first entry))
                              (return (apply (the function (second entry)) args))))
                          (apply #'inline-cache-pic-miss inline-cache gf self :1-effective argument-offset entries args))))))
          self))))

(defun inline-cache-fast-1-effective (inline-cache gf emfun argument-offset known-class)
  (inline-cache-pic-1-effective inline-cache gf argument-offset
                                (list (list (%class-instance-header known-class) emfun))))

(defun generic-function-two-dispatch-p (gf)
  "Returns (VALUES T OFFSET0 OFFSET1) when GF is a standard-generic-function
with exactly two specialized required arguments and no EQL specializers."
  (when (and (eq (class-of gf) *the-class-standard-gf*)
             (every (lambda (method)
                      (notany (lambda (spec) (typep spec 'eql-specializer))
                              (safe-method-specializers method)))
                    (safe-generic-function-methods gf)))
    (let ((specializers (safe-generic-function-relevant-arguments gf))
          (o0 nil)
          (o1 nil)
          (count 0))
      (dotimes (i (length specializers))
        (unless (zerop (bit specializers i))
          (cond ((eql count 0) (setf o0 i))
                ((eql count 1) (setf o1 i)))
          (incf count)))
      (when (eql count 2)
        (values t o0 o1)))))

(defun inline-cache-pic-2-effective (inline-cache gf offset-pair entries)
  "Generate specialized monomorphic or polymorphic (up to 6-way) inline
dispatch functions for two-argument multi-dispatch generic functions
(e.g. Trial/Kandria `(handle entity tick-event)`), eliminating mutex
acquisition and &rest list consing on the hot loop."
  (let* ((o0 (car offset-pair))
         (o1 (cdr offset-pair))
         (n-req (length (gf-required-arglist gf)))
         (has-rest (or (gf-optional-arglist gf) (gf-rest-arg-p gf)))
         (shared-h1 (let ((h1 (second (first entries))))
                      (when (every (lambda (e) (eq (second e) h1)) (rest entries))
                        h1))))
    (macrolet ((gen-2arg (n-required width shared-second-p)
                 (let ((req-args (loop for i below n-required collect (gensym "ARG")))
                       (h0s (loop for k below width collect (gensym "H0")))
                       (h1s (loop for k below width collect (gensym "H1")))
                       (funs (loop for k below width collect (gensym "EMF"))))
                   `(destructuring-bind ,(loop for h0 in h0s for h1 in h1s for f in funs
                                               collect (list h0 h1 f))
                        entries
                      ,@(when shared-second-p
                          `((declare (ignore ,@(rest h1s)))))
                      (let (self)
                        (setf self
                              (lambda (,@req-args)
                                (declare (sys.int::lambda-name (2-effective-pic ,width ,n-required ,shared-second-p)))
                                (locally
                                    (declare (optimize (speed 3) (safety 0) (debug 0))
                                             (type function ,@funs))
                                  (let ((a0 ,(first req-args))
                                        (a1 ,(second req-args)))
                                    ,(if shared-second-p
                                         `(if (and (sys.int::%value-has-tag-p a0 sys.int::+tag-object+)
                                                   (sys.int::%value-has-tag-p a1 sys.int::+tag-object+)
                                                   (sys.int::%fast-instance-layout-eq-p a1 ,(first h1s)))
                                              (cond
                                                ,@(loop for h0 in h0s for f in funs
                                                        collect `((sys.int::%fast-instance-layout-eq-p a0 ,h0)
                                                                  (funcall ,f ,@req-args)))
                                                (t (inline-cache-pic-miss inline-cache gf self :2-effective offset-pair entries ,@req-args)))
                                              (inline-cache-pic-miss inline-cache gf self :2-effective offset-pair entries ,@req-args))
                                         `(if (and (sys.int::%value-has-tag-p a0 sys.int::+tag-object+)
                                                   (sys.int::%value-has-tag-p a1 sys.int::+tag-object+))
                                              (cond
                                                ,@(loop for h0 in h0s for h1 in h1s for f in funs
                                                        collect `((and (sys.int::%fast-instance-layout-eq-p a0 ,h0)
                                                                       (sys.int::%fast-instance-layout-eq-p a1 ,h1))
                                                                  (funcall ,f ,@req-args)))
                                                (t (inline-cache-pic-miss inline-cache gf self :2-effective offset-pair entries ,@req-args)))
                                              (inline-cache-pic-miss inline-cache gf self :2-effective offset-pair entries ,@req-args)))))))
                        self)))))
      (cond
        ((and (not has-rest) (eql o0 0) (eql o1 1) (eql n-req 2))
         (if shared-h1
             (case (length entries)
               (1 (gen-2arg 2 1 t))
               (2 (gen-2arg 2 2 t))
               (3 (gen-2arg 2 3 t))
               (4 (gen-2arg 2 4 t))
               (5 (gen-2arg 2 5 t))
               (6 (gen-2arg 2 6 t))
               (otherwise gf))
             (case (length entries)
               (1 (gen-2arg 2 1 nil))
               (2 (gen-2arg 2 2 nil))
               (3 (gen-2arg 2 3 nil))
               (4 (gen-2arg 2 4 nil))
               (5 (gen-2arg 2 5 nil))
               (6 (gen-2arg 2 6 nil))
               (otherwise gf))))
        ((and (not has-rest) (eql o0 0) (eql o1 1) (eql n-req 3))
         (if shared-h1
             (case (length entries)
               (1 (gen-2arg 3 1 t))
               (2 (gen-2arg 3 2 t))
               (3 (gen-2arg 3 3 t))
               (4 (gen-2arg 3 4 t))
               (5 (gen-2arg 3 5 t))
               (6 (gen-2arg 3 6 t))
               (otherwise gf))
             (case (length entries)
               (1 (gen-2arg 3 1 nil))
               (2 (gen-2arg 3 2 nil))
               (3 (gen-2arg 3 3 nil))
               (4 (gen-2arg 3 4 nil))
               (5 (gen-2arg 3 5 nil))
               (6 (gen-2arg 3 6 nil))
               (otherwise gf))))
        (t gf)))))

(defparameter *in-populate-inline-cache* nil)

(defun %compute-pic-entry (gf args expected-kind expected-offset)
  "Compute a new PIC entry matching EXPECTED-KIND (:READER, :WRITER, :1-EFFECTIVE, :2-EFFECTIVE, or NIL).
Returns (VALUES kind offset entry) or NIL when not cacheable."
  (multiple-value-bind (single-dispatch-p argument-offset)
      (generic-function-single-dispatch-p gf)
    (cond
      ((and single-dispatch-p
            (not (eql expected-kind :2-effective))
            (not (safe-generic-function-trace-p gf))
            (or (null expected-offset) (eql argument-offset expected-offset)))
       (let* ((classes (mapcar #'class-of (required-portion gf args)))
              (class (nth argument-offset classes)))
         (when (std-class-instance-p class)
           (multiple-value-bind (applicable-methods validp)
               (std-compute-applicable-methods-using-classes gf classes)
             (when (and applicable-methods validp)
               (cond
                 ((and (or (null expected-kind) (eql expected-kind :reader))
                       (every 'primary-method-p applicable-methods)
                       (eql (class-of (first applicable-methods))
                            *the-class-standard-reader-method*))
                  (let ((entry (%make-reader-entry
                                class
                                (accessor-method-slot-definition (first applicable-methods)))))
                    (when entry
                      (values :reader argument-offset entry))))
                 ((and (or (null expected-kind) (eql expected-kind :writer))
                       (every 'primary-method-p applicable-methods)
                       (eql (class-of (first applicable-methods))
                            *the-class-standard-writer-method*))
                  (let ((entry (%make-writer-entry
                                class
                                (accessor-method-slot-definition (first applicable-methods)))))
                    (when entry
                      (values :writer argument-offset entry))))
                 ((or (null expected-kind) (eql expected-kind :1-effective))
                  (let ((emfun (std-compute-effective-method-function gf applicable-methods)))
                    (values :1-effective argument-offset
                            (list (%class-instance-header class) emfun))))))))))
      ((and (or (null expected-kind) (eql expected-kind :2-effective))
            (not (safe-generic-function-trace-p gf)))
       (multiple-value-bind (two-dispatch-p o0 o1)
           (generic-function-two-dispatch-p gf)
         (when (and two-dispatch-p
                    (or (null expected-offset)
                        (and (consp expected-offset)
                             (eql (car expected-offset) o0)
                             (eql (cdr expected-offset) o1))))
           (let* ((classes (mapcar #'class-of (required-portion gf args)))
                  (c0 (nth o0 classes))
                  (c1 (nth o1 classes)))
             (when (and (std-class-instance-p c0)
                        (std-class-instance-p c1))
               (multiple-value-bind (applicable-methods validp)
                   (std-compute-applicable-methods-using-classes gf classes)
                 (when (and applicable-methods validp)
                   (let ((emfun (std-compute-effective-method-function gf applicable-methods)))
                     (values :2-effective (cons o0 o1)
                             (list (%class-instance-header c0)
                                   (%class-instance-header c1)
                                   emfun)))))))))))))

(defun %cas-inline-cache-function (inline-cache expected-fn new-fn)
  "Atomically upgrade INLINE-CACHE from EXPECTED-FN to NEW-FN without overwriting
concurrent UPDATE-DEPENDENT invalidations."
  (when (and expected-fn new-fn)
    (sys.int::cas (sys.int::%object-ref-t inline-cache sys.int::+funcallable-instance-function+)
                  expected-fn new-fn)))

(defun populate-inline-cache (inline-cache gf expected-fn &rest args)
  (when *in-populate-inline-cache*
    (return-from populate-inline-cache))
  (let ((*in-populate-inline-cache* t))
    (multiple-value-bind (kind offset entry)
        (%compute-pic-entry gf args nil nil)
      (%cas-inline-cache-function
       inline-cache expected-fn
       (case kind
         (:reader (inline-cache-pic-reader inline-cache gf (list entry)))
         (:writer (inline-cache-pic-writer inline-cache gf (list entry)))
         (:1-effective (inline-cache-pic-1-effective inline-cache gf offset (list entry)))
         (:2-effective (inline-cache-pic-2-effective inline-cache gf offset (list entry)))
         (otherwise gf))))))

(defun %pic-entry-present-p (kind new-entry entries)
  (if (eql kind :2-effective)
      (find-if (lambda (e)
                 (and (eq (first e) (first new-entry))
                      (eq (second e) (second new-entry))))
               entries)
      (assoc (first new-entry) entries :test #'eq)))

(defun inline-cache-pic-miss (inline-cache gf expected-fn kind offset entries &rest args)
  "Extend a polymorphic inline cache up to *INLINE-CACHE-PIC-LIMIT* classes
before falling back to full megamorphic generic-function dispatch."
  (when (and (not *in-populate-inline-cache*)
             (< (length entries) *inline-cache-pic-limit*))
    (let ((*in-populate-inline-cache* t))
      (multiple-value-bind (new-kind new-offset new-entry)
          (%compute-pic-entry gf args kind offset)
        (cond ((and new-kind
                    (not (%pic-entry-present-p new-kind new-entry entries)))
               (let ((updated (append entries (list new-entry))))
                 (%cas-inline-cache-function
                  inline-cache expected-fn
                  (ecase new-kind
                    (:reader (inline-cache-pic-reader inline-cache gf updated))
                    (:writer (inline-cache-pic-writer inline-cache gf updated))
                    (:1-effective (inline-cache-pic-1-effective inline-cache gf new-offset updated))
                    (:2-effective (inline-cache-pic-2-effective inline-cache gf new-offset updated))))))
              ((not new-kind)
               ;; Incompatible class/method shape: promote to megamorphic GF.
               (%cas-inline-cache-function inline-cache expected-fn gf))))))
  (when (>= (length entries) *inline-cache-pic-limit*)
    (%cas-inline-cache-function inline-cache expected-fn gf))
  (apply gf args))

(defun inline-cache-miss (inline-cache gf &rest args)
  ;; Legacy entry point: promote to megamorphic GF.
  (set-funcallable-instance-function inline-cache gf)
  (apply gf args))

(defmethod mezzano.runtime::deinitialize-inline-cache ((inline-cache mezzano.runtime::inline-cache) (function standard-generic-function))
  (remove-dependent function inline-cache))

;; Called when the generic function is changes, and also once on initialization of the
;; cache. This is where we set up our generic-function inline caching.
(defmethod update-dependent ((gf standard-generic-function) (dependent mezzano.runtime::inline-cache) &rest initargs)
  (declare (ignore initargs))
  (let (stub)
    (setf stub
          (lambda (&rest args)
            (apply #'populate-inline-cache dependent gf stub args)
            (apply gf args)))
    (set-funcallable-instance-function dependent stub)))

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

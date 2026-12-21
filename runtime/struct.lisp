;;;; Low-level support functions for structures.

(in-package :mezzano.runtime)

(sys.int::defglobal *structure-class-layout*) ; layout of structure-class instances
;; Initialized by the cold generator, before cold toplevel constructors run.
(sys.int::defglobal *structure-class-slot-storage-layout-location*)

(defun structure-class-p (object)
  ;; If the object's layout is structure-class's slot layout,
  ;; then it's a structure class.
  (and (sys.int::instance-p object)
       ;; The structure-class class can never be reinitialized, so this
       ;; layout is permanent. There will never be obsolete instances of it.
       (eq (sys.int::%instance-layout object) *structure-class-layout*)))

(defun sys.int::structure-object-p (object)
  (structure-object-class object))

(defun find-struct-slot (class slot-name &optional (errorp t))
  (when (typep slot-name 'mezzano.clos:structure-effective-slot-definition)
    (return-from find-struct-slot slot-name))
  (or (find slot-name (mezzano.clos:class-slots class)
            :key #'mezzano.clos:slot-definition-name)
      (if errorp
          (error "Slot ~S missing from structure ~S."
                 slot-name class)
          nil)))

(defun raise-struct-type-error (object class slot-name)
  (error 'simple-type-error
         :datum object
         :expected-type class
         :format-control "Type error. ~S is not of structure type ~S when accessing slot ~S."
         :format-arguments (list object (class-name class) slot-name)))

(defun sys.int::%struct-slot (object class-name slot-name)
  (let ((class (sys.int::get-structure-type class-name)))
    (when (not (sys.int::structure-type-p object class))
      (raise-struct-type-error object class slot-name)
      (sys.int::%%unreachable))
    (let* ((slot (find-struct-slot class slot-name))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
      (instance-access storage loc))))

(defun (setf sys.int::%struct-slot) (value object class-name slot-name)
  (let ((class (sys.int::get-structure-type class-name)))
    (when (not (sys.int::structure-type-p object class))
      (raise-struct-type-error object class slot-name)
      (sys.int::%%unreachable))
    (let* ((slot (find-struct-slot class slot-name))
           (type (mezzano.clos:slot-definition-type slot))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
      (when (not (eq type 't))
        (assert (typep value type)))
      (setf (instance-access storage loc) value))))

(defun sys.int::%incf-struct-slot (object class-name slot-name delta)
  ;; A non-atomic numeric read/modify/write. The compiler can share a physical
  ;; storage snapshot for unconstrained scalar slots. Like other structure
  ;; accesses, this requires users of the class to be quiescent on redefinition.
  (incf (sys.int::%struct-slot object class-name slot-name) delta))

(defun sys.int::%initialize-struct-slots (object class-name &rest names-and-values)
  ;; Internal constructor operation: OBJECT is fresh and unpublished, and
  ;; every value has already been evaluated. Keep the ordinary named setters
  ;; as the fallback for obsolete constructor expansions and layouts.
  (declare (dynamic-extent names-and-values))
  (loop for (name value) on names-and-values by #'cddr
        do (setf (sys.int::%struct-slot object class-name name) value))
  object)

(defun (sys.int::cas sys.int::%struct-slot) (old new so fo object class-name slot-name)
  (let ((class (sys.int::get-structure-type class-name)))
    (when (not (sys.int::structure-type-p object class))
      (raise-struct-type-error object class slot-name)
      (sys.int::%%unreachable))
    (let* ((slot (find-struct-slot class slot-name))
           (type (mezzano.clos:slot-definition-type slot))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
      (when (not (eq type 't))
        (assert (typep old type))
        (assert (typep new type)))
      (sys.int::cas (instance-access storage loc)
                    old new so fo))))

(defun sys.int::%atomic-struct-slot (object class-name slot-name order)
  (let ((class (sys.int::get-structure-type class-name)))
    (when (not (sys.int::structure-type-p object class))
      (raise-struct-type-error object class slot-name)
      (sys.int::%%unreachable))
    (let* ((slot (find-struct-slot class slot-name))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
      (atomic-instance-access storage loc order))))

(defun (setf sys.int::%atomic-struct-slot) (value object class-name slot-name order)
  (let ((class (sys.int::get-structure-type class-name)))
    (when (not (sys.int::structure-type-p object class))
      (raise-struct-type-error object class slot-name)
      (sys.int::%%unreachable))
    (let* ((slot (find-struct-slot class slot-name))
           (type (mezzano.clos:slot-definition-type slot))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
      (when (not (eq type 't))
        (assert (typep value type)))
      (setf (atomic-instance-access storage loc order) value))))


(macrolet ((def (name fn)
             `(defun ,name (object class-name slot-name value order)
                (check-type value fixnum)
                (let ((class (sys.int::get-structure-type class-name)))
                  (when (not (sys.int::structure-type-p object class))
                    (raise-struct-type-error object class slot-name)
                    (sys.int::%%unreachable))
                  (let* ((slot (find-struct-slot class slot-name))
                         (type (mezzano.clos:slot-definition-type slot))
                         (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
                    (when (not (or (eq type 'fixnum)
                                   (and (subtypep type 'fixnum)
                                        (subtypep 'fixnum type))))
                      (error "Slot ~S in struct ~S ~S is not of type FIXNUM"
                             slot-name object class-name))
                    (when (mezzano.clos:structure-slot-definition-read-only slot)
                      (error "Slot ~S in structure type ~S is read-only" slot class))
                    (,fn
                     storage
                     (location-offset-t loc)
                     value
                     order))))))
  (def sys.int::%atomic-fixnum-add-struct-slot sys.int::%atomic-fixnum-add-storage)
  (def sys.int::%atomic-fixnum-logand-struct-slot sys.int::%atomic-fixnum-logand-storage)
  (def sys.int::%atomic-fixnum-logior-struct-slot sys.int::%atomic-fixnum-logior-storage)
  (def sys.int::%atomic-fixnum-logxor-struct-slot sys.int::%atomic-fixnum-logxor-storage))

(defun sys.int::%atomic-swap-struct-slot (object class-name slot-name value order)
  (let ((class (sys.int::get-structure-type class-name)))
    (when (not (sys.int::structure-type-p object class))
      (raise-struct-type-error object class slot-name)
      (sys.int::%%unreachable))
    (let* ((slot (find-struct-slot class slot-name))
           (type (mezzano.clos:slot-definition-type slot))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
      (when (not (eq type 't))
        (assert (typep value type)))
      (when (mezzano.clos:structure-slot-definition-read-only slot)
        (error "Slot ~S in structure type ~S is read-only" slot class))
      (sys.int::%xchg-storage
       storage
       (location-offset-t loc)
       value
       order))))

(defun sys.int::%dcas-struct-slot (object
                                   place-1-class-name place-1-slot-name
                                   place-2-class-name place-2-slot-name
                                   old-1 old-2 new-1 new-2
                                   success-order failure-order)
  (let ((class-1 (sys.int::get-structure-type place-1-class-name))
        (class-2 (sys.int::get-structure-type place-2-class-name)))
    (when (not (sys.int::structure-type-p object class-1))
      (raise-struct-type-error object class-1 place-1-slot-name)
      (sys.int::%%unreachable))
    (when (not (sys.int::structure-type-p object class-2))
      (raise-struct-type-error object class-2 place-2-slot-name)
      (sys.int::%%unreachable))
    (let* ((slot-1 (find-struct-slot class-1 place-1-slot-name))
           (slot-2 (find-struct-slot class-2 place-2-slot-name))
           (type-1 (mezzano.clos:slot-definition-type slot-1))
           (type-2 (mezzano.clos:slot-definition-type slot-2))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc-1 (instance-slot-location storage (mezzano.clos:slot-definition-name slot-1)))
           (loc-2 (instance-slot-location storage (mezzano.clos:slot-definition-name slot-2))))
      (when (not (eq type-1 't))
        (assert (typep old-1 type-1))
        (assert (typep new-1 type-1)))
      (when (not (eq type-2 't))
        (assert (typep old-2 type-2))
        (assert (typep new-2 type-2)))
      (when (mezzano.clos:structure-slot-definition-read-only slot-1)
        (error "Slot ~S in structure type ~S is read-only" slot-1 class-1))
      (when (mezzano.clos:structure-slot-definition-read-only slot-2)
        (error "Slot ~S in structure type ~S is read-only" slot-2 class-2))
      (when (not (eql (mezzano.clos:structure-slot-definition-dcas-sibling slot-1) place-2-slot-name))
        (error "Slots ~S and ~S in structure types ~S and ~S are not DCAS siblings"
               slot-1 slot-2 class-1 class-2))
      (instance-dcas storage
                     loc-1 loc-2 old-1 old-2 new-1 new-2
                     success-order failure-order))))

(defun check-vector-slot-bounds (slot index)
  (check-type index fixnum)
  (assert (<= 0 index (1- (mezzano.clos:structure-slot-definition-fixed-vector slot)))))

(defun sys.int::%struct-vector-slot (object class-name slot-name index)
  (let ((class (sys.int::get-structure-type class-name)))
    (when (not (sys.int::structure-type-p object class))
      (raise-struct-type-error object class slot-name)
      (sys.int::%%unreachable))
    (let* ((slot (find-struct-slot class slot-name))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
      (check-vector-slot-bounds slot index)
      (instance-access storage loc index))))

(defun (setf sys.int::%struct-vector-slot) (value object class-name slot-name index)
  (let ((class (sys.int::get-structure-type class-name)))
    (when (not (sys.int::structure-type-p object class))
      (raise-struct-type-error object class slot-name)
      (sys.int::%%unreachable))
    (let* ((slot (find-struct-slot class slot-name))
           (type (mezzano.clos:slot-definition-type slot))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
      (check-vector-slot-bounds slot index)
      (when (not (eq type 't))
        (assert (typep value type)))
      (setf (instance-access storage loc index) value))))

(defun (sys.int::cas sys.int::%struct-vector-slot) (old new so fo object class-name slot-name index)
  (let ((class (sys.int::get-structure-type class-name)))
    (when (not (sys.int::structure-type-p object class))
      (raise-struct-type-error object class slot-name)
      (sys.int::%%unreachable))
    (let* ((slot (find-struct-slot class slot-name))
           (type (mezzano.clos:slot-definition-type slot))
           (storage (mezzano.clos::fetch-up-to-date-instance-slots-and-layout object))
           (loc (instance-slot-location storage (mezzano.clos:slot-definition-name slot))))
      (check-vector-slot-bounds slot index)
      (when (not (eq type 't))
        (assert (typep old type))
        (assert (typep new type)))
      (sys.int::cas (instance-access storage loc index)
                    old new so fo))))

(defun structure-object-class (object)
  "If OBJECT is a structure object, return the object's class. Otherwise return NIL."
  (when (sys.int::instance-p object)
    ;; This isn't checking for obsoleteness because structs can never change-class,
    ;; struct classes can only ever be obsoleted, so the class always stays the same.
    (let* ((layout (sys.int::%instance-layout object))
           (class (sys.int::layout-class layout)))
      (when (structure-class-p class)
        class))))

(defun sys.int::structure-type-p (object structure-class)
  "Test if OBJECT is a structure object of type STRUCTURE-CLASS."
  (do ((object-class (structure-object-class object)
                     ;; The parent field is used instead of the CPL as
                     ;; the CPL might not be in wired memory.
                     (instance-access-by-name object-class 'mezzano.clos::parent)))
      ((not object-class)
       nil)
    (when (eq object-class structure-class)
      (return t))))

(defmacro structure-layout-match-p (object layout stale-form)
  ;; Share the fast path, but let TYPEP resolve class membership on a stale
  ;; path while slot access declines to use stale storage.  A complete,
  ;; current vector that does not contain LAYOUT is a definite miss.
  (let ((object-var (gensym "OBJECT"))
        (layout-var (gensym "LAYOUT")))
    `(let ((,object-var ,object)
           (,layout-var ,layout))
       (when (sys.int::instance-p ,object-var)
         (let ((object-layout (sys.int::%instance-layout ,object-var)))
           (if (sys.int::layout-new-instance object-layout)
               ,stale-form
               ;; The fixed vector length bounds the raw element reads.
               (loop with compatible of-type simple-vector = (sys.int::layout-compatible object-layout)
                     for i of-type fixnum below (length compatible)
                     do (let ((l (sys.int::%object-ref-t compatible i)))
                          (when (sys.int::layout-obsolete l)
                            (return ,stale-form))
                          (when (eq l ,layout-var)
                            (return t)))
                     ;; Every published structure vector starts with its own
                     ;; layout, whose obsoleteness was checked in the loop.
                     finally (when (sys.int::layout-obsolete ,layout-var)
                               (return ,stale-form)))))))))

(defun sys.int::structure-layout-compatible-p (object layout)
  "Test if OBJECT's current storage is compatible with LAYOUT."
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (structure-layout-match-p object layout nil))

(defun sys.int::structure-storage-layout-compatible-p (storage layout)
  "Test physical STORAGE without allowing GC to substitute another layout."
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (when (and (sys.int::%value-has-tag-p storage sys.int::+tag-instance-storage+)
             ;; The caller has checked only the pointer tag, not the object type.
             (eql (logand (sys.int::%storage-ref-unsigned-byte-8-unscaled storage -8)
                          (ash (1- (ash 1 sys.int::+object-type-size+))
                               sys.int::+object-type-shift+))
                  (ash sys.int::+object-tag-instance+ sys.int::+object-type-shift+)))
    (let ((actual (sys.int::%storage-layout storage)))
      (unless (sys.int::layout-new-instance actual)
        (loop with compatible of-type simple-vector = (sys.int::layout-compatible actual)
              for i of-type fixnum below (length compatible)
              for candidate = (sys.int::%object-ref-t compatible i)
              when (sys.int::layout-obsolete candidate) do (return nil)
              when (eq candidate layout) do (return t))))))

(defun sys.int::structure-layout-typep (object layout)
  "Test structure class membership, falling back only for a stale path."
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (structure-layout-match-p object layout
                            (sys.int::structure-type-p object (sys.int::layout-class layout))))

(defun sys.int::make-structure-compatible-layouts (parent)
  "Make a wired vector with room for a layout and its parent layouts."
  (let ((parents
          (loop for current = parent then next
                while current
                for class-p = (structure-class-p current)
                for layout = (if class-p
                                 (instance-access-by-name current 'mezzano.clos::slot-storage-layout)
                                 (sys.int::structure-definition-layout current))
                for next = (if class-p
                               (instance-access-by-name current 'mezzano.clos::parent)
                               (sys.int::structure-definition-parent current))
                when layout collect layout)))
    (make-array (1+ (length parents))
                :initial-contents (cons nil parents)
                :area :wired)))

(defun sys.int::finish-compatible-layouts (layout)
  "Install LAYOUT in the first element of its unpublished compatible vector."
  (setf (svref (sys.int::layout-compatible layout) 0) layout)
  layout)

(declaim (inline %allocate-struct-known-class))
(defun %allocate-struct-known-class (structure-class)
  ;; The compiler and the checked entry point below establish the class type.
  ;; Cache the location, not the layout: redefining a structure replaces its
  ;; slot-storage-layout, but structure-class itself cannot be reinitialized.
  ;; SLOT-STORAGE-LAYOUT is a Lisp-value slot. Its representation, like its
  ;; location, is fixed, so no generic representation dispatch is needed.
  (let ((layout (sys.int::%object-ref-t
                 structure-class
                 (location-offset-t (the fixnum *structure-class-slot-storage-layout-location*)))))
    (sys.int::%allocate-instance layout)))

(defun sys.int::%allocate-struct (structure-class)
  (when (symbolp structure-class)
    (setf structure-class (find-class structure-class)))
  (assert (structure-class-p structure-class))
  (%allocate-struct-known-class structure-class))

(defun %copy-structure-slow (structure class new)
  ;; Copy STRUCTURE slot-by-slot.
  (loop
     for slot in (mezzano.clos:class-slots class)
     for slot-name = (mezzano.clos:slot-definition-name slot)
     for fixed-vector = (mezzano.clos:structure-slot-definition-fixed-vector slot)
     do
       (if fixed-vector
           (dotimes (i fixed-vector)
             (setf (sys.int::%struct-vector-slot new class slot-name i)
                   (sys.int::%struct-vector-slot structure class slot-name i)))
           (setf (sys.int::%struct-slot new class slot-name)
                 (sys.int::%struct-slot structure class slot-name)))))

#-x86-64
(defun %copy-structure-fast (structure class new)
  (declare (ignore structure class new))
  nil)

#+x86-64
(sys.int::define-lap-function %copy-structure-fast ((structure class new))
  ;; Copy STRUCTURE by blasting words across.
  ;; STRUCTURE and NEW must have the same layout, neither instance must be obsolete.
  ;; Runs in a GC-restart region to avoid GC issues.
  (:gc :no-frame :layout #*0 :restart t)
  ;; Both objects must have the same layout (not obsolete!)
  (sys.lap-x86:mov64 :rax (:object :r8 -1)) ; rax = instance-header for STRUCTURE
  (sys.lap-x86:cmp64 :rax (:object :r10 -1)) ; compare with instance-header for NEW
  (sys.lap-x86:jne BAIL)
  ;; Turn the instance-header into a layout-like.
  (sys.lap-x86:shr64 :rax #.sys.int::+object-data-shift+)
  ;; Make sure it really is a layout
  (sys.lap-x86:mov64 :rcx (:object :rax -1))
  (sys.lap-x86:or64 :rcx 3)
  (sys.lap-x86:cmp64 :rcx :layout-instance-header)
  (sys.lap-x86:jne BAIL)
  ;; :RAX holds the layout for STRUCTURE & NEW, pull up the heap size and
  ;; start copying words.
  (sys.lap-x86:mov64 :rcx (:object-location :rax #.sys.int::+layout-heap-size+))
  (sys.lap-x86:sar64 :rcx #.sys.int::+n-fixnum-bits+)
  (sys.lap-x86:lea64 :rsi (:object :r8 0))
  (sys.lap-x86:lea64 :rdi (:object :r10 0))
  (sys.lap-x86:rep)
  (sys.lap-x86:movs64)
  (:gc :no-frame :layout #*0)
  (sys.lap-x86:ret) ; Return success, STRUCTURE is still in R8, it's not NIL.
  BAIL
  (sys.lap-x86:mov32 :r8d nil)
  (sys.lap-x86:ret))

(defun copy-structure (structure)
  (check-type structure structure-object)
  (let* ((class (class-of structure))
         (new (sys.int::%allocate-struct class)))
    (when (not (%copy-structure-fast structure class new))
      (%copy-structure-slow structure class new))
    new))

(defun sys.int::make-struct-definition (name slots parent area size layout sealed docstring has-standard-constructor)
  (when (and parent
             (if (structure-class-p parent)
                 (mezzano.runtime::instance-access-by-name parent 'mezzano.clos::sealed)
                 (sys.int::structure-definition-sealed parent)))
    (error "Attempted to make structure definition that includes sealed structure ~S" parent))
  (let* ((def (sys.int::%make-struct-definition name
                                                ;; Slots list must be wired.
                                                (sys.int::copy-list-in-area slots :wired)
                                                parent
                                                area
                                                size
                                                nil
                                                sealed
                                                docstring
                                                has-standard-constructor))
         (layout-object (sys.int::make-layout
                         :class def
                         ;; FIXME: We need a class hash for the struct definition.
                         :obsolete nil
                         :heap-size size
                         ;; Layout must be pinned or wired.
                         ;; Used by the GC.
                         :heap-layout (if (bit-vector-p layout)
                                          (make-array (length layout)
                                                      :element-type 'bit
                                                      :initial-contents layout
                                                      :area :wired)
                                          layout)
                         :area area
                         :instance-slots (make-array (* (length slots) 2)
                                                     :initial-contents (loop
                                                                          for slot in slots
                                                                          collect (sys.int::structure-slot-definition-name slot)
                                                                          collect (sys.int::structure-slot-definition-location slot))
                                                     :area :wired)
                         :compatible (sys.int::make-structure-compatible-layouts parent))))
    (sys.int::finish-compatible-layouts layout-object)
    (setf (sys.int::structure-definition-layout def) layout-object)
    def))

(in-package :mezzano.internals)

(defstruct (structure-definition
             (:area :wired)
             (:constructor %make-struct-definition
                           (name slots parent area size layout sealed docstring has-standard-constructor))
             :sealed)
  (name nil :read-only t)
  (slots nil :read-only t :type list)
  (parent nil :read-only t)
  (area nil :read-only t)
  (size nil :read-only t)
  (layout nil)
  (class nil)
  (sealed nil :read-only t)
  (docstring nil)
  (has-standard-constructor t))

(defstruct (structure-slot-definition
             (:area :wired)
             (:constructor make-struct-slot-definition
                           (name accessor initform type read-only location fixed-vector align dcas-sibling documentation))
             :sealed)
  (name nil :read-only t)
  (accessor nil :read-only t)
  (initform nil :read-only t)
  (type t :read-only t)
  (read-only nil :read-only t)
  (location nil :read-only t)
  (fixed-vector nil :read-only t)
  (align nil :read-only t)
  (dcas-sibling nil :read-only t)
  (documentation nil :read-only t))

;;;; Minimal native Common Lisp ACPI AML namespace loader (DSDT/SSDT)

(in-package :mezzano.supervisor)

;;; Compile-time encoder for 4-byte ACPI NameSegs (up to 7 ASCII bytes).
;;; Keeping them as fixnums avoids string allocation in early wired supervisor code.

(defmacro aml-tag (string)
  (assert (<= 1 (length string) 7))
  (let ((acc 0))
    (dotimes (i (length string) acc)
      (setf acc (logior acc (ash (char-code (char string i)) (* i 8)))))))

(defconstant +aml-name-root+  (aml-tag "\\___"))
(defconstant +aml-name-_sb_+  (aml-tag "_SB_"))
(defconstant +aml-name-_gpe+  (aml-tag "_GPE"))
(defconstant +aml-name-_pr_+  (aml-tag "_PR_"))
(defconstant +aml-name-_si_+  (aml-tag "_SI_"))
(defconstant +aml-name-_tz_+  (aml-tag "_TZ_"))
(defconstant +aml-name-_osi+  (aml-tag "_OSI"))
(defconstant +aml-sig-dsdt+   (aml-tag "DSDT"))
(defconstant +aml-sig-ssdt+   (aml-tag "SSDT"))

;; All AML integers are non-negative 60-bit fixnums (most-positive-fixnum is
;; 2^62 - 1), so wired early-boot operations never allocate bignums or call
;; paged system/numbers/ functions.
(defconstant +aml-int-bits+  60)
(defconstant +aml-int-mask+  #x0FFFFFFFFFFFFFFF)
(defconstant +aml-ones+      #x0FFFFFFFFFFFFFFF)
(defconstant +aml-max-alloc+ 65536)

;;; Wired vector & bounds helpers.

(defun aml-min (a b) (if (< a b) a b))
(defun aml-max (a b) (if (> a b) a b))
(defun aml-clamp-size (n) (aml-min +aml-max-alloc+ (aml-max 0 n)))

(defun make-wired-vector (length &optional (initial-element nil))
  ;; Wired simple-vectors start zero-filled (fixnum 0), so initialize explicitly.
  (let ((vec (sys.int::make-simple-vector length :wired)))
    (dotimes (i length vec)
      (setf (svref vec i) initial-element))))

;;; Wired data structures.

(defstruct (aml-table (:area :wired))    (address 0))
(defstruct (aml-cursor (:area :wired))   table (pos 0) (end 0))
(defstruct (aml-method (:area :wired))   (arg-count 0) table (start 0) (end 0))
(defstruct (aml-buffer (:area :wired))   bytes)
(defstruct (aml-package (:area :wired))  elements)
(defstruct (aml-name-ref (:area :wired)) scope (root-p nil) (parent-count 0) segments)
(defstruct (aml-opregion (:area :wired)) (space 0) (offset 0) (length 0) (mapped-p nil) device-node)

;; Unified representation for OpRegion Field (:region), IndexField (:index), and BufferField (:buffer).
(defstruct (aml-field (:area :wired))
  (kind :region)
  target
  aux
  (bit-offset 0)
  (bit-width 0)
  (flags 0))

(defstruct (aml-node (:area :wired))
  (name 0)
  parent
  (children nil)
  ;; :scope :device :method :object :opregion :field :alias :builtin :external
  (kind :scope)
  (value nil))

(sys.int::defglobal *acpi-aml-root* nil)
(sys.int::defglobal *acpi-aml-lock* nil)

;;; Bytecode cursor helpers.

(defun aml-table-u8 (table offset)
  (physical-memref-unsigned-byte-8 (+ (aml-table-address table) offset)))

(defun aml-eof-p (cur)
  (>= (aml-cursor-pos cur) (aml-cursor-end cur)))

(defun aml-peek-u8 (cur)
  (let ((p (aml-cursor-pos cur)))
    (if (< p (aml-cursor-end cur))
        (aml-table-u8 (aml-cursor-table cur) p)
        0)))

(defun aml-u8 (cur)
  (let ((p (aml-cursor-pos cur)))
    (cond ((< p (aml-cursor-end cur))
           (setf (aml-cursor-pos cur) (1+ p))
           (aml-table-u8 (aml-cursor-table cur) p))
          (t 0))))

(defun aml-u16 (cur)
  (logior (aml-u8 cur) (ash (aml-u8 cur) 8)))

(defun aml-u32 (cur)
  (logior (aml-u8 cur)
          (ash (aml-u8 cur) 8)
          (ash (aml-u8 cur) 16)
          (ash (aml-u8 cur) 24)))

(defun aml-u64 (cur)
  (let ((lo (aml-u32 cur))
        (hi (aml-u32 cur)))
    (logior lo (ash (logand hi #x0FFFFFFF) 32))))

(defun aml-read-pkg-length (cur)
  (let* ((b0 (aml-u8 cur))
         (n-extra (ldb (byte 2 6) b0)))
    (if (zerop n-extra)
        (ldb (byte 6 0) b0)
        (let ((v (ldb (byte 4 0) b0)))
          (dotimes (i n-extra v)
            (setf v (logior v (ash (aml-u8 cur) (+ 4 (* i 8))))))))))

(defun aml-read-pkg-end (cur)
  (let* ((start (aml-cursor-pos cur))
         (len (aml-read-pkg-length cur)))
    (aml-max (aml-cursor-pos cur)
             (aml-min (aml-cursor-end cur) (+ start len)))))

(defun aml-lead-name-char-p (b)
  (or (<= #x41 b #x5A) (eql b #x5F)))

(defun aml-name-start-p (b)
  (or (aml-lead-name-char-p b)
      (eql b #x5C) (eql b #x5E) (eql b #x2E) (eql b #x2F)))

(defun aml-read-name-string (cur)
  "Read an AML NameString. Returns (values root-p parent-count segs) where SEGS
is NIL (empty), a fixnum (1 segment), or a wired simple-vector (2+ segments)."
  (let ((root-p nil)
        (parent-count 0))
    (cond ((eql (aml-peek-u8 cur) #x5C)
           (aml-u8 cur)
           (setf root-p t))
          (t
           (loop while (eql (aml-peek-u8 cur) #x5E)
                 do (aml-u8 cur)
                    (incf parent-count))))
    (let ((b (aml-peek-u8 cur)))
      (cond ((eql b #x00)
             (aml-u8 cur)
             (values root-p parent-count nil))
            ((eql b #x2E)
             (aml-u8 cur)
             (let ((segs (make-wired-vector 2)))
               (setf (svref segs 0) (aml-u32 cur)
                     (svref segs 1) (aml-u32 cur))
               (values root-p parent-count segs)))
            ((eql b #x2F)
             (aml-u8 cur)
             (let* ((count (aml-u8 cur))
                    (segs (make-wired-vector count)))
               (dotimes (i count)
                 (setf (svref segs i) (aml-u32 cur)))
               (values root-p parent-count segs)))
            ((aml-lead-name-char-p b)
             (values root-p parent-count (aml-u32 cur)))
            (t
             (values root-p parent-count nil))))))

;;; Namespace tree operations.

(defun aml-find-child (node name)
  (dolist (child (aml-node-children node) nil)
    (when (eql (aml-node-name child) name)
      (return child))))

(defun aml-ensure-child (parent name &optional (kind :scope))
  (or (aml-find-child parent name)
      (let ((node (make-aml-node :name name :parent parent :kind kind)))
        (push-wired node (aml-node-children parent))
        node)))

(defun aml-init-namespace ()
  (let ((root (make-aml-node :name +aml-name-root+ :kind :scope)))
    (aml-ensure-child root +aml-name-_sb_+ :scope)
    (aml-ensure-child root +aml-name-_gpe+ :scope)
    (aml-ensure-child root +aml-name-_pr_+ :scope)
    (aml-ensure-child root +aml-name-_si_+ :scope)
    (aml-ensure-child root +aml-name-_tz_+ :scope)
    (let ((osi (aml-ensure-child root +aml-name-_osi+ :builtin)))
      (setf (aml-node-value osi) :osi))
    (setf *acpi-aml-root* root)))

(defun aml-resolve-alias (node)
  (let ((cur node)
        (hops 0))
    (loop while (and cur (eql (aml-node-kind cur) :alias) (< hops 8))
          do (setf cur (aml-node-value cur)
                   hops (1+ hops)))
    cur))

(defun aml-resolve-path (scope root-p parent-count segments &key create-p)
  (let ((base (if root-p *acpi-aml-root* scope)))
    (dotimes (i parent-count)
      (when (and base (aml-node-parent base))
        (setf base (aml-node-parent base))))
    (cond
      ((null segments) base)
      ((and (integerp segments) (not root-p) (zerop parent-count) (not create-p))
       (loop while base
             do (let ((hit (aml-find-child base segments)))
                  (when hit
                    (return-from aml-resolve-path (aml-resolve-alias hit))))
                (setf base (aml-node-parent base)))
       nil)
      ((integerp segments)
       (when base
         (setf base (aml-resolve-alias base))
         (if create-p
             (aml-ensure-child base segments :scope)
             (aml-resolve-alias (aml-find-child base segments)))))
      (t
       (dotimes (i (sys.int::simple-vector-length segments)
                 (if create-p base (aml-resolve-alias base)))
         (when (null base)
           (return nil))
         (setf base (aml-resolve-alias base))
         (let ((seg (svref segments i)))
           (setf base (if create-p
                          (aml-ensure-child base seg :scope)
                          (aml-find-child base seg)))))))))

;;; Static namespace loader (parses definitions & data objects from DSDT/SSDT).

(defun aml-parse-field-list (cur end flags scope kind target aux)
  (let ((bit-off 0))
    (loop while (< (aml-cursor-pos cur) end)
          do (let ((b (aml-peek-u8 cur)))
               (cond ((eql b #x00)
                      (aml-u8 cur)
                      (incf bit-off (aml-read-pkg-length cur)))
                     ((eql b #x01)
                      (aml-u8 cur)
                      (setf flags (logior (logand flags (lognot #x0F))
                                          (ldb (byte 4 0) (aml-u8 cur))))
                      (aml-u8 cur))
                     ((eql b #x02)
                      (aml-u8 cur)
                      (if (eql (aml-peek-u8 cur) #x11)
                          (progn (aml-u8 cur) (setf (aml-cursor-pos cur) (aml-read-pkg-end cur)))
                          (aml-read-name-string cur)))
                     ((eql b #x03)
                      (aml-u8 cur) (aml-u8 cur) (aml-u8 cur) (aml-u8 cur))
                     ((aml-lead-name-char-p b)
                      (let* ((name (aml-u32 cur))
                             (width (aml-read-pkg-length cur))
                             (node (aml-ensure-child scope name :field)))
                        (setf (aml-node-kind node) :field
                              (aml-node-value node) (make-aml-field :kind kind :target target :aux aux
                                                                    :bit-offset bit-off :bit-width width
                                                                    :flags flags))
                        (incf bit-off width)))
                     (t (setf (aml-cursor-pos cur) end)))))))

(defun aml-load-package (cur scope var-p)
  (let* ((pkg-end (aml-read-pkg-end cur))
         (raw-count (if var-p (aml-load-term cur scope) (aml-u8 cur)))
         (count (aml-clamp-size (if (integerp raw-count) raw-count 0)))
         (elts (make-wired-vector count 0))
         (idx 0))
    (loop while (and (< (aml-cursor-pos cur) pkg-end) (< idx count))
          do (if (aml-name-start-p (aml-peek-u8 cur))
                 (multiple-value-bind (root-p pcnt segs)
                     (aml-read-name-string cur)
                   (setf (svref elts idx)
                         (make-aml-name-ref :scope scope
                                            :root-p root-p :parent-count pcnt :segments segs)))
                 (setf (svref elts idx) (aml-load-term cur scope)))
             (incf idx))
    (setf (aml-cursor-pos cur) pkg-end)
    (make-aml-package :elements elts)))

(defun aml-load-buffer (cur scope)
  (let* ((pkg-end (aml-read-pkg-end cur))
         (raw-size (aml-load-term cur scope))
         (size (aml-clamp-size (if (integerp raw-size) raw-size 0)))
         (avail (aml-max 0 (- pkg-end (aml-cursor-pos cur))))
         (len (aml-clamp-size (aml-max size avail)))
         (bytes (make-wired-vector len 0)))
    (dotimes (i (aml-min len avail))
      (setf (svref bytes i) (aml-u8 cur)))
    (setf (aml-cursor-pos cur) pkg-end)
    (make-aml-buffer :bytes bytes)))

(defun aml-load-string (cur)
  (let ((start (aml-cursor-pos cur))
        (len 0))
    (loop while (and (not (aml-eof-p cur)) (not (zerop (aml-u8 cur))))
          do (incf len))
    (let* ((clamped (aml-clamp-size len))
           (bytes (make-wired-vector clamped 0))
           (table (aml-cursor-table cur)))
      (dotimes (i clamped (make-aml-buffer :bytes bytes))
        (setf (svref bytes i) (aml-table-u8 table (+ start i)))))))

(defun aml-load-ext-op (cur scope)
  (let ((ext (aml-u8 cur)))
    (case ext
      ((#x01 #x02) ; MutexOp / EventOp
       (multiple-value-bind (root-p pcnt segs)
           (aml-read-name-string cur)
         (when (eql ext #x01) (aml-u8 cur))
         (aml-resolve-path scope root-p pcnt segs :create-p t))
       0)
      (#x80 ; OpRegionOp
       (multiple-value-bind (root-p pcnt segs)
           (aml-read-name-string cur)
         (let* ((space (aml-u8 cur))
                (raw-off (aml-load-term cur scope))
                (raw-len (aml-load-term cur scope))
                (offset (if (integerp raw-off) (logand raw-off +aml-int-mask+) 0))
                (length (if (integerp raw-len) (logand raw-len +aml-int-mask+) 0))
                (node (aml-resolve-path scope root-p pcnt segs :create-p t)))
           (when node
             (setf (aml-node-kind node) :opregion
                   (aml-node-value node) (make-aml-opregion :space space :offset offset :length length
                                                            :device-node (aml-node-parent node))))))
       0)
      (#x81 ; FieldOp
       (let ((pkg-end (aml-read-pkg-end cur)))
         (multiple-value-bind (root-p pcnt segs)
             (aml-read-name-string cur)
           (let* ((flags (aml-u8 cur))
                  (reg-node (aml-resolve-path scope root-p pcnt segs)))
             (when (and reg-node (eql (aml-node-kind reg-node) :opregion))
               (aml-parse-field-list cur pkg-end flags scope :region (aml-node-value reg-node) nil))))
         (setf (aml-cursor-pos cur) pkg-end))
       0)
      ((#x82 #x83 #x84 #x85) ; Device / Processor / PowerRes / ThermalZone
       (let ((pkg-end (aml-read-pkg-end cur)))
         (multiple-value-bind (root-p pcnt segs)
             (aml-read-name-string cur)
           (cond ((eql ext #x83) (aml-u8 cur) (aml-u32 cur) (aml-u8 cur))
                 ((eql ext #x84) (aml-u8 cur) (aml-u16 cur)))
           (let ((node (aml-resolve-path scope root-p pcnt segs :create-p t)))
             (when node
               (when (or (eql ext #x82) (eql ext #x83))
                 (setf (aml-node-kind node) :device))
               (aml-load-block cur pkg-end node))))
         (setf (aml-cursor-pos cur) pkg-end))
       0)
      (#x86 ; IndexFieldOp
       (let ((pkg-end (aml-read-pkg-end cur)))
         (multiple-value-bind (r1 p1 s1)
             (aml-read-name-string cur)
           (multiple-value-bind (r2 p2 s2)
               (aml-read-name-string cur)
             (let ((flags (aml-u8 cur))
                   (idx (aml-resolve-path scope r1 p1 s1))
                   (dat (aml-resolve-path scope r2 p2 s2)))
               (when (and idx dat)
                 (aml-parse-field-list cur pkg-end flags scope :index idx dat)))))
         (setf (aml-cursor-pos cur) pkg-end))
       0)
      (#x87 ; BankFieldOp (skip via PkgLength)
       (setf (aml-cursor-pos cur) (aml-read-pkg-end cur))
       0)
      (#x88 ; DataTableRegionOp
       (aml-read-name-string cur)
       (dotimes (i 3) (aml-load-term cur scope))
       0)
      (t 0))))

(defun aml-load-term (cur scope)
  (when (aml-eof-p cur)
    (return-from aml-load-term 0))
  (let ((op (aml-u8 cur)))
    (case op
      ;; Constants & data objects
      (#x00 0)
      (#x01 1)
      (#xFF +aml-ones+)
      (#x0A (aml-u8 cur))
      (#x0B (aml-u16 cur))
      (#x0C (aml-u32 cur))
      (#x0E (aml-u64 cur))
      (#x0D (aml-load-string cur))
      (#x11 (aml-load-buffer cur scope))
      (#x12 (aml-load-package cur scope nil))
      (#x13 (aml-load-package cur scope t))

      ;; Namespace definitions
      (#x06 ; AliasOp
       (multiple-value-bind (r1 p1 s1)
           (aml-read-name-string cur)
         (multiple-value-bind (r2 p2 s2)
             (aml-read-name-string cur)
           (let ((src (aml-resolve-path scope r1 p1 s1))
                 (dst (aml-resolve-path scope r2 p2 s2 :create-p t)))
             (when (and src dst)
               (setf (aml-node-kind dst) :alias
                     (aml-node-value dst) src)))))
       0)
      (#x08 ; NameOp
       (multiple-value-bind (root-p pcnt segs)
           (aml-read-name-string cur)
         (let ((val (aml-load-term cur scope))
               (node (aml-resolve-path scope root-p pcnt segs :create-p t)))
           (when node
             (setf (aml-node-kind node) :object
                   (aml-node-value node) val))))
       0)
      (#x10 ; ScopeOp (search parent scopes first before creating)
       (let ((pkg-end (aml-read-pkg-end cur)))
         (multiple-value-bind (root-p pcnt segs)
             (aml-read-name-string cur)
           (let ((sc (or (aml-resolve-path scope root-p pcnt segs)
                         (aml-resolve-path scope root-p pcnt segs :create-p t))))
             (when sc (aml-load-block cur pkg-end sc))))
         (setf (aml-cursor-pos cur) pkg-end))
       0)
      (#x14 ; MethodOp
       (let ((pkg-end (aml-read-pkg-end cur)))
         (multiple-value-bind (root-p pcnt segs)
             (aml-read-name-string cur)
           (let* ((flags (aml-u8 cur))
                  (node (aml-resolve-path scope root-p pcnt segs :create-p t)))
             (when node
               (setf (aml-node-kind node) :method
                     (aml-node-value node) (make-aml-method :arg-count (ldb (byte 3 0) flags)
                                                            :table (aml-cursor-table cur)
                                                            :start (aml-cursor-pos cur)
                                                            :end pkg-end)))))
         (setf (aml-cursor-pos cur) pkg-end))
       0)
      (#x15 ; ExternalOp
       (multiple-value-bind (root-p pcnt segs)
           (aml-read-name-string cur)
         (let ((obj-type (aml-u8 cur))
               (arg-count (aml-u8 cur)))
           (when (and (eql obj-type 8)
                      (null (aml-resolve-path scope root-p pcnt segs)))
             (let ((node (aml-resolve-path scope root-p pcnt segs :create-p t)))
               (when node
                 (setf (aml-node-kind node) :external
                       (aml-node-value node) (ldb (byte 3 0) arg-count)))))))
       0)
      (#x5B (aml-load-ext-op cur scope))
      ((#xA0 #xA1 #xA2) ; Skip module-level If / Else / While via PkgLength
       (setf (aml-cursor-pos cur) (aml-read-pkg-end cur))
       0)
      (t 0))))

(defun aml-load-block (cur end scope)
  (let ((saved-end (aml-cursor-end cur)))
    (setf (aml-cursor-end cur) end)
    (loop while (< (aml-cursor-pos cur) end)
          do (aml-load-term cur scope))
    (setf (aml-cursor-end cur) saved-end)))

(defun aml-load-table (address length)
  (when (null *acpi-aml-root*)
    (aml-init-namespace))
  (let* ((table (make-aml-table :address address))
         (cur (make-aml-cursor :table table :pos 0 :end length)))
    (aml-load-block cur length *acpi-aml-root*)))

(defun reset-acpi-aml ()
  (setf *acpi-aml-root* nil
        *acpi-aml-lock* nil))

(defun initialize-acpi-aml ()
  "Load DSDT (from FADT) and any SSDT tables into the AML namespace."
  (setf *acpi-aml-root* nil
        *acpi-aml-lock* (make-mutex "ACPI AML Lock"))
  (let ((fadt (acpi-get-table 'acpi-fadt-table-p)))
    (when (not fadt)
      (return-from initialize-acpi-aml nil))
    (let ((dsdt-addr (let ((x (acpi-fadt-table-x-dsdt fadt)))
                       (if (and x (not (zerop x))) x (acpi-fadt-table-dsdt fadt))))
          (pmap-size (- +physical-map-end+ +physical-map-base+)))
      (when (or (null dsdt-addr)
                (<= dsdt-addr 0)
                (>= (+ dsdt-addr +acpi-header-length+) pmap-size))
        (return-from initialize-acpi-aml nil))
      (ensure-acpi-table-accessible dsdt-addr)
      (let ((dsdt-sig (physical-memref-unsigned-byte-32 (+ dsdt-addr +acpi-header-signature-offset+)))
            (dsdt-len (physical-memref-unsigned-byte-32 (+ dsdt-addr +acpi-header-length-offset+))))
        (when (and (eql dsdt-sig +aml-sig-dsdt+)
                   (> dsdt-len +acpi-header-length+)
                   (<= (+ dsdt-addr dsdt-len) pmap-size)
                   (acpi-checksum-range dsdt-addr dsdt-len))
          (aml-init-namespace)
          (aml-load-table (+ dsdt-addr +acpi-header-length+)
                          (- dsdt-len +acpi-header-length+))
          (when *acpi*
            (dotimes (i (sys.int::simple-vector-length *acpi*))
              (let ((tbl (svref *acpi* i)))
                (when (and (acpi-table-header-p tbl)
                           (eql (acpi-table-header-signature tbl) +aml-sig-ssdt+))
                  (let ((addr (acpi-table-header-address tbl))
                        (len (acpi-table-header-length tbl)))
                    (when (and (> len +acpi-header-length+)
                               (acpi-checksum-range addr len))
                      (aml-load-table (+ addr +acpi-header-length+)
                                      (- len +acpi-header-length+))))))))
          (debug-print-line "ACPI AML loaded DSDT (" (- dsdt-len +acpi-header-length+) " bytes).")
          t)))))

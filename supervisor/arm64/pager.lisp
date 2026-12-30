(in-package :mezzano.supervisor)

(defconstant +arm64-tte-present+            #x001)
(defconstant +arm64-tte-not-block+          #x002
  "Set when page is either a page table or a final ttl3 page.")
(defconstant +arm64-tte-accessed+           #x400)
(defconstant +arm64-tte-ap+                 (byte 2 6))
(defconstant +arm64-tte-ap-prw-una+         0 "Prot RW, user not accessible")
(defconstant +arm64-tte-ap-prw-urw+         1 "Prot RW, user RW")
(defconstant +arm64-tte-ap-pro-una+         2 "Prot RO, user not accessible")
(defconstant +arm64-tte-ap-pro-uro+         3 "Prot RO, user RO")
(defconstant +arm64-tte-accessed+           #x400)
(defconstant +arm64-tte-sh+                 (byte 2 8))
(defconstant +arm64-tte-sh-non-shareable+   0)
(defconstant +arm64-tte-sh-outer-shareable+ 2)
(defconstant +arm64-tte-sh-inner-shareable+ 3)

(defconstant +arm64-tte-attr-index+         (byte 3 2))
(defconstant +arm64-tte-attr-index-mask+    #x1C)

;;; Memory type conversion.
;;; The MAIR layout is owned by MEMATTR-INITIALIZE-CPU (ARM64/CPU.LISP),
;;; and duplicated in the early boot asm that runs before Lisp starts.
;;;   0: Normal write-back        (#xFF)
;;;   1: Normal write-through     (#xAA)
;;;   2: Device-nGnRnE            (#x00)
;;;   3: Normal non-cacheable     (#x44)
(defun effective-memory-type (type)
  "Return the hardware memory type TYPE is implemented as on this CPU."
  (check-memory-type type))

(defun memattr-pte-bits (type)
  "Convert TYPE to an arm64 MAIR slot index."
  (ecase (effective-memory-type type)
    (:write-back +arm64-mair-slot-write-back+)
    (:write-through +arm64-mair-slot-write-through+)
    (:write-combining +arm64-mair-slot-write-combining+)
    (:uncached +arm64-mair-slot-device+)))

(defun pte-memattr (entry)
  "Decode an arm64 PTE's MAIR slot index into an effective memory type.
Returns NIL for slot indices that do not correspond to a canonical type."
  ;; Slot indices match the +ARM64-MAIR-SLOT-*+ constants in ARM64/CPU.LISP.
  (case (ldb +arm64-tte-attr-index+ entry)
    (0 :write-back)
    (1 :write-through)
    (2 :uncached)
    (3 :write-combining)
    (otherwise nil)))

(defun pmap-page-memattr (phys)
  "Return the effective memory type of PHYS in the direct physical map, or NIL if unmapped.
Handles 1 GiB/2 MiB block descriptors and 4 KiB page descriptors."
  (let* ((addr (convert-to-pmap-address phys))
         (ttl0 (convert-to-pmap-address (if (logbitp 63 addr)
                                            (%ttbr1-el1)
                                            (%ttbr0-el1))))
         (e0 (page-table-entry ttl0 (address-l4-bits addr))))
    (when (not (pte-page-present-p e0))
      (return-from pmap-page-memattr nil))
    (let* ((ttl1 (convert-to-pmap-address (pte-physical-address e0)))
           (e1 (page-table-entry ttl1 (address-l3-bits addr))))
      (when (not (pte-page-present-p e1))
        (return-from pmap-page-memattr nil))
      (when (not (logtest e1 +arm64-tte-not-block+))
        (return-from pmap-page-memattr (pte-memattr e1)))
      (let* ((ttl2 (convert-to-pmap-address (pte-physical-address e1)))
             (e2 (page-table-entry ttl2 (address-l2-bits addr))))
        (when (not (pte-page-present-p e2))
          (return-from pmap-page-memattr nil))
        (when (not (logtest e2 +arm64-tte-not-block+))
          (return-from pmap-page-memattr (pte-memattr e2)))
        (let* ((ttl3 (convert-to-pmap-address (pte-physical-address e2)))
               (e3 (page-table-entry ttl3 (address-l1-bits addr))))
          (when (pte-page-present-p e3)
            (pte-memattr e3)))))))

(defun update-pte-cache-mode (pte cache-mode)
  "Update the MAIR slot index of the PTE at PTE, preserving all other bits.
Returns the new PTE value. The caller must shoot down the TLB."
  (let ((slot (memattr-pte-bits cache-mode)))
    (loop
       (let* ((old (page-table-entry pte 0))
              (new (dpb slot +arm64-tte-attr-index+
                        (logand old (lognot +arm64-tte-attr-index-mask+)))))
         (when (eql (ext:cas (page-table-entry pte) old new) old)
           (return new))))))

(defconstant +arm64-tte-copy-on-write+ #x0080000000000000)
(defconstant +arm64-tte-writable+      #x0100000000000000)
(defconstant +arm64-tte-dirty+         #x0200000000000000)
(defconstant +arm64-tte-address-mask+  #x00007ffffffff000)

(sys.int::define-lap-function %tlbi.vmalle1 (())
  (:gc :no-frame :layout #*)
  (mezzano.lap.arm64:tlbi.vmalle1)
  (mezzano.lap.arm64:ret))

(sys.int::define-lap-function %tlbi.vaae1 ((va))
  (:gc :no-frame :layout #*)
  (mezzano.lap.arm64:asr :x9 :x0 #.sys.int::+n-fixnum-bits+)
  (mezzano.lap.arm64:tlbi.vaae1 :x9)
  (mezzano.lap.arm64:ret))

(sys.int::define-lap-function %tlbi.vmalle1is (())
  (:gc :no-frame :layout #*)
  (mezzano.lap.arm64:tlbi.vmalle1is)
  (mezzano.lap.arm64:ret))

(sys.int::define-lap-function %tlbi.vaae1is ((va))
  (:gc :no-frame :layout #*)
  (mezzano.lap.arm64:asr :x9 :x0 #.sys.int::+n-fixnum-bits+)
  (mezzano.lap.arm64:tlbi.vaae1is :x9)
  (mezzano.lap.arm64:ret))

(defun flush-tlb-single (address)
  (%dsb.ishst)
  (%tlbi.vaae1is (ldb (byte 44 12) address))
  (%dsb.ish)
  (%isb))

(defun flush-tlb ()
  (%dsb.ishst)
  (%tlbi.vmalle1is)
  (%dsb.ish)
  (%isb))

(defun address-l4-bits (address) (ldb (byte 9 39) address))
(defun address-l3-bits (address) (ldb (byte 9 30) address))
(defun address-l2-bits (address) (ldb (byte 9 21) address))
(defun address-l1-bits (address) (ldb (byte 9 12) address))

(declaim (inline page-table-entry
                 (setf page-table-entry)
                 (ext:cas page-table-entry)))
(defun page-table-entry (page-table &optional (index 0))
  (sys.int::memref-unsigned-byte-64 page-table index))

(defun (setf page-table-entry) (value page-table &optional (index 0))
  (prog1
      (setf (sys.int::memref-unsigned-byte-64 page-table index) value)
    (%dc.cvau (+ page-table (* index 8)))))

(defun (ext:cas page-table-entry) (old new so fo page-table &optional (index 0))
  (prog1
      (ext:cas (sys.int::memref-unsigned-byte-64 page-table index) old new so fo)
    (%dc.cvau (+ page-table (* index 8)))))

(defun make-pte (frame &key writable (present t) block wired dirty copy-on-write (cache-mode :write-back))
  (logior (ash frame 12)
          (if present
              (logior +arm64-tte-present+
                      +arm64-tte-accessed+
                      (dpb +arm64-tte-sh-inner-shareable+
                           +arm64-tte-sh+
                           0))
              0)
          (if block
              0
              +arm64-tte-not-block+)
          (if writable
              (logior +arm64-tte-writable+
                      (if (or wired dirty)
                          ;; Wired or dirty pages get marked as
                          ;; writable right away.
                          (logior (dpb +arm64-tte-ap-prw-una+
                                       +arm64-tte-ap+
                                       0)
                                  +arm64-tte-dirty+)
                          ;; Otherwise they are RO and the dirty bit emulation
                          ;; will mark them RW when written to.
                          (dpb +arm64-tte-ap-pro-una+
                               +arm64-tte-ap+
                               0)))
              (dpb +arm64-tte-ap-pro-una+
                   +arm64-tte-ap+
                   0))
          (if copy-on-write
              +arm64-tte-copy-on-write+
              0)
          (dpb (memattr-pte-bits cache-mode)
               +arm64-tte-attr-index+
               0)))

(defun pte-physical-address (pte)
  (logand pte +arm64-tte-address-mask+))

(declaim (inline update-pte-bits))
(defun update-pte-bits (entry writable writablep dirty dirtyp)
  (when writablep
    (setf entry (if writable
                    (logior entry +arm64-tte-writable+)
                    (logand entry (lognot +arm64-tte-writable+))))
    (setf (ldb +arm64-tte-ap+ entry)
          +arm64-tte-ap-pro-una+))
  (when dirtyp
    (setf entry (if dirty
                    (logior entry +arm64-tte-dirty+)
                    (logand entry (lognot +arm64-tte-dirty+)))))
  entry)

(defun update-pte (pte &key (writable nil writablep) (dirty nil dirtyp))
  (loop
     (let* ((old-entry (page-table-entry pte))
            (new-entry (update-pte-bits old-entry writable writablep dirty dirtyp)))
       (when (eql (sys.int::cas (page-table-entry pte) old-entry new-entry) old-entry)
         (return new-entry)))))

(defun update-pte-atomic (pte pte-value &key (writable nil writablep) (dirty nil dirtyp))
  (let ((new-entry (update-pte-bits pte-value writable writablep dirty dirtyp)))
    (eql (sys.int::cas (page-table-entry pte) pte-value new-entry) pte-value)))

(defun pte-page-present-p (pte)
  (logtest +arm64-tte-present+ pte))

(defun page-present-p (page-table &optional (index 0))
  (pte-page-present-p (page-table-entry page-table index)))

(defun pte-page-writable-p (pte)
  (logtest +arm64-tte-writable+ pte))

(defun page-writable-p (page-table &optional (index 0))
  (pte-page-writable-p (page-table-entry page-table index)))

(defun pte-page-copy-on-write-p (pte)
  (logtest +arm64-tte-copy-on-write+ pte))

(defun page-copy-on-write-p (page-table &optional (index 0))
  (pte-page-copy-on-write-p (page-table-entry page-table index)))

(defun page-dirty-p (page-table &optional (index 0))
  (logtest +arm64-tte-dirty+
           (page-table-entry page-table index)))

(defun descend-page-table (page-table index allocate)
  (if (not (page-present-p page-table index))
      (when allocate
        ;; No PT. Allocate one.
        (let* ((frame (pager-allocate-page :new-type :page-table))
               (addr (convert-to-pmap-address (ash frame 12))))
          (zeroize-page addr)
          (setf (page-table-entry page-table index) (make-pte frame :writable t))
          addr))
      (convert-to-pmap-address (pte-physical-address (page-table-entry page-table index)))))

(defun get-pte-for-address (address &optional (allocate t))
  (let* ((ttl0 (convert-to-pmap-address (if (logbitp 63 address)
                                            (%ttbr1-el1)
                                            (%ttbr0-el1))))
         (ttl1           (descend-page-table ttl0 (address-l4-bits address) allocate))
         (ttl2 (and ttl1 (descend-page-table ttl1 (address-l3-bits address) allocate)))
         (ttl3 (and ttl2 (descend-page-table ttl2 (address-l2-bits address) allocate))))
    (and ttl3 (+ ttl3 (* 8 (address-l1-bits address))))))

(defun map-ptes-ttl2 (ttl2 ttl2e start end fn)
  (let ((entry (page-table-entry ttl2 ttl2e)))
    (when (logtest entry +arm64-tte-present+)
      (loop
         with ttl3 = (convert-to-pmap-address (logand entry +arm64-tte-address-mask+))
         for i from (align-down start #x0000000000001000) below (align-up end #x0000000000001000) by #x0000000000001000
         for ttl3e = (ldb (byte 9 12) i)
         do
           (funcall fn i (+ ttl3 (* ttl3e 8)))))))

(defun map-ptes-ttl1 (ttl1 ttl1e start end fn)
  (let ((entry (page-table-entry ttl1 ttl1e)))
    (when (logtest entry +arm64-tte-present+)
      (loop
         with ttl2 = (convert-to-pmap-address (logand entry +arm64-tte-address-mask+))
         for i from (align-down start #x0000000000200000) below (align-up end #x0000000000200000) by #x0000000000200000
         for ttl2e = (ldb (byte 9 21) i)
         do
           (map-ptes-ttl2 ttl2 ttl2e
                          (max start i)
                          (min end (+ i #x0000000000200000))
                          fn)))))

(defun map-ptes-ttl0 (ttl0 ttl0e start end fn)
  (let ((entry (page-table-entry ttl0 ttl0e)))
    (when (logtest entry +arm64-tte-present+)
      (loop
         with ttl1 = (convert-to-pmap-address (logand entry +arm64-tte-address-mask+))
         for i from (align-down start #x0000000040000000) below (align-up end #x0000000040000000) by #x0000000040000000
         for ttl1e = (ldb (byte 9 30) i)
         do
           (map-ptes-ttl1 ttl1 ttl1e
                          (max start i)
                          (min end (+ i #x0000000040000000))
                          fn)))))

(defun map-ptes (start end fn &key sparse)
  "Visit all visible page table entries from START to END.
If SPARSE is true, then PTEs that don't exist in the range won't be visited;
otherwise FN will be called with a NIL PTE for those entries."
  (cond (sparse
         (loop
            with start-ttl0e = (ldb (byte 9 39) (align-down start #x0000008000000000))
            with end-ttl0e = (ldb (byte 9 39) (align-up end #x0000008000000000))
            with ttl0 = (convert-to-pmap-address (if (logbitp 63 start)
                                                     (%ttbr1-el1)
                                                     (%ttbr0-el1)))
            for ttl0e from start-ttl0e below end-ttl0e
            for address from (align-down start #x0000008000000000) by #x0000008000000000
            do
              (map-ptes-ttl0 ttl0 ttl0e
                             (max start address)
                             (min end (+ address #x0000008000000000))
                             fn)))
        (t
         (loop
            for page from start below end by #x1000
            for pte = (get-pte-for-address page nil)
            when (or (not sparse) pte)
            do (funcall fn page pte)))))

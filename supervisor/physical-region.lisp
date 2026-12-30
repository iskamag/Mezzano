;;;; Dedicated virtual mappings for physical memory ranges (device MMIO, etc).
;;;;
;;;; Unlike MAP-PHYSICAL-RANGE, which installs attributes in the shared direct
;;;; map, these mappings get their own virtual address range so that ranges
;;;; outside the direct physical map (for example 64-bit PCI BARs above 512 GiB)
;;;; can be mapped, and so that device attributes don't change global direct-map
;;;; entries.
;;;;
;;;; Cache attributes are still uniform per physical page: a new region is
;;;; rejected if it overlaps an existing direct-map or physical-region mapping
;;;; with a different effective memory type.

(in-package :mezzano.supervisor)

(defconstant +physical-region-virtual-address-base+
  (logior (ash -1 48) #x900000000000)
  "Start of the virtual address range used for dedicated physical mappings.")

(defconstant +physical-region-record-count+ 128)

(sys.int::defglobal *physical-region-virtual-address-bump*)
(sys.int::defglobal *physical-region-records*)

(defstruct (physical-region
             (:area :wired)
             (:constructor make-physical-region))
  physical-address
  virtual-address
  length
  cache-mode
  name)

(defun initialize-physical-regions ()
  (setf *physical-region-virtual-address-bump* +physical-region-virtual-address-base+
        *physical-region-records* (sys.int::make-simple-vector
                                   (* 3 +physical-region-record-count+)
                                   :wired))
  ;; Wired simple-vectors are zero-filled; 0 marks an unused record.
  (values))

(defun physical-region-record-check (base end effective)
  "Reject overlap with a recorded physical-region mapping of a different type.
Returns NIL if ok, or the conflicting existing effective memory type."
  (let ((records *physical-region-records*))
    (dotimes (i +physical-region-record-count+ nil)
      (let ((index (* i 3)))
        (let ((old-base (svref records index)))
          (unless (eql old-base 0)
            (let ((old-end (+ old-base (svref records (1+ index))))
                  (old-mode (svref records (+ index 2))))
              (when (and (< base old-end) (< old-base end))
                (unless (eql old-mode effective)
                  (return old-mode))))))))))

(defun physical-region-record-add (base length effective)
  (let ((records *physical-region-records*))
    (dotimes (i +physical-region-record-count+)
      (let ((index (* i 3)))
        (when (eql (svref records index) 0)
          (setf (svref records index) base
                (svref records (1+ index)) length
                (svref records (+ index 2)) effective)
          (return-from physical-region-record-add t)))))
  nil)

(defun physical-region-record-remove (base length)
  (let ((records *physical-region-records*))
    (dotimes (i +physical-region-record-count+ nil)
      (let ((index (* i 3)))
        (when (and (eql (svref records index) base)
                   (eql (svref records (1+ index)) length))
          (setf (svref records index) 0
                (svref records (1+ index)) 0
                (svref records (+ index 2)) 0)
          (return-from physical-region-record-remove t))))))

(defun map-physical-region-in-pager (physical-address length cache-mode)
  "Install dedicated virtual PTEs for [PHYSICAL-ADDRESS, PHYSICAL-ADDRESS + LENGTH).
Must run on a wired stack (either during early boot or via PAGER-RPC) so it
cannot page-fault while holding *VM-LOCK*. Returns the mapped virtual address,
:CONFLICT (with *PHYSICAL-MAP-CONFLICT-* populated), or :FULL."
  (let ((effective (effective-memory-type cache-mode))
        (end (+ physical-address length)))
    (with-rw-lock-write (*vm-lock*)
      ;; Check direct-map attributes for aliased pages (huge-page aware).
      (let ((pmap-size (- +physical-map-end+ +physical-map-base+)))
        (when (<= end pmap-size)
          (dotimes (i (truncate length #x1000))
            (let* ((phys (+ physical-address (* i #x1000)))
                   (existing (pmap-page-memattr phys)))
              (when (and existing (not (eql existing effective)))
                (setf *physical-map-conflict-address* phys
                      *physical-map-conflict-existing* existing)
                (return-from map-physical-region-in-pager :conflict))))))
      (let ((conflict (physical-region-record-check physical-address end effective)))
        (when conflict
          (setf *physical-map-conflict-address* physical-address
                *physical-map-conflict-existing* conflict)
          (return-from map-physical-region-in-pager :conflict)))
      (when (not (physical-region-record-add physical-address length effective))
        (return-from map-physical-region-in-pager :full))
      (let ((virtual (sys.int::atomic-incf *physical-region-virtual-address-bump*
                                           length)))
        (dotimes (i (truncate length #x1000))
          (let* ((offset (* i #x1000))
                 (pte (get-pte-for-address (+ virtual offset))))
            (setf (page-table-entry pte 0)
                  (make-pte (truncate (+ physical-address offset) #x1000)
                            :writable t
                            :wired t
                            :dirty t
                            :cache-mode cache-mode))))
        virtual))))

(defun map-physical-region (physical-address length name cache-mode)
  "Map [PHYSICAL-ADDRESS, PHYSICAL-ADDRESS + LENGTH) at a dedicated virtual
address with CACHE-MODE. PHYSICAL-ADDRESS and LENGTH must be page aligned.
Returns a PHYSICAL-REGION."
  (check-memory-type cache-mode)
  (unless (and (page-aligned-p physical-address)
               (page-aligned-p length)
               (plusp length))
    (error "Unaligned or empty physical region: ~X ~X" physical-address length))
  (let ((result (if *paging-disk*
                    (pager-rpc 'map-physical-region-in-pager physical-address length cache-mode)
                    (map-physical-region-in-pager physical-address length cache-mode))))
    (cond ((eql result :conflict)
           (if *paging-disk*
               (error "Memory type conflict for ~A at ~X (~X bytes): requested ~S, existing ~S."
                      name *physical-map-conflict-address* length cache-mode
                      *physical-map-conflict-existing*)
               (panic "Memory type conflict for " name " at " *physical-map-conflict-address*
                      ": requested " cache-mode ", existing " *physical-map-conflict-existing*)))
          ((eql result :full)
           (if *paging-disk*
               (error "Too many physical regions")
               (panic "Too many physical regions")))
          (t
           (make-physical-region :physical-address physical-address
                                 :virtual-address result
                                 :length length
                                 :cache-mode cache-mode
                                 :name name)))))

(defun unmap-physical-region-in-pager (virtual length physical-address)
  (with-rw-lock-write (*vm-lock*)
    (dotimes (i (truncate length #x1000))
      (let ((pte (get-pte-for-address (+ virtual (* i #x1000)) nil)))
        (when pte
          (setf (page-table-entry pte 0) (make-pte 0 :present nil)))))
    (when (and physical-address (not (zerop physical-address)))
      (physical-region-record-remove physical-address length))
    (begin-tlb-shootdown)
    (tlb-shootdown-range virtual length)
    (finish-tlb-shootdown))
  nil)

(defun unmap-physical-region (region)
  "Unmap a physical region created by MAP-PHYSICAL-REGION."
  (let ((virtual (physical-region-virtual-address region))
        (length (physical-region-length region))
        (physical (physical-region-physical-address region)))
    (if *paging-disk*
        (pager-rpc 'unmap-physical-region-in-pager virtual length physical)
        (unmap-physical-region-in-pager virtual length physical)))
  (values))

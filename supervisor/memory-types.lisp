;;;; Abstract CPU memory types.
;;;;
;;;; These are the only cache attributes the pager understands. Hardware
;;;; encodings (x86-64 PAT/PCD/PWT bits, arm64 MAIR indices) live in the
;;;; architecture pager files; callers never see them.

(in-package :mezzano.supervisor)

(defconstant +memory-types+ '(:write-back :write-through :write-combining :uncached)
  "The canonical set of memory types.")

(defun valid-memory-type-p (type)
  (member type +memory-types+ :test #'eql))

(defun check-memory-type (type)
  "Validate TYPE as a canonical memory type and return it."
  (unless (valid-memory-type-p type)
    (error "Unknown memory type ~S, expected one of ~S." type +memory-types+))
  type)

;;;; Memory ordering.
;;;;
;;;; Contract:
;;;; - WRITE-FENCE orders all prior CPU memory accesses before any later
;;;;   access. Use before writing a device doorbell or register that consumes
;;;;   previously written memory (DMA descriptors, queues, etc).
;;;; - WRITE-COMBINING-FENCE drains pending write-combining stores to memory
;;;;   so a device reading the memory observes them. Use on write-combining
;;;;   buffers before handing ownership to the device.

(defun write-fence ()
  "Order all prior writes before any subsequent memory access."
  (sys.int::dma-write-barrier))

(defun write-combining-fence ()
  "Drain pending write-combining stores so they are visible to devices."
  (sys.int::write-combining-fence))

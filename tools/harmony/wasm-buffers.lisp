;;;; libmixed stores wasm32 offsets in its buffer descriptors. Native Lisp
;;;; addresses are not meaningful there. Mirror each pack/buffer only when
;;;; a Lisp segment accesses its data, never between two C segments.
(defpackage #:mixed-wasm
  (:use #:cl)
  (:export #:make-static-vector #:static-vector-pointer #:free-static-vector
           #:replace-foreign-memory #:sync-buffer))

(in-package #:mixed-wasm)

(defvar *storage* (make-hash-table :test 'eq))

(defun make-static-vector (size &key element-type (initial-element (if (eq element-type 'single-float) 0f0 0)))
  (let* ((data (make-array size :element-type element-type :initial-element initial-element))
         (width (if (eq element-type 'single-float) 4 1))
         (pointer (cffi:foreign-funcall "calloc" :size (max 1 size) :size width :pointer)))
    (when (cffi:null-pointer-p pointer) (error "Out of WASM buffer memory"))
    (setf (gethash data *storage*) pointer)
    data))

(defun static-vector-pointer (data &key (offset 0))
  (cffi:inc-pointer (or (gethash data *storage*) (error "Unregistered audio buffer"))
                    (* offset (if (eq 'single-float (array-element-type data)) 4 1))))

(defun free-static-vector (data)
  (when (gethash data *storage*)
    (cffi:foreign-free (gethash data *storage*))
    (remhash data *storage*)))

(defun replace-foreign-memory (to from bytes)
  (let ((memory (wasm2cl:wasm-context-memory (cffi-sys::reactor)))
        (dst (cffi:pointer-address to))
        (src (cffi:pointer-address from)))
    (replace memory memory :start1 dst :end1 (+ dst bytes) :start2 src :end2 (+ src bytes))))

(defun sync-buffer (data start size read-p)
  (let ((memory (wasm2cl:wasm-context-memory (cffi-sys::reactor)))
        (base (cffi:pointer-address (static-vector-pointer data))))
    (if (eq 'single-float (array-element-type data))
        (loop for i from start below (+ start size) for offset = (+ base (* 4 i))
              do (if read-p
                     (setf (aref data i) (nibbles:ieee-single-ref/le memory offset))
                     (setf (nibbles:ieee-single-ref/le memory offset) (aref data i))))
        (if read-p
            (replace data memory :start1 start :end1 (+ start size) :start2 (+ base start))
            (replace memory data :start1 (+ base start) :start2 start :end2 (+ start size))))))

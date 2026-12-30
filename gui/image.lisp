;;;; Image support

(in-package :mezzano.gui.image)

;; FIXME: This should probably be weak.
;; ### Normal weakness seems excessive. Soft references?
(defvar *image-cache* (make-hash-table :test 'equal :synchronized t))

(defun flush-image-cache ()
  (clrhash *image-cache*)
  (values))

(defclass octet-input-stream (mezzano.gray:fundamental-binary-input-stream)
  ((%vector :initarg :vector :reader octet-stream-vector)
   (%pos :initform 0 :accessor octet-stream-pos)
   (%end :initarg :end :reader octet-stream-end)))

(defmethod mezzano.gray:stream-element-type ((stream octet-input-stream))
  '(unsigned-byte 8))

(defmethod mezzano.gray:stream-file-position ((stream octet-input-stream)
                                              &optional (position-spec nil position-specp))
  (cond (position-specp
         (setf (octet-stream-pos stream)
               (case position-spec
                 (:start 0)
                 (:end (octet-stream-end stream))
                 (t (max 0 (min position-spec (octet-stream-end stream)))))))
        (t (octet-stream-pos stream))))

(defmethod mezzano.gray:stream-file-length ((stream octet-input-stream))
  (octet-stream-end stream))

(defmethod mezzano.gray:stream-read-byte ((stream octet-input-stream))
  (let ((pos (octet-stream-pos stream)))
    (if (>= pos (octet-stream-end stream))
        :eof
        (prog1 (aref (octet-stream-vector stream) pos)
          (setf (octet-stream-pos stream) (1+ pos))))))

(defmethod mezzano.gray:stream-read-sequence ((stream octet-input-stream) sequence &optional (start 0) end)
  (let* ((end (or end (length sequence)))
         (pos (octet-stream-pos stream))
         (avail (- (octet-stream-end stream) pos))
         (count (min (- end start) avail)))
    (when (plusp count)
      (replace sequence (octet-stream-vector stream)
               :start1 start :end1 (+ start count)
               :start2 pos :end2 (+ pos count))
      (setf (octet-stream-pos stream) (+ pos count)))
    (+ start count)))

(defun load-jpeg-stream (stream)
  (ignore-errors
    (multiple-value-bind (data height width channels)
        (jpeg:decode-stream stream)
      (transcode-cl-jpeg-buffer (mezzano.gui:make-surface width height)
                                0 0
                                data width height channels))))

(defun load-jpeg (path)
  (ignore-errors
    (with-open-file (stream path :element-type '(unsigned-byte 8))
      (load-jpeg-stream stream))))

(defun transcode-cl-jpeg-buffer (destination-surface x-offset y-offset data width height channels)
  (when (not (or (eql channels 3) (eql channels 1)))
    (error "Unsupported JPEG image, too many or too few channels."))
  (when (not (eql (mezzano.gui:surface-format destination-surface) :argb32))
    (error "Unsupported destination surface format ~S."
           (mezzano.gui:surface-format destination-surface)))
  (let* ((dest-array (mezzano.gui:surface-pixels destination-surface))
         (dest-width (mezzano.gui:surface-width destination-surface))
         (dest-height (mezzano.gui:surface-height destination-surface)))
    (check-type dest-array (simple-array (unsigned-byte 32) (* *)))
    (check-type data (simple-array (unsigned-byte 8) (*)))
    (assert (<= 0 x-offset (+ x-offset width) dest-width))
    (assert (<= 0 y-offset (+ y-offset height) dest-height))
    (locally
      (declare (type fixnum dest-width dest-height channels)
               (type (simple-array (unsigned-byte 32) (* *)) dest-array)
               (type (simple-array (unsigned-byte 8) (*)) data)
               (optimize speed (safety 0)))
      (if (eql channels 1)
          (loop
             for y fixnum below height do
               (loop
                  for x fixnum below width
                  for src-idx fixnum = (+ (the fixnum (* y width)) x)
                  for dst-idx fixnum = (+ (the fixnum (* (the fixnum (+ y-offset y)) dest-width))
                                          (the fixnum (+ x-offset x)))
                  for g fixnum = (aref data src-idx)
                  do (setf (row-major-aref dest-array dst-idx)
                           (the fixnum
                                (logior #xFF000000
                                        (the fixnum (ash g 16))
                                        (the fixnum (ash g 8))
                                        g)))))
          (loop
             for y fixnum below height do
               (loop
                  for x fixnum below width
                  for src-idx fixnum = (* (the fixnum (+ (the fixnum (* y width)) x)) 3)
                  for dst-idx fixnum = (+ (the fixnum (* (the fixnum (+ y-offset y)) dest-width))
                                          (the fixnum (+ x-offset x)))
                  do (setf (row-major-aref dest-array dst-idx)
                           (the fixnum
                                (logior #xFF000000
                                        (the fixnum (ash (aref data (the fixnum (+ src-idx 2))) 16))
                                        (the fixnum (ash (aref data (the fixnum (+ src-idx 1))) 8))
                                        (aref data src-idx))))))))
    destination-surface))

(defun png-to-surface (png)
  (let* ((data (png-read:image-data png))
         (width (png-read:width png))
         (height (png-read:height png))
         (array (make-array (list height width) :element-type '(unsigned-byte 32))))
    (ecase (png-read:colour-type png)
      (:truecolor-alpha
       (dotimes (y height)
         (dotimes (x width)
           (setf (aref array y x) (logior (ash (aref data x y 0) 16)
                                          (ash (aref data x y 1) 8)
                                          (aref data x y 2)
                                          (ash (aref data x y 3) 24))))))
      (:truecolor
       (dotimes (y height)
         (dotimes (x width)
           (setf (aref array y x) (logior (ash (aref data x y 0) 16)
                                          (ash (aref data x y 1) 8)
                                          (aref data x y 2)
                                          (ash #xFF 24))))))
      (:greyscale
       (dotimes (y height)
         (dotimes (x width)
           (let ((g (aref data x y)))
             (setf (aref array y x) (logior (ash #xFF 24) (ash g 16) (ash g 8) g))))))
      (:greyscale-alpha
       (dotimes (y height)
         (dotimes (x width)
           (let ((g (aref data x y 0))
                 (a (aref data x y 1)))
             (setf (aref array y x) (logior (ash a 24) (ash g 16) (ash g 8) g)))))))
    (mezzano.gui:make-surface-from-array array)))

(defun load-png-stream (stream)
  (ignore-errors
    (png-to-surface (png-read:read-png-datastream stream))))

(defun load-png (path)
  (ignore-errors
    (png-to-surface (png-read:read-png-file path))))

(defun load-image-from-octets (octets &key (start 0) end)
  "Decode a JPEG or PNG image directly from an (unsigned-byte 8) vector."
  (let* ((end (or end (length octets)))
         (vec (if (and (zerop start) (eql end (length octets)))
                  octets
                  (subseq octets start end)))
         (len (length vec)))
    (when (>= len 4)
      (cond
        ;; JPEG SOI marker: FF D8
        ((and (eql (aref vec 0) #xFF) (eql (aref vec 1) #xD8))
         (load-jpeg-stream (make-instance 'octet-input-stream :vector vec :end len)))
        ;; PNG signature: 89 50 4E 47
        ((and (eql (aref vec 0) #x89) (eql (aref vec 1) #x50)
              (eql (aref vec 2) #x4E) (eql (aref vec 3) #x47))
         (load-png-stream (make-instance 'octet-input-stream :vector vec :end len)))
        (t
         (or (load-jpeg-stream (make-instance 'octet-input-stream :vector vec :end len))
             (load-png-stream (make-instance 'octet-input-stream :vector vec :end len))))))))

(defun load-image (path)
  (let* ((truename (truename path))
         (image (gethash truename *image-cache*)))
    (unless image
      (setf image (or (load-jpeg truename)
                      (load-png truename)
                      (error "Unable to load ~S." path)))
      (setf (gethash truename *image-cache*) image))
    image))

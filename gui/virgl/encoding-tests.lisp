;;;; GPU-independent regression checks. Load after mezzano-virgl.
(in-package :mezzano.gui.virgl)

(defun test-shader-encoding ()
  ;; Exercise the last byte before a boundary, exact boundaries, multiple
  ;; continuations, UTF-8, padding, and the initial stream-output header.
  (dolist (size '(0 1 2 3 1448 1449 1450 1472 1473 1474 2949 6000))
    (dolist (outputs '(nil ((0 0 4 0 0 0))))
      (let* ((text (concatenate 'string (make-string size :initial-element #\x) "λ"))
             (bytes (mezzano.internals::encode-utf-8-string text :eol-style :lf :nul-terminate t))
             (chunks (encode-create-shader 42 +pipe-shader-fragment+ text 123
                                           '(16 0 0 0) outputs))
             (offset 0))
        (loop for chunk in chunks
              for firstp = t then nil
              for header = (ext:ub32ref/le chunk 0)
              for text-start = (if (and firstp outputs) 48 24)
              for copied = (min (- (length bytes) offset)
                               (- (length chunk) text-start))
              do (assert (<= (length chunk) 1500))
                 (assert (= (mod (length chunk) 4) 0))
                 (assert (= (ldb (byte 8 0) header) +virgl-ccmd-create-object+))
                 (assert (= (ldb (byte 8 8) header) +virgl-object-shader+))
                 (assert (= (* (1+ (ldb (byte 16 16) header)) 4) (length chunk)))
                 (assert (= (ext:ub32ref/le chunk 4) 42))
                 (assert (= (ext:ub32ref/le chunk 8) +pipe-shader-fragment+))
                 (assert (= (ext:ub32ref/le chunk 12)
                            (if firstp (length bytes) (logior #x80000000 offset))))
                 (assert (= (ext:ub32ref/le chunk 16) 123))
                 (assert (= (ext:ub32ref/le chunk 20) (if (and firstp outputs) 1 0)))
                 (assert (equalp (subseq chunk text-start (+ text-start copied))
                                 (subseq bytes offset (+ offset copied))))
                 (assert (every #'zerop (subseq chunk (+ text-start copied))))
                 (incf offset copied))
        (assert (= offset (length bytes))))))
  (dolist (token-count '(nil 0 -1 4294967296))
    (assert (handler-case
                (progn (encode-create-shader 1 +pipe-shader-fragment+ "FRAG" token-count nil nil)
                       nil)
              (type-error () t))))
  t)

(defun test-exclusive-mode-unwind ()
  (let ((acquired nil) (released nil) (evaluations 0) (failp nil))
    (flet ((mezzano.gui.compositor:acquire-exclusive-mode (mailbox &key owner)
             (declare (ignore mailbox))
             (when failp (error "Display busy"))
             (setf acquired owner))
           (mezzano.gui.compositor:release-exclusive-mode (&key owner)
             (setf released owner)))
      (catch 'exit
        (mezzano.gui.compositor:with-exclusive-mode (nil :owner (incf evaluations))
          (throw 'exit nil)))
      (assert (= evaluations 1))
      (assert (eql acquired released))
      (setf failp t released nil)
      (handler-case
          (mezzano.gui.compositor:with-exclusive-mode (nil)
            (error "Must not run"))
        (error () nil))
      ;; Failed acquisition must not release the existing owner's display.
      (assert (null released))))
  t)

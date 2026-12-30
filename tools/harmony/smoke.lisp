;;;; Load after installing, with a working sound card and an idle Music player.
(in-package #:mezzano.music)

(defun test-module ()
  ;; Four-channel ProTracker, one event and one 64-byte looped sine wave.
  (let ((data (make-array 2172 :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace data #(0 32 0 50 0 0 0 32) :start1 42)
    (setf (aref data 950) 1)
    (replace data #(77 46 75 46 1 172 16 0) :start1 1080)
    (dotimes (i 64)
      (setf (aref data (+ 2108 i)) (mod (round (* 96 (sin (* pi i 1/32)))) 256)))
    data))

(defun smoke-test ()
  (when *voice* (error "Stop the Music player before running the test."))
  (assert (eq 'audio:drain (harmony:detect-platform-drain)))
  (let ((file (make-pathname :name (symbol-name (gensym "tone")) :type "mod"
                             :defaults #p"LOCAL:>Source>harmony>"))
        (bytes 0)
        (nonzero nil))
    (with-open-file (stream file :direction :output :if-exists :error
                                 :element-type '(unsigned-byte 8))
      (write-sequence (test-module) stream))
    (unwind-protect
         (let* ((*track* nil)
                (voice (play-file file :pcm-hook
                                  (lambda (data start size)
                                    (incf bytes size)
                                    (unless nonzero
                                      (setf nonzero (position-if #'plusp data :start start :end (+ start size))))))))
           (assert (= 338688 (mixed:frame-count voice)))
           (loop repeat 100 until nonzero do (sleep 0.05))
           (assert nonzero)
           (pause)
           (sleep 0.15)
           (let ((position (mixed:frame-position voice)))
             (sleep 0.15)
             (assert (= position (mixed:frame-position voice)))
             (resume)
             (loop repeat 100 until (< position (mixed:frame-position voice)) do (sleep 0.05))
             (assert (< position (mixed:frame-position voice))))
           (format t "~&Harmony test passed. Mixed ~D bytes of stereo PCM.~%" bytes))
      (stop)
      (delete-file file))))

(smoke-test)

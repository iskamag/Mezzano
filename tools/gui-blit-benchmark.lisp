;;;; Warm-cache benchmarks for the x86-64 Mezzano serial REPL.
;;;; Compile and load this file before changing the running GUI, then
;;;;   (defparameter *before* (mezzano.gui.blit-benchmark:run))
;;;; After loading the new code, compare all six full pixel arrays with
;;;;   (mapcar #'equalp *before* (mezzano.gui.blit-benchmark:run))
;;;; Only offscreen surfaces are touched. This excludes display scanout.

(defpackage :mezzano.gui.blit-benchmark
  (:use :cl :mezzano.gui)
  (:local-nicknames (:gui :mezzano.gui)
                    (:comp :mezzano.gui.compositor)
                    (:sup :mezzano.supervisor))
  (:export #:run))

(in-package :mezzano.gui.blit-benchmark)

(defun measure (name count thunk)
  (dotimes (i 3) (funcall thunk))
  (let ((thread (sup:current-thread)) (samples nil) (bytes 0))
    (dotimes (k 5)
      (let ((b (sup:thread-bytes-consed thread))
            (start (mezzano.internals::tsc)))
        (dotimes (i count) (funcall thunk))
        (let ((elapsed (- (mezzano.internals::tsc) start)))
          (setf bytes (max bytes (- (sup:thread-bytes-consed thread) b)))
          (push elapsed samples))))
    (format t "~&~A  ~,3F us/call (median), ~D B/call (max batch average)~%"
            name (/ (* 1.0d6 (third (sort samples #'<))) (* count sup::*cpu-speed*))
            (/ bytes count))))

(defun test-matrix ()
  (make-colour-matrix 0.1 0.3 0.6 0.0
                      0.5 0.5 0.0 0.0
                      0.3 0.2 0.5 0.0
                      0.0 0.0 0.0 1.0))

(defun render-scene ()
  (let* ((d (make-surface 645 360 :initial-colour #xff452314))
         (s (make-surface 237 155))
         (w (make-surface 481 250 :initial-colour #xb4997740))
         (clock (make-surface 120 120))
         (shelf (make-surface 255 69))
         (f (make-instance 'mezzano.gui.widgets:frame :framebuffer w :top 27
                           :title "Mezzano Graphics" :damage-function (lambda (x y w h) (declare (ignore x y w h)))
                           :activep t :close-button-p t))
         (font (mezzano.gui.font:open-font "DejaVuSans-Bold" 9))
         (mezzano.gui.clock::*card-cache* nil)
         (mezzano.gui.clock::*dial-date-cache* nil)
         (comp::*screen-backbuffer* d)
         (comp::*clip-rect-x* 3)
         (comp::*clip-rect-y* 4)
         (comp::*clip-rect-width* 637)
         (comp::*clip-rect-height* 351)
         (comp::*postprocess-matrix* (test-matrix)))
    (dotimes (i (* 237 155))
      (setf (row-major-aref (surface-pixels s) i)
            (logior #xff000000 (ldb (byte 24 0) (* #x871239 i)))))
    (let ((bg (mezzano.gui.desktop::desktop-background-surface
               (make-instance 'mezzano.gui.desktop::desktop :image s) 645 360)))
      (mezzano.gui.clock::draw-clock clock 120 font 42 21 9 29 12 1)
      (mezzano.gui.dock::draw-shelf shelf 255 69)
      (mezzano.gui.widgets:draw-frame f)
      (flet ((paint ()
               (comp::blit-with-clip 645 360 bg 0 0 :set)
               (comp::blit-with-clip 481 250 w -4 42)
               (comp::blit-with-clip 255 69 shelf 7 284)
               (comp::blit-with-clip 120 120 clock 520 227)))
        (measure :composite 150 #'paint)
        (measure :widget 100 (lambda () (mezzano.gui.widgets:draw-frame f)))
        (paint)
        (measure :postprocess 3 (lambda () (comp::postprocess-screen 3 4 313 171)))
        (measure :lerp 10000 (lambda () (colour-lerp #xff245698 #x88225500 0.41)))
        (paint)
        (let ((pre (make-surface 645 360)))
          (bitblt :set 645 360 d 0 0 pre 0 0)
          (comp::postprocess-screen 3 4 637 351)
          (mapcar #'surface-pixels (list bg w clock shelf pre d)))))))

(defun measure-primitives ()
  (let* ((d (make-surface 645 360 :initial-colour #xffabcabc))
         (s (make-surface 645 360))
         (m (make-surface 645 360 :format :a8))
         (font (mezzano.gui.font:open-font "DejaVuSerif-Bold" 14)))
    (dotimes (i (* 645 360))
      (let ((a (logand 255 (* 37 i))))
        (setf (row-major-aref (surface-pixels m) i) a
              (row-major-aref (surface-pixels s) i) (* #x01010001 a))))
    (measure :copy 250 (lambda () (bitblt :set 640 360 s 3 0 d 1 0)))
    (measure :fill 250 (lambda () (bitset :set 640 360 #xffacdcac d 1 0)))
    (measure :solid 100 (lambda () (bitset :blend 640 360 #x80342312 d 1 0)))
    (measure :over 150 (lambda () (bitblt :blend 640 360 s 3 0 d 1 0)))
    (measure :xor 30 (lambda () (bitblt :xor 640 360 s 3 0 d 1 0)))
    (measure :mask 12 (lambda () (bitset :blend 640 360 #xb46c5432 d 1 0 m 3 0)))
    (measure :glyph 10000 (lambda () (bitset :blend 9 14 #xffa06040 d 1 0 m 3 0)))
    (measure :text 500 (lambda () (mezzano.gui.font:draw-string "Mezzano Graphics 0123456789" font d 5 29 #xffe3c991)))
    ;; The older release has only the desktop-local cover implementation.
    (if (fboundp 'gui::vertical-gradient)
        (let ((big (make-surface 968 540)))
          (measure :gradient 400 (lambda () (gui::vertical-gradient 640 120 #xffd68455 #xff555566 d 0 0)))
          (measure :fade 100 (lambda () (gui::crossfade 129 640 360 s 3 0 d 1 0)))
          (measure :cover 20 (lambda () (gui::blit-cover-bilinear s d :opaque t)))
          (measure :wash 20 (lambda () (gui::blit-cover-bilinear s d :alpha 52)))
          (measure :reuse 20 (lambda () (mezzano.gui.scale::scale-surface-into s big))))
        (progn
          (measure :gradient 400
                   (lambda ()
                     (dotimes (row 120)
                       (bitset :set 640 1
                               (mezzano.gui.material:lerp-colour #xffd68455 #xff555566 (/ row 119.0))
                               d 0 row))))
          (measure :cover 4 (lambda () (mezzano.gui.desktop::blit-cover-bilinear s d)))))
    (measure :nearest 4 (lambda () (mezzano.gui.scale:scale-surface s 3/2)))))

(defun run ()
  "Measure the compositor and surface primitives. Return six scene buffers."
  (let ((buffers (render-scene)))
    (measure-primitives)
    buffers))

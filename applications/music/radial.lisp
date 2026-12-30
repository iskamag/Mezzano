;;;; Pure geometry for the hybrid radial song selector.
(defpackage #:mezzano.music.radial
  (:use #:cl)
  (:export #:wrap-delta
           #:normalize-ring
           #:ring-step
           #:ring-visible-p
           #:ring-node-delta
           #:ring-node-position
           #:ring-visible-indices
           #:ring-hit-index
           #:ease-ring))

(in-package #:mezzano.music.radial)

(defparameter *two-pi* (* 2.0d0 pi))
(defparameter *half-pi* (/ pi 2.0d0)
  "Angle of the focused slot: bottom of the ring in screen coordinates.")

(defun wrap-delta (delta count)
  "Shortest signed difference between DELTA and 0 modulo COUNT."
  (if (or (not (plusp count)) (zerop delta))
      0.0d0
      (let* ((d (mod (+ (float delta 0.0d0) (* 0.5d0 count)) count)))
        (- d (* 0.5d0 count)))))

(defun normalize-ring (position count)
  (if (plusp count)
      (mod position count)
      0.0d0))

(defun ring-step (count)
  "Angular spacing between ring slots in radians."
  (if (plusp count)
      (/ *two-pi* (min count 12))
      0.0d0))

(defun ring-visible-p (delta count)
  "True when a node at DELTA belongs in the visible window of the ring."
  (if (<= count 12)
      t
      (< (abs delta) 5.5d0)))

(defun ring-node-delta (item-index ring-position count)
  "Signed index offset of ITEM-INDEX from the animated RING-POSITION."
  (wrap-delta (- item-index ring-position) count))

(defun ring-node-position (cx cy radius focus-angle delta step)
  "Screen position of a node DELTA slots from focus."
  (let ((angle (+ focus-angle (* delta step))))
    (values (+ cx (* radius (cos angle)))
            (+ cy (* radius (sin angle))))))

(defun ring-visible-indices (ring-position count)
  "List of (index . delta) for the nodes currently visible around the ring."
  (when (plusp count)
    (if (<= count 12)
        (loop for index from 0 below count
              for delta = (ring-node-delta index ring-position count)
              collect (cons index delta))
        (let ((base (floor ring-position))
              (result '()))
          (loop for k from -6 to 6
                for index = (mod (+ base k) count)
                for delta = (ring-node-delta index ring-position count)
                do (when (and (ring-visible-p delta count)
                              (not (find index result :key #'car)))
                     (push (cons index delta) result)))
          (nreverse result)))))

(defun ring-hit-index (mx my cx cy radius focus-angle ring-position step count node-radius)
  "Return the index of the ring node under (MX,MY), or NIL.
Returns the index and the node centre distance."
  (when (plusp count)
    (let ((best-index nil)
          (best-distance nil))
      (dolist (entry (ring-visible-indices ring-position count))
        (destructuring-bind (index . delta) entry
          (multiple-value-bind (nx ny)
              (ring-node-position cx cy radius focus-angle delta step)
            (let ((dx (- mx nx))
                  (dy (- my ny))
                  (limit (if (< (abs delta) 0.5d0)
                             (* node-radius 2.2d0)
                             (* node-radius 1.8d0))))
              (when (<= (+ (* dx dx) (* dy dy)) (* limit limit))
                (let ((distance (+ (* dx dx) (* dy dy))))
                  (when (or (null best-distance) (< distance best-distance))
                    (setf best-index index
                          best-distance distance))))))))
      (values best-index best-distance))))

(defun ease-ring (position target count alpha)
  "Ease the animated ring POSITION toward TARGET, taking the short way around."
  (if (not (plusp count))
      0.0d0
      (let ((delta (wrap-delta (- target position) count)))
        (normalize-ring (+ position (* delta alpha)) count))))

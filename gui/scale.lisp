;;;; Logical-to-physical pixel scaling for the GUI.

(in-package :mezzano.gui.scale)

(defvar *display-scale* 1
  "Logical to physical pixel ratio.
Use a rational such as 3/2 for fractional scaling.")

(defun set-display-scale (scale)
  "Set the logical to physical pixel ratio.
New fonts, windows, and frames use the new scale; existing objects keep
their current metrics until they are recreated or resized."
  (check-type scale real)
  (when (not (plusp scale))
    (error 'type-error :datum scale :expected-type '(real (0))))
  (setf *display-scale* scale)
  scale)

(defun scale-px (value)
  "Convert VALUE from logical pixels to physical pixels."
  (round (* value *display-scale*)))

(defun unscale-px (value)
  "Convert VALUE from physical pixels to logical pixels."
  (if (= *display-scale* 1)
      value
      (/ value *display-scale*)))

(defun %nearest-line (src from dst to width step remainder)
  ;; Carry the remainder so sx is exactly floor(x * sw / width).
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 32) (*)) src dst)
           (type fixnum from to width step remainder))
  (let ((phase 0))
    (declare (type fixnum phase))
    (loop for x fixnum below width do
      (setf (aref dst to) (aref src from))
      (incf to)
      (incf from step)
      (incf phase remainder)
      (when (>= phase width)
        (decf phase width)
        (incf from)))))

(defun scale-surface-into (surface dst)
  "Nearest-neighbour scale SURFACE into an existing surface of the same
format. The two surfaces must have independent storage. Return DST."
  (let ((width (mezzano.gui:surface-width surface))
        (height (mezzano.gui:surface-height surface))
        (new-width (mezzano.gui:surface-width dst))
        (new-height (mezzano.gui:surface-height dst))
        (format (mezzano.gui:surface-format surface))
        (src (mezzano.gui:surface-pixels surface))
        (dst-pixels (mezzano.gui:surface-pixels dst)))
    (assert (eq format (mezzano.gui:surface-format dst)))
    (when (or (zerop new-width) (zerop new-height))
      (return-from scale-surface-into dst))
    (assert (and (plusp width) (plusp height)))
    (ecase format
      (:argb32
       (multiple-value-bind (rows cols from from-offset from-stride)
           (mezzano.gui::compute-blit-info-dest height width src 0 0)
         (declare (ignore rows cols))
         (multiple-value-bind (rows cols to to-offset to-stride)
             (mezzano.gui::compute-blit-info-dest new-height new-width dst-pixels 0 0)
           (declare (ignore rows cols))
           (assert (and (mezzano.gui::simple-ub32-vector-p from)
                        (mezzano.gui::simple-ub32-vector-p to)))
           (multiple-value-bind (step remainder) (truncate width new-width)
             (let ((previous -1))
               (dotimes (y new-height)
                 (let ((sy (truncate (* y height) new-height)))
                   (cond
                     #+x86-64
                     ((= previous sy)
                      (mezzano.gui::%bitblt-set-line to to-offset new-width to (- to-offset to-stride)))
                     (t
                      (%nearest-line from (+ from-offset (* sy from-stride))
                                     to to-offset new-width step remainder)))
                   (setf previous sy)
                   (incf to-offset to-stride))))))))
      ((:a8 :a1 :argb64f)
       (dotimes (y new-height)
         (let ((sy (truncate (* y height) new-height)))
           (dotimes (x new-width)
             (let ((sx (truncate (* x width) new-width)))
               (if (eq format :argb64f)
                   (dotimes (c 4)
                     (setf (aref dst-pixels y x c) (aref src sy sx c)))
                   (setf (aref dst-pixels y x) (aref src sy sx))))))))))
  dst)

(defun scale-surface (surface &optional (scale *display-scale*))
  "Return a nearest-neighbor scaled copy of SURFACE at SCALE.
Returns SURFACE unchanged when SCALE is 1."
  (check-type scale real)
  (when (not (plusp scale))
    (error 'type-error :datum scale :expected-type '(real (0))))
  (when (= scale 1)
    (return-from scale-surface surface))
  (let* ((width (mezzano.gui:surface-width surface))
         (height (mezzano.gui:surface-height surface))
         (new-width (max 1 (round (* width scale))))
         (new-height (max 1 (round (* height scale))))
         (format (mezzano.gui:surface-format surface)))
    (scale-surface-into surface (mezzano.gui:make-surface new-width new-height :format format))))

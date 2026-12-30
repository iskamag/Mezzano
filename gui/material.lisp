;;;; Neoclassical-Material design tokens and drawing helpers.
;;;;
;;;; Pure palette, integer colour maths and anti-aliased rounded shape
;;;; primitives shared by window chrome, dock, clock and desktop. These
;;;; helpers only depend on mezzano.gui surfaces/colours and the display
;;;; scale, so they can be exercised with a small SBCL harness.

(defpackage :mezzano.gui.material
  (:use :cl)
  (:local-nicknames (:gui :mezzano.gui)
                    (:scale :mezzano.gui.scale)
                    (:theme :mezzano.gui.theme))
  (:export
   ;; palette
   #:*surface* #:*surface-container-top* #:*surface-container-bottom*
   #:*surface-container-high* #:*on-surface* #:*on-surface-muted*
   #:*primary* #:*primary-top* #:*primary-container* #:*on-primary*
   #:*secondary* #:*secondary-muted* #:*on-secondary*
   #:*error* #:*error-hover* #:*on-error*
   #:*outline* #:*outline-variant*
   #:*inactive-frame* #:*inactive-frame-top*
   #:*frame-title* #:*desktop-text* #:*scrim*
   ;; state layers
   #:state-hover #:state-focus #:state-pressed #:state-dragged
   #:scale-colour #:colour-with-alpha #:mix-colour #:lerp-colour
   #:state-layer
   ;; shapes
   #:rounded-rect-sdf #:fill-rounded-rect #:fill-rounded-rect-outline
   #:stroke-rounded-rect #:fill-circle #:fill-circle-outline
   #:round-surface-corners
   ;; elevation
   #:*elevation-shadow-radius* #:*elevation-shadow-offset*
   #:*elevation-shadow-max-alpha* #:elevation-shadow-rings
   ;; theme installation
   #:install-theme))

(in-package :mezzano.gui.material)

(defun rgb (red green blue &optional (alpha 255) premultiplied)
  (gui:make-colour-from-octets red green blue alpha premultiplied))

;;; Colour roles.

(defparameter *surface* (rgb #x23 #x2A #x32))
(defparameter *surface-container-top* (rgb #x1C #x3B #x2D))
(defparameter *surface-container-bottom* (rgb #x14 #x2C #x22))
(defparameter *surface-container-high* (rgb #x2A #x42 #x37))
(defparameter *on-surface* (rgb #xF2 #xEA #xD8))
(defparameter *on-surface-muted* (rgb #xB9 #xC2 #xBC))
(defparameter *primary* (rgb #x24 #x48 #x3A))
(defparameter *primary-top* (rgb #x3A #x73 #x58))
(defparameter *primary-container* (rgb #x2F #x62 #x48))
(defparameter *on-primary* (rgb #xFB #xF4 #xE2))
(defparameter *secondary* (rgb #xD9 #xB6 #x5C))
(defparameter *secondary-muted* (rgb #x8E #x84 #x59))
(defparameter *on-secondary* (rgb #x1C #x16 #x07))
(defparameter *error* (rgb #xC8 #x32 #x3C))
(defparameter *error-hover* (rgb #xD8 #x42 #x4A))
(defparameter *on-error* (rgb #xFF #xFF #xFF))
(defparameter *outline* (rgb #x0F #x17 #x14))
(defparameter *outline-variant* (rgb #x4A #x61 #x56))
(defparameter *inactive-frame* (rgb #x2E #x31 #x38))
(defparameter *inactive-frame-top* (rgb #x4A #x4E #x56))
(defparameter *frame-title* (rgb #xFB #xF4 #xE2))
(defparameter *desktop-text* (rgb #xFB #xF4 #xE2))
(defparameter *scrim* (rgb #x0B #x14 #x10))

;;; State layer alphas.

(defconstant state-hover 0.08)
(defconstant state-focus 0.12)
(defconstant state-pressed 0.16)
(defconstant state-dragged 0.24)

;;; Colour maths. Colours are premultiplied ARGB octets.

(defun scale-colour (colour factor)
  "Scale every premultiplied channel of COLOUR by FACTOR (0..1)."
  (let ((f (max 0.0 (min 1.0 factor))))
    (logior (ash (round (* (ldb (byte 8 24) colour) f)) 24)
            (ash (round (* (ldb (byte 8 16) colour) f)) 16)
            (ash (round (* (ldb (byte 8 8) colour) f)) 8)
            (round (* (ldb (byte 8 0) colour) f)))))

(defun colour-with-alpha (colour alpha)
  "Return COLOUR scaled by ALPHA (0..1); for opaque colours this is a
premultiplied translucent version."
  (scale-colour colour alpha))

(defun mix-colour (base over)
  "Premultiplied source-over: composited OVER on top of BASE."
  (let* ((oa (ldb (byte 8 24) over))
         (inv (- 255 oa)))
    (flet ((mix (shift)
             (min 255 (+ (ldb (byte 8 shift) over)
                         (round (* (ldb (byte 8 shift) base) inv) 255)))))
      (logior (ash (mix 24) 24)
              (ash (mix 16) 16)
              (ash (mix 8) 8)
              (mix 0)))))

(defun lerp-colour (c1 c2 a)
  "Linearly interpolate premultiplied colours C1 and C2 by A (0..1)."
  (flet ((lerp (shift)
           (round (+ (ldb (byte 8 shift) c1)
                     (* (- (ldb (byte 8 shift) c2) (ldb (byte 8 shift) c1)) a)))))
    (logior (ash (lerp 24) 24)
            (ash (lerp 16) 16)
            (ash (lerp 8) 8)
            (lerp 0))))

(defun state-layer (base alpha)
  "Apply a Material state layer of ON-SURFACE at ALPHA over BASE."
  (mix-colour base (colour-with-alpha *on-surface* alpha)))

;;; Rounded rectangle geometry.

(defun rounded-rect-sdf (px py x y w h radius)
  "Signed distance from point (PX,PY) to a rounded rectangle.
Negative inside, zero on the boundary, positive outside."
  (let* ((cx (+ x (/ w 2.0)))
         (cy (+ y (/ h 2.0)))
         (hx (- (/ w 2.0) radius))
         (hy (- (/ h 2.0) radius))
         (dx (abs (- px cx)))
         (dy (abs (- py cy)))
         (qx (- dx hx))
         (qy (- dy hy))
         (ox (max qx 0.0))
         (oy (max qy 0.0)))
    (+ (sqrt (+ (* ox ox) (* oy oy)))
       (min (max qx qy) 0.0)
       (- radius))))

(defun rounded-row-edges (x w radius row-index height)
  "Return the continuous left/right edges of a rounded rect row."
  (let ((r radius))
    (if (or (zerop r) (and (>= row-index r) (< row-index (- height r))))
        (values (float x 1.0) (float (+ x w) 1.0))
        (let* ((dy (if (< row-index r)
                       (- r (+ row-index 0.5))
                       (- (+ row-index 0.5) (- height r))))
               (chord (if (>= dy r) 0.0 (sqrt (max 0.0 (- (* r r) (* dy dy)))))))
          (values (- (+ x r) chord)
                  (+ (- (+ x w) r) chord))))))

(defun fill-round-row (surface row left right colour mode)
  "Fill one horizontal span with anti-aliased edge pixels."
  (let* ((sw (gui:surface-width surface)))
    (when (and (>= row 0) (< row (gui:surface-height surface)))
      (setf left (max 0.0 left)
            right (min (float sw 1.0) right))
      (when (> right left)
        (let* ((lcol (floor left))
               (rcell (ceiling right))
               (rcol (1- rcell))
               (full-l (if (<= (- left lcol) 0.001) lcol (1+ lcol)))
               (full-r (if (>= (- right rcol) 0.999) rcol (1- rcol))))
          ;; Fully covered middle span.
          (when (<= full-l full-r)
            (gui:bitset mode (- full-r full-l -1) 1 colour surface full-l row))
          ;; Edge coverage.
          (flet ((edge (col cov)
                   (when (and (>= col 0) (< col sw) (> cov 0.001))
                     (if (>= cov 0.999)
                         (gui:bitset mode 1 1 colour surface col row)
                         (gui:bitset :blend 1 1 (scale-colour colour cov) surface col row)))))
            (if (= lcol rcol)
                (when (> full-l full-r)
                  (edge lcol (max 0.0 (min 1.0 (- right left)))))
                (progn
                  (when (< lcol full-l)
                    (edge lcol (max 0.0 (min 1.0 (- (+ lcol 1) left)))))
                  (when (> rcol full-r)
                    (edge rcol (max 0.0 (min 1.0 (- right rcol)))))))))))))

(defun fill-rounded-rect (surface x y w h radius colour &key (mode :set))
  "Fill an anti-aliased rounded rectangle on SURFACE."
  (when (and (plusp w) (plusp h))
    (let ((r (max 0 (min radius (floor w 2) (floor h 2)))))
      (dotimes (row h)
        (multiple-value-bind (left right)
            (rounded-row-edges x w r row h)
          (fill-round-row surface (+ y row) left right colour mode))))))

(defun fill-rounded-rect-outline (surface x y w h radius thickness colour &key (mode :blend))
  "Stroke an anti-aliased rounded rectangle; visits full top/bottom corner bands and side edges."
  (let* ((thick (max 1 thickness))
         (band-x (ceiling (+ thick 1)))
         (band-y (ceiling (+ (max radius thick) 1))))
    (dotimes (row h)
      (flet ((test (col)
               (let* ((sd (rounded-rect-sdf (+ x col 0.5) (+ y row 0.5) x y w h radius))
                      (outer (max 0.0 (min 1.0 (+ 0.5 (- sd)))))
                      (inner (max 0.0 (min 1.0 (+ 0.5 sd thick))))
                      (cov (* outer inner)))
                 (when (> cov 0.001)
                   (if (>= cov 0.999)
                       (gui:bitset mode 1 1 colour surface (+ x col) (+ y row))
                       (gui:bitset :blend 1 1 (scale-colour colour cov)
                                   surface (+ x col) (+ y row)))))))
        (cond ((or (< row band-y) (>= row (- h band-y)))
               (dotimes (col w) (test col)))
              (t
               (let ((side (min (floor w 2) band-x)))
                 (dotimes (col side) (test col))
                 (dotimes (col side) (test (- w 1 col))))))))))

(defun stroke-rounded-rect (surface x y w h radius thickness colour)
  "Alias for FILL-ROUNDED-RECT-OUTLINE with blend mode."
  (fill-rounded-rect-outline surface x y w h radius thickness colour :mode :blend))

(defun fill-circle (surface cx cy radius colour &key (mode :blend))
  "Fill an anti-aliased circle centred at CX,CY (pixel coordinates)."
  (let* ((x0 (floor (- cx radius 1)))
         (x1 (ceiling (+ cx radius 1)))
         (y0 (floor (- cy radius 1)))
         (y1 (ceiling (+ cy radius 1))))
    (do ((row y0 (1+ row)))
        ((>= row y1))
      (do ((col x0 (1+ col)))
          ((>= col x1))
        (let* ((dx (- (+ col 0.5) cx))
               (dy (- (+ row 0.5) cy))
               (dist (sqrt (+ (* dx dx) (* dy dy))))
               (cov (max 0.0 (min 1.0 (- (+ radius 0.5) dist)))))
          (when (> cov 0.001)
            (if (>= cov 0.999)
                (gui:bitset mode 1 1 colour surface col row)
                (gui:bitset :blend 1 1 (scale-colour colour cov) surface col row))))))))

(defun fill-circle-outline (surface cx cy radius thickness colour &key (mode :blend))
  "Stroke an anti-aliased circle of outer RADIUS and THICKNESS."
  (let* ((x0 (floor (- cx radius 1)))
         (x1 (ceiling (+ cx radius 1)))
         (y0 (floor (- cy radius 1)))
         (y1 (ceiling (+ cy radius 1)))
         (inner-radius (- radius thickness)))
    (do ((row y0 (1+ row)))
        ((>= row y1))
      (do ((col x0 (1+ col)))
          ((>= col x1))
        (let* ((dx (- (+ col 0.5) cx))
               (dy (- (+ row 0.5) cy))
               (dist (sqrt (+ (* dx dx) (* dy dy))))
               (outer (max 0.0 (min 1.0 (- (+ radius 0.5) dist))))
               (inner (max 0.0 (min 1.0 (+ 0.5 (- dist inner-radius)))))
               (cov (* outer inner)))
          (when (> cov 0.001)
            (if (>= cov 0.999)
                (gui:bitset mode 1 1 colour surface col row)
                (gui:bitset :blend 1 1 (scale-colour colour cov) surface col row))))))))

(defun round-surface-corners (surface radius &key (bottom-radius radius))
  "Multiply the alpha/rgb of the corner pixels of SURFACE so its corners
become transparent, anti-aliased quarter circles of RADIUS (top) and
BOTTOM-RADIUS (bottom) pixels."
  (let* ((w (gui:surface-width surface))
         (h (gui:surface-height surface))
         (rt (max 0 (min radius (floor w 2) (floor h 2))))
         (rb (max 0 (min bottom-radius (floor w 2) (floor h 2)))))
    (flet ((shade (px py cov)
             (let ((p (gui:surface-pixel surface px py)))
               (setf (gui:surface-pixel surface px py)
                     (scale-colour p cov)))))
      (when (plusp rt)
        (dotimes (row rt)
          (dotimes (col rt)
            (let* ((dx (- rt (+ col 0.5)))
                   (dy (- rt (+ row 0.5)))
                   (dist (sqrt (+ (* dx dx) (* dy dy))))
                   (cov (max 0.0 (min 1.0 (- (+ rt 0.5) dist)))))
              (unless (>= cov 0.999)
                (shade col row cov)
                (shade (- w 1 col) row cov))))))
      (when (plusp rb)
        (dotimes (row rb)
          (dotimes (col rb)
            (let* ((dx (- rb (+ col 0.5)))
                   (dy (- rb (+ row 0.5)))
                   (dist (sqrt (+ (* dx dx) (* dy dy))))
                   (cov (max 0.0 (min 1.0 (- (+ rb 0.5) dist)))))
              (unless (>= cov 0.999)
                (shade col (- h 1 row) cov)
                (shade (- w 1 col) (- h 1 row) cov)))))))))

;;; Elevation shadows.

(defparameter *elevation-shadow-radius* 10
  "Logical shadow halo radius for normal windows.")
(defparameter *elevation-shadow-offset* 2
  "Logical downward offset of the window shadow.")
(defparameter *elevation-shadow-max-alpha* 0.42)

(defvar *shadow-ring-cache* (make-hash-table :test 'equal))
(defvar *shadow-ring-fast-radius* nil)
(defvar *shadow-ring-fast-alpha* nil)
(defvar *shadow-ring-fast-vec* nil)

(defun elevation-shadow-rings (radius &optional (max-alpha *elevation-shadow-max-alpha*))
  "Return a vector of RADIUS premultiplied black colours, nearest ring first.
Ring i (1..RADIUS) is the halo strip i pixels outside the window edge."
  (when (and *shadow-ring-fast-vec*
             (eql radius *shadow-ring-fast-radius*)
             (eql max-alpha *shadow-ring-fast-alpha*))
    (return-from elevation-shadow-rings *shadow-ring-fast-vec*))
  (let* ((key (list radius (round (* max-alpha 1000))))
         (vec (or (gethash key *shadow-ring-cache*)
                  (setf (gethash key *shadow-ring-cache*)
                        (let ((rings (make-array radius)))
                          (dotimes (i radius)
                            (let* ((dist (1+ i))
                                   (falloff (/ (- radius dist) (float (1+ radius)))))
                              (setf (aref rings i)
                                    (rgb 0 0 0 (round (* 255 max-alpha falloff falloff))))))
                          rings)))))
    (setf *shadow-ring-fast-radius* radius
          *shadow-ring-fast-alpha* max-alpha
          *shadow-ring-fast-vec* vec)
    vec))

;;; Theme installation.

(defun install-theme ()
  "Apply the neoclassical palette to the public theme specials."
  (setf theme:*foreground* *on-surface*
        theme:*background* *surface*
        theme:*active-frame* *primary*
        theme:*active-frame-top* *primary-top*
        theme:*inactive-frame* *inactive-frame*
        theme:*inactive-frame-top* *inactive-frame-top*
        theme:*frame-title* *frame-title*
        theme:*desktop-text* *desktop-text*
        theme:*memory-monitor-graph-background* *surface*)
  (values))

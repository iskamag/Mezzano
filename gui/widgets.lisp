;;;; Generic GUI widgets

(defpackage :mezzano.gui.widgets
  (:use :cl :mezzano.gui.font)
  (:local-nicknames (:theme :mezzano.gui.theme)
                    (:mat :mezzano.gui.material))
  (:import-from :mezzano.gui.compositor
                #:width #:height
                #:mouse-x-position #:mouse-y-position
                #:mouse-button-state #:mouse-button-change)
  (:export #:default-damage-function
           #:default-cursor-function
           #:frame
           #:frame-title
           #:close-button-p
           #:close-button-hover
           #:minimize-button-p
           #:minimize-button-hover
           #:activep
           #:frame-mouse-event
           #:close-button-clicked
           #:minimize-button-clicked
           #:draw-frame
           #:frame-size
           #:resize-frame
           #:text-widget
           #:resize-widget
           #:reset
           #:cursor-visible
           #:in-frame-header-p
           #:in-frame-border-p
           #:set-cursor-function

           #:widget-mouse-event
           #:redraw-widget
           #:button-box-button
           #:vertical-button-box
           #:compute-button-box-geometry
           #:buttons))

(in-package :mezzano.gui.widgets)

(defgeneric draw-frame (frame))
(defgeneric resize-frame (frame new-framebuffer))
(defgeneric frame-size (frame))
(defgeneric frame-mouse-event (frame mouse-event))
(defgeneric reset (object))

(defun default-damage-function (window)
  (lambda (&rest args)
    (apply #'mezzano.gui.compositor:damage-window window args)))

(defun default-cursor-function (window)
  (lambda (cursor)
    (mezzano.gui.compositor:set-window-data window :cursor cursor)))

(define-condition close-button-clicked () ())
(define-condition minimize-button-clicked () ())

(defclass frame ()
  ((%framebuffer :initarg :framebuffer :initform NIL :reader framebuffer)
   (%damage-function :initarg :damage-function :reader damage-function)
   (%set-cursor-function :initarg :set-cursor-function :reader set-cursor-function)
   (%title :initarg :title :reader frame-title)
   (%title-font :initform nil :accessor title-font)
   (%title-width           :accessor title-width)
   (%title-origin          :accessor title-origin)
   (%title-vert            :accessor title-vert)
   (%close-button-p :initarg :close-button-p :initform nil :accessor close-button-p)
   (%close-button-hover :initarg :close-button-hover :initform nil :accessor close-button-hover)
   (%minimize-button-p :initarg :minimize-button-p :initform :auto :accessor minimize-button-p)
   (%minimize-button-hover :initarg :minimize-button-hover :initform nil :accessor minimize-button-hover)
   (%close-vert            :initform 0 :accessor close-vert)
   (%activep :initarg :activep :initform nil :accessor activep)
   (%resizablep :initarg :resizablep :initform nil :accessor resizablep)
   (%left   :initarg :left   :initform  (mezzano.gui.scale:scale-px 3) :accessor left-border)
   (%right  :initarg :right  :initform  (mezzano.gui.scale:scale-px 3) :accessor right-border)
   (%top    :initarg :top    :initform (mezzano.gui.scale:scale-px 19) :accessor top-border)
   (%bottom :initarg :bottom :initform  (mezzano.gui.scale:scale-px 3) :accessor bottom-border)
   (%draw-corners-p                       :initform t :accessor draw-corners-p)
   (%draw-close-button-p                  :initform nil :accessor draw-close-button-p)
   (%draw-minimize-button-p               :initform nil :accessor draw-minimize-button-p)
   (%draw-title-p                         :initform nil :accessor draw-title-p)
   (%last-cursor                          :initform nil :accessor last-cursor))
  (:default-initargs
    :title ""
    :close-button-p nil
    :close-button-hover nil
    :minimize-button-p :auto
    :minimize-button-hover nil
    :activep nil
    :resizablep nil))

(defgeneric (setf frame-title) (value frame))

(defmethod (setf frame-title) (value (frame frame))
  (setf (slot-value frame '%title) value)
  (set-frame-draw-enables frame)
  value)

(defun frame-title-font ()
  (open-font "DejaVuSerif-Bold" *default-font-size*))

(defparameter *close-button-size* 14)
(defparameter *close-button-x* 5)
(defparameter *titlebar-button-gap* 5)
(defparameter *frame-corner-radius* 6)

(defvar *close-button-cache* (make-hash-table :test 'equal))
(defvar *minimize-button-cache* (make-hash-table :test 'equal))

(defun clamp01 (value)
  (max 0.0 (min 1.0 value)))

(defun make-close-button-surface (size activep hoverp)
  "Render an anti-aliased Material circular close button of physical SIZE."
  (let* ((surface (mezzano.gui:make-surface size size))
         (radius (* 0.5 (- size 1)))
         (cx (* 0.5 size))
         (cy (* 0.5 size))
         (face (cond (hoverp mat:*error-hover*)
                     (activep mat:*error*)
                     (t (mat:lerp-colour mat:*error* mat:*inactive-frame* 0.35))))
         (fr (ldb (byte 8 16) face))
         (fg (ldb (byte 8 8) face))
         (fb (ldb (byte 8 0) face))
         (cream mat:*frame-title*)
         (cr (ldb (byte 8 16) cream))
         (cg (ldb (byte 8 8) cream))
         (cb (ldb (byte 8 0) cream))
         (arm (+ radius 0.5))
         (arm-len (* size 0.23))
         (arm-half (* size 0.075)))
    (declare (ignore arm))
    (dotimes (y size)
      (dotimes (x size)
        (let* ((px (+ x 0.5))
               (py (+ y 0.5))
               (dx (- px cx))
               (dy (- py cy))
               (dist (sqrt (+ (* dx dx) (* dy dy))))
               (circ (clamp01 (- (+ radius 0.5) dist)))
               (u (/ (+ dx dy) (sqrt 2.0)))
               (v (/ (- dx dy) (sqrt 2.0)))
               (c1 (* (clamp01 (+ arm-half 0.5 (- (abs u)))) 0.35
                      (clamp01 (+ arm-len 0.5 (- (abs v))))))
               (c2 (* (clamp01 (+ arm-half 0.5 (- (abs v)))) 0.35
                      (clamp01 (+ arm-len 0.5 (- (abs u))))))
               (cross (clamp01 (/ (max c1 c2) 0.35)))
               (ring (if hoverp
                         (* (clamp01 (- 0.9 (* 2.0 (abs (- dist (- radius 1.0))))))
                            circ)
                         0.0))
               (r0 (+ (* fr (- 1 cross)) (* 255 cross)))
               (g0 (+ (* fg (- 1 cross)) (* 255 cross)))
               (b0 (+ (* fb (- 1 cross)) (* 255 cross)))
               (r1 (+ (* r0 (- 1 ring)) (* cr ring)))
               (g1 (+ (* g0 (- 1 ring)) (* cg ring)))
               (b1 (+ (* b0 (- 1 ring)) (* cb ring))))
          (setf (mezzano.gui:surface-pixel surface x y)
                (logior (ash (round (* 255 circ)) 24)
                        (ash (round (* r1 circ)) 16)
                        (ash (round (* g1 circ)) 8)
                        (round (* b1 circ)))))))
    surface))

(defun close-button-pixel-size ()
  (max 8 (mezzano.gui.scale:scale-px *close-button-size*)))

(defun button-cache-key (size activep hoverp)
  ;; Both states are booleans. Keep cache hits allocation-free.
  (logior (ash size 2) (if activep 2 0) (if hoverp 1 0)))

(defun close-button-surface (activep hoverp)
  (let* ((size (close-button-pixel-size))
         (key (button-cache-key size activep hoverp)))
    (or (gethash key *close-button-cache*)
        (setf (gethash key *close-button-cache*)
              (make-close-button-surface size activep hoverp)))))

(defun close-button-position (frame)
  (let ((size (close-button-pixel-size)))
    (values (- (mezzano.gui:surface-width (framebuffer frame))
               size
               (mezzano.gui.scale:scale-px *close-button-x*))
            (close-vert frame))))

(defun make-minimize-button-surface (size activep hoverp)
  "Render an anti-aliased Material circular minimize button of physical SIZE."
  (let* ((surface (mezzano.gui:make-surface size size))
         (radius (* 0.5 (- size 1)))
         (cx (* 0.5 size))
         (cy (* 0.5 size))
         (face (cond (hoverp (mat:lerp-colour mat:*secondary* #xFFFFFFFF 0.25))
                     (activep mat:*secondary*)
                     (t (mat:lerp-colour mat:*secondary* mat:*inactive-frame* 0.5))))
         (fr (ldb (byte 8 16) face))
         (fg (ldb (byte 8 8) face))
         (fb (ldb (byte 8 0) face))
         (cream mat:*frame-title*)
         (cr (ldb (byte 8 16) cream))
         (cg (ldb (byte 8 8) cream))
         (cb (ldb (byte 8 0) cream))
         (ink (if activep #x1B1408 #x2A2318))
         (ir (ldb (byte 8 16) ink))
         (ig (ldb (byte 8 8) ink))
         (ib (ldb (byte 8 0) ink))
         (bar-len (* size 0.24))
         (bar-half (* size 0.08)))
    (dotimes (y size)
      (dotimes (x size)
        (let* ((px (+ x 0.5))
               (py (+ y 0.5))
               (dx (- px cx))
               (dy (- py cy))
               (dist (sqrt (+ (* dx dx) (* dy dy))))
               (circ (clamp01 (- (+ radius 0.5) dist)))
               (bar (* (clamp01 (+ bar-half 0.5 (- (abs dy))))
                       (clamp01 (+ bar-len 0.5 (- (abs dx))))))
               (ring (if hoverp
                         (* (clamp01 (- 0.9 (* 2.0 (abs (- dist (- radius 1.0))))))
                            circ)
                         0.0))
               (r0 (+ (* fr (- 1 bar)) (* ir bar)))
               (g0 (+ (* fg (- 1 bar)) (* ig bar)))
               (b0 (+ (* fb (- 1 bar)) (* ib bar)))
               (r1 (+ (* r0 (- 1 ring)) (* cr ring)))
               (g1 (+ (* g0 (- 1 ring)) (* cg ring)))
               (b1 (+ (* b0 (- 1 ring)) (* cb ring))))
          (setf (mezzano.gui:surface-pixel surface x y)
                (logior (ash (round (* 255 circ)) 24)
                        (ash (round (* r1 circ)) 16)
                        (ash (round (* g1 circ)) 8)
                        (round (* b1 circ)))))))
    surface))

(defun minimize-button-surface (activep hoverp)
  (let* ((size (close-button-pixel-size))
         (key (button-cache-key size activep hoverp)))
    (or (gethash key *minimize-button-cache*)
        (setf (gethash key *minimize-button-cache*)
              (make-minimize-button-surface size activep hoverp)))))

(defun minimize-button-position (frame)
  (let ((size (close-button-pixel-size))
        (gap (mezzano.gui.scale:scale-px *titlebar-button-gap*)))
    (values (- (mezzano.gui:surface-width (framebuffer frame))
               (* 2 size)
               gap
               (mezzano.gui.scale:scale-px *close-button-x*))
            (close-vert frame))))

(defun frame-wants-minimize-button-p (frame)
  (let ((setting (minimize-button-p frame)))
    (if (eql setting :auto)
        (not (null (close-button-p frame)))
        (not (null setting)))))

(defun set-frame-draw-enables (frame)
  (let* ((top-border (top-border frame))
         (win-width (mezzano.gui:surface-width (framebuffer frame)))
         (title (frame-title frame))
         (font (and title (frame-title-font)))
         (button-size (close-button-pixel-size))
         (button-gap (mezzano.gui.scale:scale-px *titlebar-button-gap*)))
    (setf (draw-corners-p frame) t
          (draw-close-button-p frame)
          (and (close-button-p frame)
               (>= top-border (+ button-size (mezzano.gui.scale:scale-px 4)))
               (>= win-width (+ button-size
                                (mezzano.gui.scale:scale-px (* 2 *close-button-x*)))))
          (draw-minimize-button-p frame)
          (and (frame-wants-minimize-button-p frame)
               (>= top-border (+ button-size (mezzano.gui.scale:scale-px 4)))
               (>= win-width (+ (* 2 button-size)
                                button-gap
                                (mezzano.gui.scale:scale-px (* 2 *close-button-x*)))))
          (close-vert frame)
          (truncate (/ (- top-border button-size) 2)))
    ;; Keep the font used to measure the title until the next layout.
    (setf (title-font frame) font
          (draw-title-p frame)
          (and title (>= top-border (+ (mezzano.gui.scale:scale-px 4)
                                       (line-height font)))))
    (when (draw-title-p frame)
      (let ((width 0))
        ;; Compute title width and height
        (dotimes (i (length title))
          (incf width (glyph-advance (character-to-glyph font (char title i)))))
        ;; Clamp it, leaving room for the minimize + close buttons on the right.
        (setf width (mezzano.gui:clamp width 0
                                       (max 0 (- win-width (mezzano.gui.scale:scale-px 68)))))
        ;; Find leftmost position.
        (setf (title-width frame) width
              (title-origin frame) (- (truncate win-width 2) (truncate width 2))
              (title-vert frame) (truncate (/ (- top-border (line-height font)) 2)))))))

(defmethod initialize-instance :after ((frame frame) &key)
  (when (framebuffer frame)
    (set-frame-draw-enables frame)))

(defun fill-rect (framebuffer x y width height colour &optional (mode :set))
  (when (and (plusp width) (plusp height))
    (mezzano.gui:bitset mode width height colour framebuffer x y)))

(defmethod draw-frame ((frame frame))
  (let* ((framebuffer (framebuffer frame))
         (win-width (mezzano.gui:surface-width framebuffer))
         (win-height (mezzano.gui:surface-height framebuffer))
         (left (left-border frame))
         (right (right-border frame))
         (top (top-border frame))
         (bottom (bottom-border frame))
         (activep (activep frame))
         (top-colour (if activep theme:*active-frame-top* theme:*inactive-frame-top*))
         (face (if activep theme:*active-frame* theme:*inactive-frame*))
         (title-colour theme:*frame-title*)
         (trim (if activep mat:*secondary* mat:*outline-variant*))
         (outline mat:*outline*))
    ;; Titlebar vertical gradient.
    (mezzano.gui:vertical-gradient win-width top top-colour face framebuffer 0 0)
    ;; Frame face: sides and bottom.
    (fill-rect framebuffer 0 top left (- win-height top bottom) face)
    (fill-rect framebuffer (- win-width right) top right (- win-height top bottom) face)
    (fill-rect framebuffer 0 (- win-height bottom) win-width bottom face)
    ;; Subtle inner highlight below the top edge.
    (when (and (> win-width 2) (> top 2))
      (fill-rect framebuffer 1 1 (- win-width 2) 1
                 (mat:lerp-colour top-colour mat:*on-primary* 0.20)))
    ;; Brass hairline separating the titlebar from the content area.
    (when (> top 2)
      (fill-rect framebuffer left (- top 1) (- win-width left right) 1 trim))
    ;; Dark outer outline.
    (fill-rect framebuffer 0 0 win-width 1 outline)
    (fill-rect framebuffer 0 (1- win-height) win-width 1 outline)
    (fill-rect framebuffer 0 0 1 win-height outline)
    (fill-rect framebuffer (1- win-width) 0 1 win-height outline)
    ;; Soft inner shadow on the right/bottom frame edges.
    (when (and (> bottom 1) (> (- win-width 2) 0))
      (fill-rect framebuffer 1 (- win-height 2) (- win-width 2) 1
                 (mat:colour-with-alpha outline 0.35) :blend))
    (when (and (> right 1) (> (- win-height top 1) 0))
      (fill-rect framebuffer (- win-width 2) top 1 (- win-height top 1)
                 (mat:colour-with-alpha outline 0.35) :blend))
    ;; Minimize button.
    (when (draw-minimize-button-p frame)
      (multiple-value-bind (bx by) (minimize-button-position frame)
        (let* ((surface (minimize-button-surface activep (minimize-button-hover frame)))
               (sw (mezzano.gui:surface-width surface))
               (sh (mezzano.gui:surface-height surface)))
          (mezzano.gui:bitblt :blend sw sh surface 0 0 framebuffer bx by))))
    ;; Close button.
    (when (draw-close-button-p frame)
      (multiple-value-bind (bx by) (close-button-position frame)
        (let* ((surface (close-button-surface activep (close-button-hover frame)))
               (sw (mezzano.gui:surface-width surface))
               (sh (mezzano.gui:surface-height surface)))
          (mezzano.gui:bitblt :blend sw sh surface 0 0 framebuffer bx by))))
    ;; Title: serif bold, centered, with a subtle dark drop shadow.
    (when (draw-title-p frame)
      (let ((title (frame-title frame))
            (origin (title-origin frame))
            (width (title-width frame))
            (vert (title-vert frame))
            (font (or (title-font frame) (frame-title-font)))
            (shadow (mat:colour-with-alpha outline 0.55))
            (pen 0))
        (dotimes (i (length title))
          (let* ((glyph (character-to-glyph font (char title i)))
                 (mask (glyph-mask glyph)))
            (when (> pen width)
              (return))
            (let ((glyph-x (+ origin pen (glyph-xoff glyph)))
                  (glyph-y (- (+ vert (ascender font)) (glyph-yoff glyph))))
              (mezzano.gui:bitset :blend
                                  (mezzano.gui:surface-width mask) (mezzano.gui:surface-height mask)
                                  shadow
                                  framebuffer
                                  glyph-x (1+ glyph-y)
                                  mask 0 0)
              (mezzano.gui:bitset :blend
                                  (mezzano.gui:surface-width mask) (mezzano.gui:surface-height mask)
                                  title-colour
                                  framebuffer
                                  glyph-x glyph-y
                                  mask 0 0))
            (incf pen (glyph-advance glyph))))))
    ;; Round off all four corners without darkening interior content pixels on redraw.
    (let* ((top-r (min (mezzano.gui.scale:scale-px *frame-corner-radius*)
                       (top-border frame)))
           (bot-r (min (mezzano.gui.scale:scale-px *frame-corner-radius*)
                       (left-border frame) (right-border frame) (bottom-border frame))))
      (mat:round-surface-corners framebuffer top-r :bottom-radius bot-r))
    ;; Damage the whole window.
    (funcall (damage-function frame) 0 0 win-width win-height)))

(defmethod resize-frame ((frame frame) new-framebuffer)
  (setf (slot-value frame '%framebuffer) new-framebuffer)
  (set-frame-draw-enables frame)
  (draw-frame frame))

(defmethod frame-size ((frame frame))
  ;; left, right, top, bottom.
  (with-slots (%left %right %top %bottom) frame
    (values %left %right %top %bottom)))

(defun in-frame-close-button (frame x y)
  (when (draw-close-button-p frame)
    (let ((size (close-button-pixel-size)))
      (multiple-value-bind (bx by) (close-button-position frame)
        (let* ((cx (+ bx (* 0.5 size)))
               (cy (+ by (* 0.5 size)))
               (dx (- (+ x 0.5) cx))
               (dy (- (+ y 0.5) cy)))
          (<= (+ (* dx dx) (* dy dy)) (* 0.5 size 0.5 size)))))))

(defun in-frame-minimize-button (frame x y)
  (when (draw-minimize-button-p frame)
    (let ((size (close-button-pixel-size)))
      (multiple-value-bind (bx by) (minimize-button-position frame)
        (let* ((cx (+ bx (* 0.5 size)))
               (cy (+ by (* 0.5 size)))
               (dx (- (+ x 0.5) cx))
               (dy (- (+ y 0.5) cy)))
          (<= (+ (* dx dx) (* dy dy)) (* 0.5 size 0.5 size)))))))

(defun in-frame-header-p (frame x y)
  (declare (ignore x))
  (< y (top-border frame)))

(defparameter *border-thickness* 3)
(defparameter *border-corner-size* 10)

(defun in-frame-border-p (frame x y)
  (let* ((framebuffer (framebuffer frame))
         (win-width (mezzano.gui:surface-width framebuffer))
         (win-height (mezzano.gui:surface-height framebuffer))
         (thickness (mezzano.gui.scale:scale-px *border-thickness*))
         (corner-size (mezzano.gui.scale:scale-px *border-corner-size*)))
    (labels ((near (coord size dist)
               (declare (ignore size))
               (< coord dist))
             (far (coord size dist)
               (>= coord (- size dist)))
             (corner (x y width-fn height-fn)
               (or
                (and (funcall width-fn x win-width thickness)
                     (funcall height-fn y win-height corner-size))
                (and (funcall height-fn y win-height thickness)
                     (funcall width-fn x win-width corner-size)))))
      (cond
        ;; Corners first.
        ((corner x y #'near #'near)
         :top-left)
        ((corner x y #'far #'near)
         :top-right)
        ((corner x y #'far #'far)
         :bottom-right)
        ((corner x y #'near #'far)
         :bottom-left)
        ((near x win-width thickness)
         :left)
        ((far x win-width thickness)
         :right)
        ((near y win-height thickness)
         :top)
        ((far y win-height thickness)
         :bottom)))))

(defun border-to-cursor (border)
  (case border
    (:top-left     :arrow-up-left)
    (:top-right    :arrow-up-right)
    (:bottom-right :arrow-down-right)
    (:bottom-left  :arrow-down-left)
    (:left         :arrow-left)
    (:right        :arrow-right)
    (:top          :arrow-up)
    (:bottom       :arrow-down)
    (t             :default)))

(defun update-frame-cursor (frame cursor)
  (when (and (resizablep frame)
             (not (eql cursor (last-cursor frame))))
    (setf (last-cursor frame) cursor)
    (funcall (set-cursor-function frame) cursor)))

(defmethod frame-mouse-event ((frame frame) event)
  (let* ((mx (mouse-x-position event))
         (my (mouse-y-position event))
         (in-close (in-frame-close-button frame mx my))
         (in-min (and (not in-close) (in-frame-minimize-button frame mx my)))
         (need-redraw nil))
    (cond (in-close
           (update-frame-cursor frame :default)
           (when (minimize-button-hover frame)
             (setf (minimize-button-hover frame) nil
                   need-redraw t))
           (when (not (close-button-hover frame))
             (setf (close-button-hover frame) t
                   need-redraw t))
           (when need-redraw
             (draw-frame frame))
           ;; Check for close button click.
           (when (and (logbitp 0 (mouse-button-change event))
                      ;; Mouse1 up
                      (not (logbitp 0 (mouse-button-state event))))
             (signal 'close-button-clicked)))
          (in-min
           (update-frame-cursor frame :default)
           (when (close-button-hover frame)
             (setf (close-button-hover frame) nil
                   need-redraw t))
           (when (not (minimize-button-hover frame))
             (setf (minimize-button-hover frame) t
                   need-redraw t))
           (when need-redraw
             (draw-frame frame))
           ;; Check for minimize button click.
           (when (and (logbitp 0 (mouse-button-change event))
                      ;; Mouse1 up
                      (not (logbitp 0 (mouse-button-state event))))
             (setf (minimize-button-hover frame) nil)
             (draw-frame frame)
             (signal 'minimize-button-clicked)
             (let ((win (mezzano.gui.compositor:window event)))
               (when win
                 (mezzano.gui.compositor:minimize-window win)))))
          (t
           (when (or (close-button-hover frame) (minimize-button-hover frame))
             (setf (close-button-hover frame) nil
                   (minimize-button-hover frame) nil)
             (draw-frame frame))
           ;; Check for drag start.
           (let ((border (in-frame-border-p frame mx my))
                 (win (mezzano.gui.compositor:window event)))
             (update-frame-cursor frame
                                  (if border
                                      (border-to-cursor border)
                                      :default))
             (cond ((not win))
                   ((not (and (logbitp 0 (mouse-button-change event))
                              ;; Mouse1 down
                              (logbitp 0 (mouse-button-state event)))))
                   ((and (resizablep frame)
                         border)
                    (mezzano.gui.compositor:begin-window-drag
                     win
                     :mode border))
                   ((in-frame-header-p frame mx my)
                    (mezzano.gui.compositor:begin-window-drag
                     win
                     :mode :move))))))))

(defclass widget ()
  ((%framebuffer :initarg :framebuffer :reader framebuffer)
   (%x-position :initarg :x-position :reader x-position)
   (%y-position :initarg :y-position :reader y-position)
   (%width :initarg :width :reader width)
   (%height :initarg :height :reader height)
   (%damage-fn :initarg :damage-function :reader damage-function)))

(defgeneric resize-widget (widget framebuffer x-position y-position width height))

(defmethod resize-widget ((widget widget) framebuffer x-position y-position width height)
  (setf (slot-value widget '%framebuffer) framebuffer
        (slot-value widget '%x-position) x-position
        (slot-value widget '%y-position) y-position
        (slot-value widget '%width) width
        (slot-value widget '%height) height))

(defclass text-widget (widget mezzano.gray:fundamental-character-output-stream)
  ((%x :accessor cursor-x)
   (%y :accessor cursor-y)
   (%column :accessor cursor-column)
   (%line :accessor cursor-line)
   (%background-colour :initarg :background-colour :reader background-colour)
   (%foreground-colour :initarg :foreground-colour :reader foreground-colour)
   (%font :initarg :font :reader font)
   (%cursor-visible :initform nil :reader cursor-visible))
  (:default-initargs :foreground-colour theme:*foreground*
                     :background-colour theme:*background*))

(defmethod initialize-instance :after ((widget text-widget) &key)
  (reset widget))

(defgeneric (setf cursor-visible) (value object))

(defmethod (setf cursor-visible) (value (stream text-widget))
  (flet ((doit ()
           (let ((line-height (line-height (font stream)))
                 (x (+ (x-position stream) (cursor-x stream)))
                 (y (+ (y-position stream) (cursor-y stream))))
             (let ((cursor-width (mezzano.gui.scale:scale-px 1)))
               (mezzano.gui:bitset :xor
                                   cursor-width line-height
                                   #x00FFFFFF
                                   (framebuffer stream)
                                   x y)
               (funcall (damage-function stream)
                        x y
                        cursor-width line-height)))))
    (cond ((cursor-visible stream)
           (when (not value)
             ;; Cursor was visible, now invisible.
             (doit)))
          (t (when value
               (doit))))
    (setf (slot-value stream '%cursor-visible) value)))

(defmacro with-cursor-hidden ((stream) &body body)
  (let ((stream-sym (gensym))
        (state (gensym)))
    `(let* ((,stream-sym ,stream)
            (,state (cursor-visible ,stream-sym)))
       (unwind-protect
            (progn
              (when ,state
                (setf (cursor-visible ,stream-sym) nil))
              ,@body)
         (when ,state
           (setf (cursor-visible ,stream-sym) t))))))

(defmethod mezzano.gray:stream-terpri ((stream text-widget))
  (with-cursor-hidden (stream)
    (let* ((x (cursor-x stream))
           (y (cursor-y stream))
           (fb (framebuffer stream))
           (win-width (width stream))
           (win-height (height stream))
           (line-height (line-height (font stream)))
           (left (x-position stream))
           (top (y-position stream)))
      ;; Clear to the end of the current line.
      (mezzano.gui:bitset :set
                          (- win-width x) line-height
                          (background-colour stream)
                          fb (+ left x) (+ top y))
      (funcall (damage-function stream) (+ left x) (+ top y) (- win-width x) line-height)
      ;; Advance to the next line.
      (setf (cursor-x stream) 0
            (cursor-column stream) 0)
      (cond ((> (+ y (* line-height 2)) win-height)
             ;; Off the end of the screen. Scroll!
             (incf (cursor-line stream) line-height)
             (mezzano.gui:bitblt :set
                                 win-width (- win-height line-height)
                                 fb left (+ top line-height)
                                 fb left top)
             ;; Clear line.
             (mezzano.gui:bitset :set
                                 win-width line-height
                                 (background-colour stream)
                                 fb left (+ top y))
             ;; Damage the whole area.
             (funcall (damage-function stream) left top win-width win-height))
            (t (incf y line-height)
               (setf (cursor-y stream) y)
               ;; Clear line.
               (mezzano.gui:bitset :set
                                   win-width line-height
                                   (background-colour stream)
                                   fb left (+ top y))
               (funcall (damage-function stream) left (+ top y) win-width line-height))))))

(defmethod mezzano.gray:stream-write-char ((stream text-widget) character)
  (cond
    ((eql character #\Newline)
     (mezzano.gray:stream-terpri stream))
    (t (with-cursor-hidden (stream)
         (let* ((glyph (character-to-glyph (font stream) character))
                (mask (glyph-mask glyph))
                (advance (glyph-advance glyph))
                (fb (framebuffer stream))
                (win-width (width stream))
                (line-height (line-height (font stream)))
                (left (x-position stream))
                (top (y-position stream)))
           (when (> (+ (cursor-x stream) advance) win-width)
             (mezzano.gray:stream-terpri stream))
           ;; Fetch x/y after terpri.
           (let ((x (cursor-x stream))
                 (y (cursor-y stream)))
             (mezzano.gui:bitset :set
                                 advance line-height
                                 (background-colour stream)
                                 fb (+ left x) (+ top y))
             (mezzano.gui:bitset :blend
                                 (mezzano.gui:surface-width mask) (mezzano.gui:surface-height mask)
                                 (foreground-colour stream)
                                 fb
                                 (+ left x (glyph-xoff glyph))
                                 (+ top (- (+ y (ascender (font stream))) (glyph-yoff glyph)))
                                 mask 0 0)
             (funcall (damage-function stream) (+ left x) (+ top y) advance line-height)
             (incf (cursor-x stream) advance)
             (incf (cursor-column stream))))))))

(defmethod mezzano.gray:stream-start-line-p ((stream text-widget))
  (zerop (cursor-x stream)))

(defmethod mezzano.gray:stream-line-column ((stream text-widget))
  (cursor-column stream))

(defmethod mezzano.internals::stream-cursor-pos ((stream text-widget))
  (values (cursor-x stream)
          (+ (cursor-line stream)
             (cursor-y stream))))

(defmethod mezzano.internals::stream-move-to ((stream text-widget) x y)
  (check-type x integer)
  (check-type y integer)
  (with-cursor-hidden (stream)
    (setf (cursor-x stream) x
          (cursor-y stream) (max (- y (cursor-line stream)) 0))))

(defmethod mezzano.internals::stream-character-width ((stream text-widget) character)
  (glyph-advance (character-to-glyph (font stream) character)))

(defmethod mezzano.internals::stream-compute-motion ((stream text-widget) string &optional (start 0) end initial-x initial-y)
  (unless end (setf end (length string)))
  (unless initial-x (setf initial-x (cursor-x stream)))
  (unless initial-y (setf initial-y (+ (cursor-line stream)
                                       (cursor-y stream))))
  (do* ((win-width (width stream))
        (win-height (height stream))
        (line-height (line-height (font stream)))
        (i start (1+ i)))
       ((>= i end)
        (values initial-x initial-y))
    (let* ((ch (char string i))
           (advance (mezzano.internals::stream-character-width stream ch)))
      (when (or (eql ch #\Newline)
                (> (+ initial-x advance) win-width))
        (setf initial-x 0
              initial-y (if (>= (+ initial-y line-height) win-height)
                            0
                            (+ initial-y line-height))))
      (unless (eql ch #\Newline)
        (incf initial-x advance)))))

(defmethod mezzano.internals::stream-clear-between ((stream text-widget) start-x start-y end-x end-y)
  (with-cursor-hidden (stream)
    (let* ((framebuffer (framebuffer stream))
           (win-width (width stream))
           (colour (background-colour stream))
           (line-height (line-height (font stream)))
           (left (x-position stream))
           (top (y-position stream)))
      (setf start-y (- start-y (cursor-line stream))
            end-y (- end-y (cursor-line stream)))
      (cond ((eql start-y end-y)
             ;; Clearing one line.
             (mezzano.gui:bitset :set
                                 (- end-x start-x) line-height
                                 colour
                                 framebuffer (+ left start-x) (+ top start-y))
             (funcall (damage-function stream) (+ left start-x) (+ top start-y) (- end-x start-x) line-height))
            (t ;; Clearing many lines.
             ;; Clear top line.
             (mezzano.gui:bitset :set
                                 (- win-width start-x) line-height
                                 colour
                                 framebuffer (+ left start-x) (+ top start-y))
             (funcall (damage-function stream) (+ left start-x) (+ top start-y) (- win-width start-x) line-height)
             ;; Clear in-between.
             (when (> (- end-y start-y) line-height)
               (mezzano.gui:bitset :set
                                   win-width (- end-y start-y line-height)
                                   colour
                                   framebuffer left (+ top start-y line-height))
               (funcall (damage-function stream) left (+ top start-y line-height) win-width (- end-y start-y line-height)))
             ;; Clear bottom line.
             (mezzano.gui:bitset :set
                                 end-x line-height
                                 colour
                                 framebuffer left (+ top end-y))
             (funcall (damage-function stream) left (+ top end-y) end-x line-height))))))

(defun align-down (value alignment)
  (- value (rem value alignment)))

(defmethod mezzano.gray:stream-display ((stream text-widget) (object mezzano.gui:surface))
  (with-cursor-hidden (stream)
    (let* ((framebuffer (framebuffer stream))
           (win-width (width stream))
           (win-height (height stream))
           (line-height (line-height (font stream)))
           (left (x-position stream))
           (top (y-position stream)))
      (cond ((> (mezzano.gui:surface-height object) line-height)
             ;; Object exceeds the height of a line, render it on it's own line.
             (let ((n-lines (ceiling (mezzano.gui:surface-height object) line-height)))
               (fresh-line stream)
               ;; Make space.
               (dotimes (i (1- n-lines))
                 (terpri stream))
               ;; Draw.
               (let* ((draw-width (min win-width (mezzano.gui:surface-width object)))
                      (draw-height (min (align-down win-height line-height)
                                        (mezzano.gui:surface-height object)))
                      (ypos (- (+ top (cursor-y stream) line-height) draw-height)))
                 (mezzano.gui:bitblt :blend draw-width draw-height
                                     object
                                     0
                                     (- (mezzano.gui:surface-height object) draw-height)
                                     framebuffer
                                     left
                                     ypos)
                 (funcall (damage-function stream) left ypos draw-width draw-height)
                 (setf (cursor-x stream) draw-width)
                 (terpri stream))))
            (t
             ;; Fits on one line, render it like a character.
             (let ((object-width (min win-width (mezzano.gui:surface-width object)))
                   (object-height (mezzano.gui:surface-height object)))
               (when (> (+ (cursor-x stream) object-width) win-width)
                 (mezzano.gray:stream-terpri stream))
               ;; Fetch x/y after terpri.
               (let ((x (cursor-x stream))
                     (y (cursor-y stream)))
                 (mezzano.gui:bitset :set
                                     object-width line-height
                                     (background-colour stream)
                                     framebuffer (+ left x) (+ top y))
                 (mezzano.gui:bitblt :blend
                                     object-width object-height
                                     object 0 0
                                     framebuffer
                                     (+ left x)
                                     (+ top y (- line-height object-height)))
                 (funcall (damage-function stream) (+ left x) (+ top y) object-width line-height)
                 (incf (cursor-x stream) object-width)
                 (incf (cursor-column stream)))))))))

(defmethod resize-widget :around ((widget text-widget) framebuffer x-position y-position width height)
  ;; Fill the new framebuffer with the background colour.
  ;; The copy from the old framebuffer might not cover the entire new area.
  (mezzano.gui:bitset :set
                      width height
                      (background-colour widget)
                      framebuffer
                      x-position y-position)
  ;; Copy the old framebuffer to the new framebuffer,
  ;; and adjust the cursor position to be within limits.
  (let* ((y (cursor-y widget))
         (line-height (line-height (font widget)))
         (adjusted-y (min y (* (1- (truncate height line-height)) line-height)))
         (y-delta (- y adjusted-y)))
    (setf (cursor-y widget) adjusted-y)
    (incf (cursor-line widget) y-delta)
    (mezzano.gui:bitblt :set
                        (min width (width widget)) (min height (- (height widget) y-delta))
                        (framebuffer widget)
                        (x-position widget) (+ (y-position widget) y-delta)
                        framebuffer
                        x-position y-position))
  (call-next-method)
  (funcall (damage-function widget) (x-position widget) (y-position widget) (width widget) (height widget)))

(defmethod reset ((widget text-widget))
  (setf (cursor-x widget) 0
        (cursor-y widget) 0
        (cursor-column widget) 0
        (cursor-line widget) 0
        (cursor-visible widget) nil)
  (mezzano.gui:bitset :set
                      (width widget) (height widget)
                      (background-colour widget)
                      (framebuffer widget)
                      (x-position widget) (y-position widget))
  (funcall (damage-function widget) (x-position widget) (y-position widget) (width widget) (height widget)))

(defclass button-box-button ()
  ((%text :initarg :text :reader button-text)
   (%on-click :initarg :on-click :reader button-on-click)
   (%activep :initarg :activep :accessor activep))
  (:default-initargs :activep nil))

(defclass vertical-button-box (widget)
  ((%font :initarg :font :reader font)
   (%buttons :initarg :buttons :reader buttons)))

(defun button-box-line-gap ()
  (mezzano.gui.scale:scale-px 1))

(defun button-box-line-stride (font)
  (+ (mezzano.gui.font:line-height font)
     (button-box-line-gap)))

(defun compute-button-box-geometry (button-box &key minimum-width)
  (let* ((font (font button-box))
         (stride (button-box-line-stride font))
         (gap (button-box-line-gap))
         (count (length (buttons button-box))))
    (values (max (mezzano.gui.scale:scale-px (or minimum-width 10))
                 (loop
                    for button in (buttons button-box)
                    maximize (mezzano.gui.font:string-display-width
                              (button-text button)
                              font)))
            (if (zerop count)
                0
                (- (* count stride) gap)))))

(defgeneric redraw-widget (widget))

(defmethod redraw-widget ((widget vertical-button-box))
  (loop
     with width = (width widget)
     with half-width = (truncate width 2)
     with xoff = (x-position widget)
     with yoff = (y-position widget)
     with fb = (framebuffer widget)
     with font = (font widget)
     with line-height = (mezzano.gui.font:line-height font)
     with ascender = (mezzano.gui.font:ascender font)
     with stride = (button-box-line-stride font)
     with gap = (button-box-line-gap)
     for i from 0
     for button in (buttons widget)
     do
       (multiple-value-bind (fg-colour bg-colour)
           (if (activep button)
               (values theme:*background* theme:*foreground*)
               (values theme:*foreground* theme:*background*))
         (when (not (eql i (1- (length (buttons widget)))))
           (mezzano.gui:bitset :set
                               width gap
                               theme:*foreground*
                               fb xoff (+ yoff (* (1+ i) stride) (- gap))))
         (let* ((text (button-text button))
                (text-width (mezzano.gui.font:string-display-width text font)))
           (mezzano.gui:bitset :set
                               width line-height
                               bg-colour
                               fb xoff (+ yoff (* i stride)))
           (mezzano.gui.font:draw-string
            text font
            fb
            (+ xoff half-width (- (truncate text-width 2)))
            (+ yoff (* i stride) ascender)
            fg-colour))))
  (funcall (damage-function widget)
           (x-position widget)
           (y-position widget)
           (width widget)
           (height widget)))

(defmethod resize-widget :around ((widget vertical-button-box) framebuffer x-position y-position width height)
  (call-next-method)
  (redraw-widget widget))

(defgeneric widget-mouse-event (widget mouse-event))

(defmethod widget-mouse-event ((widget vertical-button-box) mouse-event)
  (when (and (not (logbitp 0 (mezzano.gui.compositor:mouse-button-state mouse-event)))
             (logbitp 0 (mezzano.gui.compositor:mouse-button-change mouse-event)))
    (loop
       with mx = (mezzano.gui.compositor:mouse-x-position mouse-event)
       with my = (mezzano.gui.compositor:mouse-y-position mouse-event)
       with xoff = (x-position widget)
       with yoff = (y-position widget)
       with width = (width widget)
       with font = (font widget)
       with line-height = (mezzano.gui.font:line-height font)
       with stride = (button-box-line-stride font)
       with gap = (button-box-line-gap)
       for i from 0
       for button in (buttons widget)
       do
         (when (and (<= xoff mx (+ xoff width -1))
                    (<= (+ yoff (* i stride))
                        my
                        (+ yoff (* i stride) line-height gap -1)))
           (funcall (button-on-click button) button)
           (return t))
       finally
         (return nil))))

;;;; Desktop application.
;;;;
;;;; Displays the GUI background and icons for launching programs.

(in-package :mezzano.gui.desktop)

(defvar *icons* (mezzano.gui.apps:default-icons))

;;; Events for modifying the desktop.

(defclass set-background-colour ()
  ((%colour :initarg :colour :reader colour)))

(defclass set-background-image ()
  ((%image-pathname :initarg :image-pathname :reader image-pathname)))

(defclass set-text-colour ()
  ((%colour :initarg :colour :reader colour)))

;;; Desktop object.

(defclass desktop ()
  ((%fifo :initarg :fifo :reader fifo)
   (%font :initarg :font :accessor font)
   (%window :initarg :window :reader window)
   (%colour :initarg :colour :reader colour)
   (%image :initarg :image :reader image)
   (%image-pathname :initarg :image-pathname :reader image-pathname)
   (%clicked-icon :initarg :clicked-icon :accessor clicked-icon)
   (%hover-icon :initarg :hover-icon :accessor hover-icon)
   (%text-cache :initform (make-hash-table :test 'equal) :reader text-cache)
   (%plate-cache :initform (make-hash-table :test 'equal) :reader plate-cache)
   (%background :initform nil)
   (%background-key :initform nil))
  (:default-initargs :window nil :colour #xFF00FF00 :image nil :image-pathname nil :clicked-icon nil :hover-icon nil))

(defgeneric dispatch-event (desktop event)
  ;; Eat unknown events.
  (:method (w e)))

(defmethod dispatch-event (desktop (event set-background-colour))
  (check-type (colour event) (unsigned-byte 32))
  (setf (slot-value desktop '%colour) (colour event))
  (redraw-desktop-window desktop))

(defmethod dispatch-event (desktop (event set-background-image))
  (cond ((not (image-pathname event))
         (setf (slot-value desktop '%image) nil
               (slot-value desktop '%image-pathname) nil))
        (t (let* ((path (image-pathname event))
                  (image (load-image path)))
             (when image
               (setf (slot-value desktop '%image) image
                     (slot-value desktop '%image-pathname) path)))))
  (redraw-desktop-window desktop))

(defmethod dispatch-event (desktop (event set-text-colour))
  (check-type (colour event) (unsigned-byte 32))
  (setf theme:*desktop-text* (colour event))
  (clrhash (text-cache desktop))
  (redraw-desktop-window desktop))

(defmethod dispatch-event (desktop (event comp:screen-geometry-update))
  (let ((new-framebuffer (mezzano.gui:make-surface (comp:width event) (comp:height event))))
    (comp:resize-window (window desktop) new-framebuffer)))

(defmethod dispatch-event (app (event mezzano.gui.compositor:resize-event))
  (redraw-desktop-window app))

(defmethod dispatch-event (desktop (event comp:work-area-update))
  ;; Desktop icons use a constant dock bottom reserve so strut changes
  ;; never cause icons to jump or reflow.
  (declare (ignore desktop event)))

(defmethod dispatch-event (desktop (event comp:window-close-event))
  (when (eql (comp:window event) (window desktop))
    ;; Either the desktop window or the notification window was closed. Exit.
    (throw 'quit nil)))

(defun rasterize-string (string font colour)
  (let* ((width (font:string-display-width string font))
         (stroke-width (max 1 (mezzano.gui.scale:scale-px 2)))
         (border (ceiling stroke-width))
         (result (gui:make-surface (+ width (* border 2))
                                   (+ (font:line-height font) (* border 2)))))
    (font:draw-stroked-string
     string font result border (+ border (font:ascender font)) colour
     mezzano.gui.material:*outline* stroke-width)
    result))

(defun get-cached-text-surface (desktop text)
  (let ((key (list text theme:*desktop-text* (font desktop)
                   mezzano.gui.scale:*display-scale*)))
    (or (gethash key (text-cache desktop))
        (setf (gethash key (text-cache desktop))
              (rasterize-string text (font desktop) theme:*desktop-text*)))))

(defparameter *icon-vertical-space* 20)
(defparameter *icon-horizontal-offset* 20)
(defparameter *icon-image/text-space* 10)
(defparameter *icon-plate-padding* 4)
(defparameter *icon-plate-radius* 10)
(defparameter *dock-bottom-reserve* 64
  "Constant logical bottom margin reserved for the dock so desktop icons never reflow.")

(defvar *scaled-icon-cache* (make-hash-table :test 'equal))

(defun load-scaled-image (path)
  (let ((scale mezzano.gui.scale:*display-scale*))
    (if (= scale 1)
        (load-image path)
        (let* ((truename (truename path))
               (key (list truename scale)))
          (or (gethash key *scaled-icon-cache*)
              (setf (gethash key *scaled-icon-cache*)
                    (mezzano.gui.scale:scale-surface (load-image truename) scale)))))))

(defun icon-geometry (desktop icon-data)
  (let* ((icon (first icon-data))
         (name (second icon-data))
         (image (load-scaled-image icon))
         (text (get-cached-text-surface desktop name)))
    (values (+ (gui:surface-width image)
               (mezzano.gui.scale:scale-px *icon-image/text-space*)
               (gui:surface-width text))
            (gui:surface-height image))))

(defun icon-layout (desktop)
  "Return the laid-out icon entries as (icon-data icon-pen column width height)."
  (let ((icon-pen 0)
        (column (mezzano.gui.scale:scale-px *icon-horizontal-offset*))
        (widest 0)
        (vertical-space (mezzano.gui.scale:scale-px *icon-vertical-space*))
        (horizontal-offset (mezzano.gui.scale:scale-px *icon-horizontal-offset*))
        (desktop-height (desktop-usable-height desktop))
        (entries '()))
    (dolist (icon-repr *icons* (nreverse entries))
      (cond ((consp icon-repr)
             (incf icon-pen vertical-space)
             (multiple-value-bind (width height)
                 (icon-geometry desktop icon-repr)
               (when (> (+ icon-pen height) desktop-height)
                 (incf column (+ widest horizontal-offset))
                 (setf widest 0)
                 (setf icon-pen vertical-space))
               (push (list icon-repr icon-pen column width height) entries)
               (incf icon-pen height)
               (setf widest (max widest width))))
            ((eql icon-repr :next-column)
             (incf column (+ widest horizontal-offset))
             (setf widest 0)
             (setf icon-pen 0))))))

(defun icon-entry-rect (entry)
  "Return the icon plate rectangle for layout ENTRY."
  (let ((pad (mezzano.gui.scale:scale-px *icon-plate-padding*)))
    (values (- (third entry) pad)
            (- (second entry) pad)
            (+ (fourth entry) (* pad 2))
            (+ (fifth entry) (* pad 2)))))

(defun get-icon-at-point (desktop x y)
  (dolist (entry (icon-layout desktop))
    (multiple-value-bind (ex ey ew eh) (icon-entry-rect entry)
      (when (and (<= ex x (1- (+ ex ew)))
                 (<= ey y (1- (+ ey eh))))
        (return (first entry))))))

(defmethod dispatch-event (desktop (event comp:mouse-event))
  (let* ((x (comp:mouse-x-position event))
         (y (comp:mouse-y-position event))
         (down (logbitp 0 (comp:mouse-button-state event)))
         (change (logbitp 0 (comp:mouse-button-change event))))
    (when (and x y)
      (let* ((hover (get-icon-at-point desktop x y))
             (old-hover (hover-icon desktop))
             (old-clicked (clicked-icon desktop))
             (new-clicked (cond ((and change down) hover)
                                ((and change (not down)) nil)
                                (t old-clicked))))
        (setf (hover-icon desktop) hover
              (clicked-icon desktop) new-clicked)
        (unless (and (eql hover old-hover)
                     (eql new-clicked old-clicked))
          (redraw-icons desktop
                        (remove-duplicates
                         (remove nil (list old-hover hover old-clicked new-clicked))
                         :test #'equal)))
        (when (and change (not down)
                   hover (eql hover old-clicked))
          (let ((icon-to-spawn hover))
            (mezzano.supervisor:make-thread
             (lambda ()
               (mezzano.internals::log-and-ignore-errors
                 (mezzano.gui.apps:spawn-icon icon-to-spawn)))
             :name (format nil "Desktop launch ~A" (second icon-to-spawn)))))))))

(defun desktop-usable-height (desktop)
  "Height available to desktop icons, reserving a stable bottom margin for the dock."
  (let ((window-height (comp:height (window desktop)))
        (reserve (mezzano.gui.scale:scale-px *dock-bottom-reserve*)))
    (max 1 (- window-height reserve))))

(defun desktop-background-surface (desktop width height)
  "Return a cached surface with the desktop colour and wallpaper composited."
  (let ((key (list width height (colour desktop) (image desktop))))
    (unless (equal key (slot-value desktop '%background-key))
      (let ((surface (gui:make-surface width height)))
        (when (and (plusp width) (plusp height))
          (gui:bitset :set width height (colour desktop) surface 0 0)
          (let ((image (image desktop)))
            (when image
              (if (eql (gui:surface-format image) :argb32)
                  (gui:blit-cover-bilinear image surface :opaque t)
                  (let ((image-width (gui:surface-width image))
                        (image-height (gui:surface-height image)))
                    (gui:bitblt :blend
                                image-width image-height
                                image 0 0
                                surface
                                (- (truncate width 2) (truncate image-width 2))
                                (- (truncate height 2) (truncate image-height 2))))))))
        (setf (slot-value desktop '%background) surface
              (slot-value desktop '%background-key) key)))
    (slot-value desktop '%background)))

(defun redraw-desktop-window (desktop)
  (let* ((window (window desktop))
         (desktop-width (comp:width window))
         (desktop-height (comp:height window))
         (framebuffer (comp:window-buffer window))
         (background (desktop-background-surface desktop desktop-width desktop-height)))
    (gui:bitblt :set desktop-width desktop-height background 0 0 framebuffer 0 0)
    (dolist (entry (icon-layout desktop))
      (render-icon desktop framebuffer (second entry) (third entry) (first entry)))
    (comp:damage-window window 0 0 desktop-width desktop-height)))

(defun redraw-icons (desktop icons)
  "Redraw only the given ICONS, restoring their background and damaging just those rects."
  (when icons
    (let ((entries (remove-if-not (lambda (entry)
                                    (member (first entry) icons :test #'equal))
                                  (icon-layout desktop))))
      (redraw-icon-entries desktop entries))))

(defun redraw-icon-entries (desktop entries)
  (let* ((window (window desktop))
         (framebuffer (comp:window-buffer window))
         (fw (gui:surface-width framebuffer))
         (fh (gui:surface-height framebuffer))
         (background (desktop-background-surface desktop fw fh)))
    (dolist (entry entries)
      (multiple-value-bind (x y w h) (icon-entry-rect entry)
        (let* ((x1 (max 0 x))
               (y1 (max 0 y))
               (x2 (min fw (+ x w)))
               (y2 (min fh (+ y h))))
          (when (and (> x2 x1) (> y2 y1))
            (let* ((rw (- x2 x1))
                   (rh (- y2 y1))
                   (scratch (gui:make-surface rw rh)))
              (gui:bitblt :set rw rh background x1 y1 scratch 0 0)
              (render-icon desktop scratch
                           (- (second entry) y1)
                           (- (third entry) x1)
                           (first entry))
              (gui:bitblt :set rw rh scratch 0 0 framebuffer x1 y1)
              (comp:damage-window window x1 y1 rw rh))))))))

(defun icon-plate-surface (desktop state width height)
  "Return a cached rounded Material plate surface for an icon row."
  (let* ((scale mezzano.gui.scale:*display-scale*)
         (pad (mezzano.gui.scale:scale-px *icon-plate-padding*))
         (pw (+ width (* 2 pad)))
         (ph (+ height (* 2 pad)))
         (radius (mezzano.gui.scale:scale-px *icon-plate-radius*))
         (key (list state pw ph scale)))
    (or (gethash key (plate-cache desktop))
        (let* ((surface (gui:make-surface pw ph))
               (rest-colour (mezzano.gui.material:colour-with-alpha
                             mezzano.gui.material:*scrim* 0.56))
               (fill (ecase state
                       (:pressed (mezzano.gui.material:colour-with-alpha
                                  mezzano.gui.material:*primary-container* 0.88))
                       (:hover (mezzano.gui.material:mix-colour
                                rest-colour
                                (mezzano.gui.material:colour-with-alpha
                                 mezzano.gui.material:*on-surface*
                                 mezzano.gui.material:state-hover)))
                       (:rest rest-colour)))
               (outline (ecase state
                          (:pressed mezzano.gui.material:*secondary*)
                          (:hover (mezzano.gui.material:colour-with-alpha
                                   mezzano.gui.material:*secondary* 0.85))
                          (:rest (mezzano.gui.material:colour-with-alpha
                                  mezzano.gui.material:*on-surface* 0.12)))))
          (mezzano.gui.material:fill-rounded-rect surface 0 0 pw ph radius fill :mode :set)
          (when (plusp radius)
            (mezzano.gui.material:fill-rounded-rect-outline
             surface 1 1 (- pw 2) (- ph 2) (max 0 (- radius 1))
             (max 1 (mezzano.gui.scale:scale-px 1)) outline :mode :blend))
          (setf (gethash key (plate-cache desktop)) surface)))))

(defun render-icon (desktop framebuffer icon-pen column-offset icon-data)
  (let* ((font (font desktop))
         (icon (first icon-data))
         (name (second icon-data))
         (image (load-scaled-image icon))
         (text (get-cached-text-surface desktop name))
         (pressedp (equal icon-data (clicked-icon desktop)))
         (hoverp (and (not pressedp) (equal icon-data (hover-icon desktop))))
         (state (cond (pressedp :pressed) (hoverp :hover) (t :rest)))
         (pad (mezzano.gui.scale:scale-px *icon-plate-padding*)))
    (multiple-value-bind (width height)
        (icon-geometry desktop icon-data)
      (let ((plate (icon-plate-surface desktop state width height)))
        (gui:bitblt :blend
                    (gui:surface-width plate) (gui:surface-height plate)
                    plate 0 0
                    framebuffer (- column-offset pad) (- icon-pen pad))))
    (gui:bitblt :blend
                (gui:surface-width image) (gui:surface-height image)
                image 0 0
                framebuffer column-offset icon-pen)
    (gui:bitblt :blend
                (gui:surface-width text) (gui:surface-height text)
                text 0 0
                framebuffer
                (+ column-offset (gui:surface-width image)
                   (mezzano.gui.scale:scale-px *icon-image/text-space*))
                (- (+ icon-pen (truncate (gui:surface-height image) 2) (font:ascender font))
                   (gui:surface-height text)))))

(defun desktop-main (desktop)
  (let* ((font (font:open-font
                font:*default-font*
                (* font:*default-font-size* 2)))
         (fifo (fifo desktop)))
    (setf (font desktop) font)
    ;; And a dummy window before we know the screen geometry.
    (setf (slot-value desktop '%window) (comp:make-window fifo 0 0
                                                          :layer :bottom
                                                          :initial-z-order :below-current
                                                          :kind :desktop))
    (setf (mezzano.gui.compositor:name (slot-value desktop '%window)) desktop)
    ;; Subscribe to screen geometry change notifications.
    (comp:subscribe-notification (window desktop) :screen-geometry)
    (comp:subscribe-notification (window desktop) :work-area)
    (unwind-protect
         (catch 'quit
           (loop
              (mezzano.internals::log-and-ignore-errors
               (dispatch-event desktop (mezzano.supervisor:fifo-pop fifo)))))
      (comp:close-window (window desktop)))))

(defun spawn (&key (colour #xFF011172) image)
  (let* ((fifo (mezzano.supervisor:make-fifo 50))
         (desktop (make-instance 'desktop :fifo fifo)))
    ;; Submit initial property set events.
    (when colour
      (mezzano.supervisor:fifo-push (make-instance 'set-background-colour :colour colour) fifo))
    (when image
      (mezzano.supervisor:fifo-push (make-instance 'set-background-image :image-pathname image) fifo))
    (mezzano.supervisor:make-thread (lambda () (desktop-main desktop))
                                    :name "Desktop"
                                    :initial-bindings `((*terminal-io* ,(make-instance 'mezzano.gui.popup-io-stream:popup-io-stream
                                                                                       :title "Desktop console"))
                                                        (*standard-input* ,(make-synonym-stream '*terminal-io*))
                                                        (*standard-output* ,(make-synonym-stream '*terminal-io*))
                                                        (*error-output* ,(make-synonym-stream '*terminal-io*))
                                                        (*trace-output* ,(make-synonym-stream '*terminal-io*))
                                                        (*debug-io* ,(make-synonym-stream '*terminal-io*))
                                                        (*query-io* ,(make-synonym-stream '*terminal-io*))))
    fifo))

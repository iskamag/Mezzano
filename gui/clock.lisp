;;;; Neoclassical Material analog clock + date desktop widget.
;;;;
;;;; A rounded evergreen card with a cream dial, brass rim and a date line.
;;;; It lives in its own non-focusable window at the bottom-right of the
;;;; screen, independent of the open-window dock.

(defpackage :mezzano.gui.clock
  (:use :cl)
  (:local-nicknames (:gui :mezzano.gui)
                    (:comp :mezzano.gui.compositor)
                    (:mat :mezzano.gui.material)
                    (:font :mezzano.gui.font)
                    (:sup :mezzano.supervisor)
                    (:sync :mezzano.sync))
  (:export #:spawn))

(in-package :mezzano.gui.clock)

(defparameter *size* 120)
(defparameter *margin* 8)
(defparameter *card-radius* 14)

(defparameter *day-names* #("MON" "TUE" "WED" "THU" "FRI" "SAT" "SUN"))
(defparameter *month-names* #("JAN" "FEB" "MAR" "APR" "MAY" "JUN"
                              "JUL" "AUG" "SEP" "OCT" "NOV" "DEC"))

(defun px (value)
  (mezzano.gui.scale:scale-px value))

(defun draw-pixel (fb x y colour)
  (when (and (>= x 0) (>= y 0)
             (< x (gui:surface-width fb))
             (< y (gui:surface-height fb)))
    (gui:bitset :set 1 1 colour fb x y)))

(defun draw-line (fb x0 y0 x1 y1 colour thickness)
  (let* ((dx (- x1 x0))
         (dy (- y1 y0))
         (steps (max 1 (max (abs dx) (abs dy))))
         (thick (max 1 thickness)))
    (dotimes (i (1+ steps))
      (let ((x (round (+ x0 (* dx (/ i steps)))))
            (y (round (+ y0 (* dy (/ i steps))))))
        (if (<= thick 1)
            (draw-pixel fb x y colour)
            (let ((half (truncate thick 2)))
              (dotimes (oy thick)
                (dotimes (ox thick)
                  (draw-pixel fb (+ x ox (- half))
                              (+ y oy (- half))
                              colour)))))))))

(defvar *card-cache* nil)
(defvar *dial-date-cache* nil)

(defun card-surface (size)
  (let* ((scale mezzano.gui.scale:*display-scale*)
         (key (list size scale)))
    (when (and *card-cache* (equal (first *card-cache*) key))
      (return-from card-surface (second *card-cache*)))
    (let* ((surface (gui:make-surface size size))
           (top mat:*primary*)
           (bottom mat:*surface-container-bottom*)
           (radius (min (px *card-radius*) (truncate size 2))))
      ;; Vertical evergreen gradient across the full card.
      (gui:vertical-gradient size size top bottom surface 0 0)
      ;; Subtle top highlight.
      (gui:bitset :set (- size 2) 1
                  (mat:lerp-colour top mat:*on-primary* 0.16)
                  surface 1 1)
      ;; Rounded transparent corners, then a brass rim.
      (mat:round-surface-corners surface radius)
      (when (plusp radius)
        (mat:fill-rounded-rect-outline
         surface 1 1 (- size 2) (- size 2) (max 0 (- radius 1))
         (max 1 (px 1)) (mat:colour-with-alpha mat:*secondary* 0.85)))
      (setf *card-cache* (list key surface))
      surface)))

(defun draw-static-dial (fb size)
  (let* ((s (/ (float size 0.0f0) (float *size* 0.0f0)))
         (cx (* 60.0f0 s))
         (cy (* 50.0f0 s))
         (radius (* 38.0f0 s))
         (dial mat:*on-primary*)
         (ink mat:*primary*)
         (brass mat:*secondary*)
         (pi2 #.(float (* 2.0d0 pi) 0.0f0))
         (pi/2 #.(float (/ pi 2.0d0) 0.0f0)))
    ;; Cream dial with a dark rim and an inner brass ring.
    (mat:fill-circle fb cx cy radius dial :mode :blend)
    (mat:fill-circle-outline fb cx cy radius (max 1.5f0 (* 2.0f0 s)) ink :mode :blend)
    (mat:fill-circle-outline fb cx cy (- radius (* 5.0f0 s)) (max 1.0f0 (* 1.0f0 s)) brass :mode :blend)
    ;; Minute ticks.
    (dotimes (i 60)
      (let* ((angle (- (* (float i 0.0f0) (/ pi2 60.0f0)) pi/2))
             (major (zerop (mod i 5)))
             (r1 (- radius (* 4.0f0 s)))
             (r0 (- radius (* (if major 11.0f0 6.5f0) s))))
        (draw-line fb
                   (round (+ cx (* r0 (cos angle))))
                   (round (+ cy (* r0 (sin angle))))
                   (round (+ cx (* r1 (cos angle))))
                   (round (+ cy (* r1 (sin angle))))
                   ink
                   (if major (max 1 (round (* 2.2f0 s))) 1))))))

(defun dial-date-surface (size date-font day month day-of-week)
  "Return cached static card + dial + 60 ticks + calendar date (rebuilt once per day or theme change)."
  (let ((scale mezzano.gui.scale:*display-scale*)
        (primary mat:*primary*)
        (on-primary mat:*on-primary*)
        (secondary mat:*secondary*))
    (when (and *dial-date-cache*
               (eql (svref *dial-date-cache* 0) size)
               (eql (svref *dial-date-cache* 1) scale)
               (eql (svref *dial-date-cache* 2) day)
               (eql (svref *dial-date-cache* 3) month)
               (eql (svref *dial-date-cache* 4) day-of-week)
               (eql (svref *dial-date-cache* 5) date-font)
               (eql (svref *dial-date-cache* 6) primary)
               (eql (svref *dial-date-cache* 7) on-primary)
               (eql (svref *dial-date-cache* 8) secondary))
      (return-from dial-date-surface (svref *dial-date-cache* 9)))
    (let ((surface (gui:make-surface size size))
          (card (card-surface size)))
      (gui:bitblt :set size size card 0 0 surface 0 0)
      (draw-static-dial surface size)
      (draw-date surface size date-font day month day-of-week)
      (setf *dial-date-cache*
            (vector size scale day month day-of-week date-font
                    primary on-primary secondary surface))
      surface)))

(defun draw-hands (fb size second minute hour)
  (let* ((s (/ (float size 0.0f0) (float *size* 0.0f0)))
         (cx (* 60.0f0 s))
         (cy (* 50.0f0 s))
         (radius (* 38.0f0 s))
         (ink mat:*primary*)
         (brass mat:*secondary*)
         (pi2 #.(float (* 2.0d0 pi) 0.0f0))
         (pi/2 #.(float (/ pi 2.0d0) 0.0f0))
         (hour-angle (- (* (+ (float (mod hour 12) 0.0f0) (/ (float minute 0.0f0) 60.0f0))
                           (/ pi2 12.0f0))
                        pi/2))
         (minute-angle (- (* (+ (float minute 0.0f0) (/ (float second 0.0f0) 60.0f0))
                             (/ pi2 60.0f0))
                          pi/2))
         (second-angle (- (* (float second 0.0f0) (/ pi2 60.0f0)) pi/2)))
    (draw-line fb (round cx) (round cy)
               (round (+ cx (* (* radius 0.50f0) (cos hour-angle))))
               (round (+ cy (* (* radius 0.50f0) (sin hour-angle))))
               ink (max 2 (round (* 3.2f0 s))))
    (draw-line fb (round cx) (round cy)
               (round (+ cx (* (* radius 0.76f0) (cos minute-angle))))
               (round (+ cy (* (* radius 0.76f0) (sin minute-angle))))
               ink (max 1 (round (* 2.0f0 s))))
    (draw-line fb (round cx) (round cy)
               (round (+ cx (* (* radius 0.84f0) (cos second-angle))))
               (round (+ cy (* (* radius 0.84f0) (sin second-angle))))
               mat:*error* (max 1 (round (* 1.1f0 s))))
    (mat:fill-circle fb cx cy (* 2.6f0 s) ink :mode :blend)
    (mat:fill-circle fb cx cy (* 1.2f0 s) brass :mode :blend)))

(defun draw-date (fb size date-font day month day-of-week)
  (let* ((s (/ (float size 0.0f0) (float *size* 0.0f0)))
         (text (format nil "~A ~D ~A"
                       (aref *day-names* day-of-week)
                       day
                       (aref *month-names* (1- month))))
         (width (font:string-display-width text date-font))
         (x (truncate (- size width) 2))
         (y (round (* 105.0f0 s))))
    (font:draw-string text date-font fb x y mat:*on-primary*)))

(defun draw-clock (fb size date-font second minute hour day month day-of-week)
  (let ((base (dial-date-surface size date-font day month day-of-week)))
    (gui:bitblt :set size size base 0 0 fb 0 0)
    (draw-hands fb size second minute hour)))

(defun clock-main (fifo)
  (let* ((size (px *size*))
         (margin (px *margin*))
         (date-font (font:open-font "DejaVuSans-Bold" 9)))
    (comp:with-window (window fifo size size
                              :layer :top
                              :initial-z-order :below-current
                              :kind :clock-widget
                              :name "Clock")
      (comp:subscribe-notification window :screen-geometry)
      (let ((fb (comp:window-buffer window))
            (last-second nil))
        (sup:with-timer (timer :relative 0 :name "Clock")
          (loop
            (loop
              (multiple-value-bind (event validp)
                  (sync:mailbox-receive fifo :wait-p nil)
                (unless validp (return))
                (cond
                  ((typep event 'comp:screen-geometry-update)
                   (comp:move-window window
                                     (max 0 (- (comp:width event) size margin))
                                     (max 0 (- (comp:height event) size margin))))
                  ((or (typep event 'comp:window-close-event)
                       (typep event 'comp:quit-event))
                   (throw 'quit nil)))))
            (multiple-value-bind (second minute hour day month year day-of-week)
                (decode-universal-time (get-universal-time))
              (declare (ignore year))
              (unless (eql second last-second)
                (setf last-second second)
                (draw-clock fb size date-font second minute hour day month day-of-week)
                (comp:damage-window window 0 0 size size)))
            (sup:timer-arm 0.5 timer)
            (sync:wait-for-objects timer fifo)))))))

(defun spawn ()
  (let ((fifo (sup:make-fifo 20)))
    (sup:make-thread
     (lambda () (catch 'quit (clock-main fifo)))
     :name "Clock"
     :initial-bindings
     `((*terminal-io* ,(make-instance 'mezzano.gui.popup-io-stream:popup-io-stream
                                      :title "Clock console"))
       (*standard-input* ,(make-synonym-stream '*terminal-io*))
       (*standard-output* ,(make-synonym-stream '*terminal-io*))
       (*error-output* ,(make-synonym-stream '*terminal-io*))
       (*trace-output* ,(make-synonym-stream '*terminal-io*))
       (*debug-io* ,(make-synonym-stream '*terminal-io*))
       (*query-io* ,(make-synonym-stream '*terminal-io*))))
    fifo))

;;;; Snowfall screensaver
;;;;
;;;; A calm winter night: a static moonlit gradient with drifting snowflakes
;;;; at three depths. Press any key or click to dismiss.

(defpackage :mezzano.gui.snowfall
  (:use :cl)
  (:local-nicknames (:gui :mezzano.gui)
                    (:comp :mezzano.gui.compositor))
  (:export #:spawn))

(in-package :mezzano.gui.snowfall)

(defclass snowfall ()
  ((%window :initarg :window :accessor snowfall-window)
   (%backbuffer :initarg :backbuffer :accessor snowfall-backbuffer)
   (%background :initform nil :accessor snowfall-background)))

(defclass snowflake ()
  ((%x :initarg :x :accessor flake-x)
   (%y :initarg :y :accessor flake-y)
   (%z :initarg :z :accessor flake-z)
   (%phase :initarg :phase :accessor flake-phase)
   (%speed :initarg :speed :accessor flake-speed)))

(defparameter *sky-top* (gui:make-colour-from-octets #x07 #x0C #x1A))
(defparameter *sky-bottom* (gui:make-colour-from-octets #x2A #x46 #x66))
(defparameter *star-colour* (gui:make-colour 0.80 0.86 1.0 0.55))
(defparameter *flake-far* (gui:make-colour 0.85 0.91 1.0 0.40))
(defparameter *flake-mid* (gui:make-colour 0.90 0.95 1.0 0.68))
(defparameter *flake-near* (gui:make-colour 0.96 0.98 1.0 0.92))

(defparameter *flake-count* 140)

(defgeneric dispatch-event (app event)
  (:method (f e)))

(defmethod dispatch-event (app (event comp:window-activation-event))
  (when (not (comp:state event))
    (throw 'quit nil)))

(defmethod dispatch-event (app (event comp:key-event))
  (throw 'quit nil))

(defmethod dispatch-event (app (event comp:mouse-event))
  (throw 'quit nil))

(defmethod dispatch-event (app (event comp:window-close-event))
  (throw 'quit nil))

(defmethod dispatch-event (app (event comp:quit-event))
  (throw 'quit nil))

(defmethod dispatch-event (app (event comp:screen-geometry-update))
  (let ((new-framebuffer (gui:make-surface (comp:width event) (comp:height event)))
        (new-backbuffer (gui:make-surface (comp:width event) (comp:height event))))
    (comp:resize-window (snowfall-window app) new-framebuffer)
    (setf (snowfall-backbuffer app) new-backbuffer
          (snowfall-background app) nil)))

(defun make-flakes (n)
  (let ((flakes (make-array n)))
    (dotimes (i n)
      (setf (aref flakes i)
            (make-instance 'snowflake
                           :x (random 1.0f0)
                           :y (random 1.0f0)
                           :z (+ 0.25f0 (random 0.75f0))
                           :phase (* (random 1.0f0) 2 pi)
                           :speed (+ 0.03f0 (random 0.06f0)))))
    flakes))

(defun make-background-surface (width height)
  (let ((surface (gui:make-surface width height)))
    (dotimes (y height)
      (let ((frac (float (/ y (max 1 (1- height))) 1.0f0)))
        (gui:bitset :set width 1 (gui:colour-lerp *sky-top* *sky-bottom* frac) surface 0 y)))
    ;; A few faint stars in the upper sky.
    (dotimes (i 70)
      (gui:bitset :blend 1 1 *star-colour* surface (random (max 1 width)) (random (max 1 (truncate height 2)))))
    surface))

(defun update-snowfall (flakes dt)
  (loop
     for flake across flakes
     do (incf (flake-y flake) (* (flake-speed flake) (flake-z flake) dt))
        (incf (flake-x flake) (* 0.005 (flake-z flake) dt))
        (when (> (flake-y flake) 1.05f0)
          (setf (flake-y flake) (- (random 0.05f0))
                (flake-x flake) (random 1.0f0)))
        (when (> (flake-x flake) 1.0f0)
          (decf (flake-x flake) 1.0f0))))

(defun render-snowfall (snowfall flakes framebuffer width height time)
  (let ((backbuffer (snowfall-backbuffer snowfall))
        (background (snowfall-background snowfall)))
    (when (or (null background)
              (not (eql (gui:surface-width background) width))
              (not (eql (gui:surface-height background) height)))
      (setf background (make-background-surface width height)
            (snowfall-background snowfall) background))
    (gui:bitblt :set width height background 0 0 backbuffer 0 0)
    (loop
       for flake across flakes
       do (let* ((z (flake-z flake))
                 (sway (* 0.02 z (sin (+ (flake-phase flake) (* time 1.6)))))
                 (x (truncate (* width (mod (+ (flake-x flake) sway) 1.0))))
                 (y (truncate (* height (flake-y flake))))
                 (size (cond ((< z 0.45f0) 1)
                             ((< z 0.75f0) 2)
                             (t 3)))
                 (colour (cond ((< z 0.45f0) *flake-far*)
                               ((< z 0.75f0) *flake-mid*)
                               (t *flake-near*))))
            (gui:bitset :blend size size colour backbuffer
                        (- x (truncate size 2))
                        (- y (truncate size 2)))))
    (gui:bitblt :set width height backbuffer 0 0 framebuffer 0 0)))

(defun snowfall-main ()
  (with-simple-restart (abort "Close Snowfall")
    (catch 'quit
      (let ((fifo (mezzano.supervisor:make-fifo 50))
            (flakes (make-flakes *flake-count*))
            (snowfall (make-instance 'snowfall)))
        (comp:with-window (window fifo 0 0 :initial-z-order :top :layer :top :name snowfall :kind :screensaver)
          (comp:subscribe-notification window :screen-geometry)
          (comp:set-window-data window :cursor :none)
          (setf (snowfall-window snowfall) window
                (snowfall-backbuffer snowfall) (gui:make-surface 0 0))
          (let ((time 0.0d0))
            (loop
               (let ((start-time (get-internal-run-time))
                     (framebuffer (comp:window-buffer window))
                     (width (comp:width window))
                     (height (comp:height window)))
                 ;; The initial 0x0 window has no pixels until the first
                 ;; screen geometry event has been handled.
                 (when (and (plusp width) (plusp height))
                   (render-snowfall snowfall flakes framebuffer width height time)
                   (comp:damage-window window 0 0 width height))
                 (loop
                    (let ((evt (mezzano.supervisor:fifo-pop fifo nil)))
                      (when (not evt) (return))
                      (dispatch-event snowfall evt)))
                 (sleep (/ 1 30))
                 (let ((dt (/ (- (get-internal-run-time) start-time)
                              (float internal-time-units-per-second 0.0d0))))
                   (incf time dt)
                   (update-snowfall flakes dt))))))))))

(defun spawn ()
  (mezzano.supervisor:make-thread (lambda () (snowfall-main))
                                  :name "Snowfall"
                                  :initial-bindings `((*terminal-io* ,(make-instance 'mezzano.gui.popup-io-stream:popup-io-stream
                                                                                     :title "Snowfall console"))
                                                      (*standard-input* ,(make-synonym-stream '*terminal-io*))
                                                      (*standard-output* ,(make-synonym-stream '*terminal-io*))
                                                      (*error-output* ,(make-synonym-stream '*terminal-io*))
                                                      (*trace-output* ,(make-synonym-stream '*terminal-io*))
                                                      (*debug-io* ,(make-synonym-stream '*terminal-io*))
                                                      (*query-io* ,(make-synonym-stream '*terminal-io*)))))

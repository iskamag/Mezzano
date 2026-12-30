;;;; Neko pet: pure classic xneko/oneko animation/behaviour logic and WAV decoding.
;;;;
;;;; Kept free of Mezzano dependencies so it can be exercised directly in SBCL.

(defpackage :mezzano.gui.neko.logic
  (:use :cl)
  (:export #:+sprite-size+
           #:+sheet-columns+
           #:+sheet-rows+
           #:sprite-sheet-cell
           #:direction-for-vector
           #:movement-sprite
           #:parse-wav
           #:wav->stereo-floats
           #:*stop-distance*
           #:*wake-distance*
           #:*hop-interval*
           #:*hop-distance*
           #:*alert-duration*
           #:*game-window-kinds*
           #:neko-model
           #:make-neko-model
           #:update-neko-model
           #:neko-model-x
           #:neko-model-y
           #:neko-model-sprite-key
           #:neko-model-direction
           #:neko-model-mode
           #:neko-model-state
           #:neko-model-screen-width
           #:neko-model-screen-height
           #:neko-model-sprite-size
           #:neko-model-perched-p
           #:set-neko-model-screen-size
           #:set-neko-model-sprite-size
           #:set-neko-model-position
           #:set-neko-model-active-window))

(in-package :mezzano.gui.neko.logic)

(defconstant +sprite-size+ 32)
(defconstant +sheet-columns+ 8)
(defconstant +sheet-rows+ 4)

;;; Sprite sheet layout (oneko.js 8x4 grid, matching crgimenes/neko).

(defparameter *sprite-cells*
  '((:up1        . (1 . 2))
    (:up2        . (1 . 3))
    (:upright1   . (0 . 2))
    (:upright2   . (0 . 3))
    (:right1     . (3 . 0))
    (:right2     . (3 . 1))
    (:downright1 . (5 . 1))
    (:downright2 . (5 . 2))
    (:down1      . (6 . 3))
    (:down2      . (7 . 2))
    (:downleft1  . (5 . 3))
    (:downleft2  . (6 . 1))
    (:left1      . (4 . 2))
    (:left2      . (4 . 3))
    (:upleft1    . (1 . 0))
    (:upleft2    . (1 . 1))
    (:idle       . (3 . 2))
    (:awake      . (7 . 3))
    (:yawn       . (3 . 3))
    (:scratch1   . (5 . 0))
    (:scratch2   . (6 . 0))
    (:wash       . (7 . 0))
    (:sleep1     . (2 . 0))
    (:sleep2     . (2 . 1))))

(defun sprite-sheet-cell (key)
  "Return the sheet column and row of sprite KEY."
  (let ((cell (cdr (assoc key *sprite-cells*))))
    (unless cell
      (error "Unknown neko sprite ~S." key))
    (values (car cell) (cdr cell))))

(defparameter *direction-order*
  #(:right :downright :down :downleft :left :upleft :up :upright)
  "Movement directions in clockwise order, starting at east.")

(defun angular-distance (a b)
  (let ((d (abs (- a b))))
    (min d (- 360.0f0 d))))

(defun direction-for-vector (dx dy &optional previous)
  "Return the movement direction keyword for a vector pointing toward the target.
When PREVIOUS is supplied, keep it while the vector stays within its sector
plus a small hysteresis band, matching classic Neko's stable facing."
  (let* ((fdx (float dx 0.0f0))
         (fdy (float dy 0.0f0))
         (dist (sqrt (+ (* fdx fdx) (* fdy fdy)))))
    (if (<= dist 0.0f0)
        (or previous :down)
        (let* ((angle (atan fdy fdx))
               (degrees (mod (* angle #.(float (/ 180.0d0 pi) 0.0f0)) 360.0f0))
               (sector (/ 360.0f0 (float (length *direction-order*) 0.0f0)))
               (half (* sector 0.5f0)))
          (flet ((center (direction)
                   (let ((index (position direction *direction-order*)))
                     (* (float index 0.0f0) sector))))
            (if (and previous
                     (position previous *direction-order*)
                     (<= (angular-distance degrees (center previous))
                         (+ half 3.0f0)))
                previous
                (let ((index (round degrees sector)))
                  (aref *direction-order* (mod index (length *direction-order*))))))))))

(defparameter *movement-frames*
  '((:up        . (:up1 :up2))
    (:upright   . (:upright1 :upright2))
    (:right     . (:right1 :right2))
    (:downright . (:downright1 :downright2))
    (:down      . (:down1 :down2))
    (:downleft  . (:downleft1 :downleft2))
    (:left      . (:left1 :left2))
    (:upleft    . (:upleft1 :upleft2))))

(defun movement-sprite (direction frame)
  "Return the sprite key for DIRECTION and animation FRAME (0 or 1)."
  (let ((frames (cdr (assoc direction *movement-frames*))))
    (unless frames
      (error "Unknown neko direction ~S." direction))
    (if (zerop (mod frame 2))
        (first frames)
        (second frames))))

;;; WAV decoding (PCM 8-bit unsigned or 16-bit signed, mono or stereo).

(defun u16le (bytes offset)
  (+ (aref bytes offset)
     (ash (aref bytes (+ offset 1)) 8)))

(defun u32le (bytes offset)
  (+ (aref bytes offset)
     (ash (aref bytes (+ offset 1)) 8)
     (ash (aref bytes (+ offset 2)) 16)
     (ash (aref bytes (+ offset 3)) 24)))

(defun chunk-id-p (bytes offset string)
  (dotimes (i (length string) t)
    (unless (eql (aref bytes (+ offset i)) (char-code (char string i)))
      (return nil))))

(defun parse-wav (bytes)
  "Parse a RIFF/WAVE byte vector.
Return SAMPLE-RATE, CHANNELS, BITS-PER-SAMPLE, DATA-OFFSET and DATA-LENGTH,
or NIL if the data is not a supported PCM WAV file."
  (when (and (>= (length bytes) 12)
             (chunk-id-p bytes 0 "RIFF")
             (chunk-id-p bytes 8 "WAVE"))
    (let ((pos 12)
          (rate nil) (channels nil) (bits nil)
          (data-offset nil) (data-length nil))
      (loop while (<= (+ pos 8) (length bytes))
            for size = (u32le bytes (+ pos 4))
            for id-offset = pos
            do (cond
                 ((chunk-id-p bytes id-offset "fmt ")
                  (when (and (>= size 16) (<= (+ pos 8 16) (length bytes)))
                    (let ((format-tag (u16le bytes (+ pos 8))))
                      (when (eql format-tag 1)
                        (setf channels (u16le bytes (+ pos 10))
                              rate (u32le bytes (+ pos 12))
                              bits (u16le bytes (+ pos 22)))))))
                 ((chunk-id-p bytes id-offset "data")
                  (setf data-offset (+ pos 8)
                        data-length (min size (- (length bytes) data-offset)))))
               ;; Chunks are word aligned.
               (setf pos (+ pos 8 size (logand size 1)))
               (when (and data-offset rate)
                 (return)))
      (when (and rate channels bits data-offset)
        (values rate channels bits data-offset data-length)))))

(defun wav-sample (bytes offset bits)
  (cond ((= bits 8)
         (/ (- (aref bytes offset) 128) 128.0f0))
        ((= bits 16)
         (let ((raw (u16le bytes offset)))
           (/ (if (> raw 32767) (- raw 65536) raw) 32768.0f0)))
        (t 0.0f0)))

(defun wav->stereo-floats (bytes)
  "Decode a PCM WAV byte vector into an interleaved stereo single-float array.
Return the sample array and its sample rate, or NIL if unsupported."
  (multiple-value-bind (rate channels bits data-offset data-length)
      (parse-wav bytes)
    (when (and rate (or (= channels 1) (= channels 2))
               (or (= bits 8) (= bits 16)))
      (let* ((bytes-per-sample (if (= bits 8) 1 2))
             (frame-size (* channels bytes-per-sample))
             (frames (floor data-length frame-size))
             (samples (make-array (* 2 frames) :element-type 'single-float)))
        (dotimes (i frames)
          (let* ((base (+ data-offset (* i frame-size)))
                 (left (wav-sample bytes base bits))
                 (right (if (> channels 1)
                            (wav-sample bytes (+ base bytes-per-sample) bits)
                            left)))
            (setf (aref samples (* 2 i)) left
                  (aref samples (+ (* 2 i) 1)) right)))
        (values samples rate)))))

;;; Classic xneko/oneko behaviour parameters (at 1x display scale).
;;; Tuned to stay polite and unobtrusive: gives the cursor comfortable breathing
;;; room and sleeps peacefully atop the titlebar when a game window is active.

(defparameter *stop-distance* 30.0f0
  "Stop chasing once within this logical distance of the target (classic oneko catch).")

(defparameter *wake-distance* 48.0f0
  "Wake from idle/sleep once the cursor moves past this logical distance.")

(defparameter *hop-interval* 0.125f0
  "Seconds between discrete movement hops (exact 8 Hz, locked to the 2-frame stride).")

(defparameter *hop-distance* 16.0f0
  "Logical pixels traversed per discrete hop (classic 128 px/s stride).")

(defparameter *alert-duration* 0.28f0
  "Duration of the surprised :alert pause when waking from sleep/grooming.")

(defparameter *idle-sit-time* 1.40f0
  "Calm sitting pause after reaching the cursor before grooming or scratching.")

(defparameter *idle-scratch-time* 1.40f0)
(defparameter *idle-scratch-frame-time* 0.16f0)

(defparameter *idle-wash-time* 1.40f0)
(defparameter *idle-wash-frame-time* 0.28f0)

(defparameter *idle-yawn-time* 1.30f0
  "Single held yawn duration before curling up to sleep.")

(defparameter *idle-sleep-frame-time* 1.00f0
  "Slow breathing cadence while curled up asleep.")

(defparameter *game-window-kinds*
  '(:game :quake :doom :cave-story :doukutsu :sdl-game :virgl-demo)
  "Active window kinds that trigger Neko's cozy top-edge sleeping perch.")

;;; Behaviour model.

(defstruct neko-model
  (x 512.0f0 :type single-float)
  (y 384.0f0 :type single-float)
  (screen-width 1024 :type fixnum)
  (screen-height 768 :type fixnum)
  (sprite-size +sprite-size+ :type fixnum)
  (mode :idle)        ; :idle, :alert, :chase, or :perch
  (state :sit)        ; :sit, :scratch, :wash, :yawn, :sleep, :alert, or :moving
  (state-time 0.0f0 :type single-float)
  (hop-timer 0.0f0 :type single-float)
  (anim-frame 0 :type fixnum)
  (direction :down)
  (sprite-key :idle)
  (last-mouse-x nil)
  (last-mouse-y nil)
  (active-window nil) ; NIL or (x y width height kind grabp)
  (perched-p nil))

(defun model-scale (model)
  (/ (float (neko-model-sprite-size model) 0.0f0)
     (float +sprite-size+ 0.0f0)))

(defun clamp-coordinate (value min max)
  (max min (min value max)))

(defun clamp-to-screen (model x y)
  (let ((half (truncate (neko-model-sprite-size model) 2))
        (sw (neko-model-screen-width model))
        (sh (neko-model-screen-height model)))
    (values (clamp-coordinate (float x 0.0f0) (float half 0.0f0) (float (max half (- sw half)) 0.0f0))
            (clamp-coordinate (float y 0.0f0) (float half 0.0f0) (float (max half (- sh half)) 0.0f0)))))

(defun set-neko-model-screen-size (model width height)
  (setf (neko-model-screen-width model) width
        (neko-model-screen-height model) height)
  (multiple-value-bind (cx cy)
      (clamp-to-screen model (neko-model-x model) (neko-model-y model))
    (setf (neko-model-x model) cx
          (neko-model-y model) cy))
  model)

(defun set-neko-model-sprite-size (model size)
  (setf (neko-model-sprite-size model) (max 1 size))
  (set-neko-model-screen-size model
                              (neko-model-screen-width model)
                              (neko-model-screen-height model)))

(defun set-neko-model-position (model x y)
  (multiple-value-bind (cx cy) (clamp-to-screen model x y)
    (setf (neko-model-x model) cx
          (neko-model-y model) cy))
  model)

(defun set-neko-model-active-window (model activep x y width height kind &optional grabp)
  "Update active window metadata used for the cozy game-window sleeping perch."
  (setf (neko-model-active-window model)
        (when (and activep width height (plusp width) (plusp height))
          (list x y width height kind grabp)))
  model)

(defun game-window-info-p (info)
  "True when active window INFO describes a videogame or cursor-grabbing window."
  (when info
    (destructuring-bind (wx wy ww wh kind grabp) info
      (declare (ignore wx wy ww wh))
      (or grabp
          (member kind *game-window-kinds*)))))

(defun game-perch-spot (model info)
  "Return (values px py) for Neko to sleep peacefully atop the game window's top edge."
  (when info
    (destructuring-bind (wx wy ww wh kind grabp) info
      (declare (ignore wh kind grabp))
      (let* ((size (neko-model-sprite-size model))
             (half (truncate size 2))
             (scale (model-scale model))
             ;; Rest on the left shoulder of the titlebar, clear of centered title & right buttons.
             (preferred-x (+ wx (max (+ half (round (* 12.0f0 scale)))
                                     (round (* ww 0.22f0)))))
             (max-x (max (+ wx half) (- (+ wx ww) half (round (* 56.0f0 scale)))))
             (px (min preferred-x max-x))
             ;; Paws resting cleanly right on top of the window's top frame border.
             (py (- wy half (- (round (* 1.0f0 scale))))))
        (clamp-to-screen model px py)))))

(defun enter-idle (model)
  (setf (neko-model-mode model) :idle
        (neko-model-state model) :sit
        (neko-model-state-time model) 0.0f0
        (neko-model-hop-timer model) 0.0f0
        (neko-model-anim-frame model) 0
        (neko-model-sprite-key model) :idle))

(defun enter-alert (model)
  (setf (neko-model-mode model) :alert
        (neko-model-state model) :alert
        (neko-model-state-time model) 0.0f0
        (neko-model-hop-timer model) 0.0f0
        (neko-model-sprite-key model) :awake))

(defun enter-chase (model dx dy)
  (setf (neko-model-mode model) :chase
        (neko-model-state model) :moving
        (neko-model-state-time model) 0.0f0
        (neko-model-hop-timer model) 0.0f0
        (neko-model-anim-frame model) 0
        (neko-model-direction model)
        (direction-for-vector dx dy (neko-model-direction model))
        (neko-model-sprite-key model)
        (movement-sprite (neko-model-direction model) 0)))

(defun advance-idle (model dt)
  "Advance the idle state machine, returning a sound keyword or NIL."
  (let ((sound nil))
    (incf (neko-model-state-time model) dt)
    (case (neko-model-state model)
      (:sit
       (setf (neko-model-sprite-key model) :idle)
       (when (>= (neko-model-state-time model) *idle-sit-time*)
         (setf (neko-model-state model) (if (zerop (random 2)) :scratch :wash)
               (neko-model-state-time model) 0.0f0)))
      (:scratch
       (setf (neko-model-sprite-key model)
             (if (evenp (floor (/ (neko-model-state-time model)
                                  *idle-scratch-frame-time*)))
                 :scratch1
                 :scratch2))
       (when (>= (neko-model-state-time model) *idle-scratch-time*)
         (setf (neko-model-state model) :yawn
               (neko-model-state-time model) 0.0f0
               (neko-model-sprite-key model) :yawn
               sound :yawn)))
      (:wash
       (setf (neko-model-sprite-key model)
             (if (evenp (floor (/ (neko-model-state-time model)
                                  *idle-wash-frame-time*)))
                 :wash
                 :idle))
       (when (>= (neko-model-state-time model) *idle-wash-time*)
         (setf (neko-model-state model) :yawn
               (neko-model-state-time model) 0.0f0
               (neko-model-sprite-key model) :yawn
               sound :yawn)))
      (:yawn
       (setf (neko-model-sprite-key model) :yawn)
       (when (>= (neko-model-state-time model) *idle-yawn-time*)
         (setf (neko-model-state model) :sleep
               (neko-model-state-time model) 0.0f0
               (neko-model-sprite-key model) :sleep1
               sound :sleep)))
      (:sleep
       (setf (neko-model-sprite-key model)
             (if (evenp (floor (/ (neko-model-state-time model)
                                  *idle-sleep-frame-time*)))
                 :sleep1
                 :sleep2)))
      (otherwise
       (enter-idle model)))
    sound))

(defun perform-chase-hop (model target-x target-y scale stop-dist)
  "Execute one classic discrete hop toward TARGET-X, TARGET-Y.
Returns NIL if the cat reached the target or a screen edge and entered idle."
  (let* ((x (neko-model-x model))
         (y (neko-model-y model))
         (dx (- target-x x))
         (dy (- target-y y))
         (dist (sqrt (+ (* dx dx) (* dy dy)))))
    (if (<= dist stop-dist)
        (progn
          (enter-idle model)
          nil)
        (let* ((step (min (* *hop-distance* scale) dist))
               (ratio (/ step dist)))
          (multiple-value-bind (nx ny)
              (clamp-to-screen model (+ x (* dx ratio)) (+ y (* dy ratio)))
            (let ((moved (sqrt (+ (* (- nx x) (- nx x))
                                  (* (- ny y) (- ny y))))))
              (if (< moved 0.5f0)
                  (progn
                    (enter-idle model)
                    nil)
                  (let* ((dir (direction-for-vector dx dy (neko-model-direction model)))
                         (frame (mod (1+ (neko-model-anim-frame model)) 2)))
                    (setf (neko-model-x model) nx
                          (neko-model-y model) ny
                          (neko-model-direction model) dir
                          (neko-model-anim-frame model) frame
                          (neko-model-sprite-key model) (movement-sprite dir frame))
                    t))))))))

(defun enter-perch-sleep (model)
  (setf (neko-model-mode model) :perch
        (neko-model-perched-p model) t
        (neko-model-state model) :sit
        (neko-model-state-time model) 0.0f0
        (neko-model-hop-timer model) 0.0f0
        (neko-model-anim-frame model) 0
        (neko-model-sprite-key model) :idle))

(defun update-neko-model (model dt mouse-x mouse-y)
  "Advance MODEL by DT seconds with the cursor at MOUSE-X, MOUSE-Y.
When a game window is active, Neko hops onto the top edge of the game window
and curls up to sleep peacefully until you leave the game.
Otherwise runs the classic polite xneko/oneko cycle.
Return a sound keyword (:awake, :yawn, :sleep) or NIL."
  (let* ((dt (max 0.0f0 (float dt 0.0f0)))
         (scale (model-scale model))
         (stop-dist (* *stop-distance* scale))
         (wake-dist (* *wake-distance* scale))
         (win-info (neko-model-active-window model))
         (gamep (game-window-info-p win-info))
         (sound nil))
    (setf (neko-model-last-mouse-x model) mouse-x
          (neko-model-last-mouse-y model) mouse-y)
    (cond
      ;; Cozy game-window top-edge perch: hop onto the window's top border and nap!
      (gamep
       (multiple-value-bind (px py) (game-perch-spot model win-info)
         (let* ((dx (- px (neko-model-x model)))
                (dy (- py (neko-model-y model)))
                (dist (sqrt (+ (* dx dx) (* dy dy))))
                (arrive-dist (* 6.0f0 scale)))
           (unless (eql (neko-model-mode model) :perch)
             (setf (neko-model-mode model) :perch
                   (neko-model-perched-p model) t
                   (neko-model-hop-timer model) 0.0f0)
             (if (<= dist arrive-dist)
                 (enter-perch-sleep model)
                 (setf (neko-model-state model) :moving)))
           (cond
             ((<= dist arrive-dist)
              (when (eql (neko-model-state model) :moving)
                (setf (neko-model-x model) px
                      (neko-model-y model) py)
                (enter-perch-sleep model))
              ;; Gently advance to yawn -> sleep without emitting noisy game-interrupting sounds.
              (advance-idle model dt))
             (t
              (setf (neko-model-state model) :moving)
              (incf (neko-model-hop-timer model) dt)
              (loop while (and (eql (neko-model-state model) :moving)
                               (>= (neko-model-hop-timer model) *hop-interval*))
                    do (decf (neko-model-hop-timer model) *hop-interval*)
                       (let* ((cx (neko-model-x model))
                              (cy (neko-model-y model))
                              (rx (- px cx))
                              (ry (- py cy))
                              (rdist (sqrt (+ (* rx rx) (* ry ry)))))
                         (if (<= rdist arrive-dist)
                             (progn
                               (setf (neko-model-x model) px
                                     (neko-model-y model) py)
                               (enter-perch-sleep model))
                             (let* ((step (min (* *hop-distance* scale) rdist))
                                    (ratio (/ step rdist)))
                               (multiple-value-bind (nx ny)
                                   (clamp-to-screen model (+ cx (* rx ratio)) (+ cy (* ry ratio)))
                                 (let ((dir (direction-for-vector rx ry (neko-model-direction model)))
                                       (frame (mod (1+ (neko-model-anim-frame model)) 2)))
                                   (setf (neko-model-x model) nx
                                         (neko-model-y model) ny
                                         (neko-model-direction model) dir
                                         (neko-model-anim-frame model) frame
                                         (neko-model-sprite-key model) (movement-sprite dir frame)))))))))))))
      (t
       ;; Transition gently out of :perch into :idle (stay napping until mouse moves away!).
       (when (eql (neko-model-mode model) :perch)
         (setf (neko-model-mode model) :idle
               (neko-model-perched-p model) nil)
         (when (eql (neko-model-state model) :moving)
           (enter-idle model)))
       (multiple-value-bind (target-x target-y)
           (clamp-to-screen model mouse-x mouse-y)
         (let* ((dx (- target-x (neko-model-x model)))
                (dy (- target-y (neko-model-y model)))
                (dist (sqrt (+ (* dx dx) (* dy dy)))))
           (ecase (neko-model-mode model)
             (:idle
              (if (> dist wake-dist)
                  (if (and (eql (neko-model-state model) :sit)
                           (< (neko-model-state-time model) 1.0f0))
                      ;; Still freshly awake & alert -> chase immediately without stalling!
                      (progn
                        (enter-chase model dx dy)
                        (perform-chase-hop model target-x target-y scale stop-dist))
                      (progn
                        ;; Startled (!) wake from sleep/grooming/yawning, soft meow only from sleep.
                        (when (eql (neko-model-state model) :sleep)
                          (setf sound :awake))
                        (enter-alert model)))
                  (setf sound (advance-idle model dt))))
             (:alert
              (setf (neko-model-sprite-key model) :awake)
              (incf (neko-model-state-time model) dt)
              (cond
                ((<= dist stop-dist)
                 (enter-idle model))
                ((>= (neko-model-state-time model) *alert-duration*)
                 (enter-chase model dx dy)
                 (perform-chase-hop model target-x target-y scale stop-dist))))
             (:chase
              (if (<= dist stop-dist)
                  (enter-idle model)
                  (progn
                    (incf (neko-model-hop-timer model) dt)
                    (loop while (and (eql (neko-model-mode model) :chase)
                                     (>= (neko-model-hop-timer model) *hop-interval*))
                          do (decf (neko-model-hop-timer model) *hop-interval*)
                             (perform-chase-hop model target-x target-y scale stop-dist))))))))))
    sound))

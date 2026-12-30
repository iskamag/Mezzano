;;;; Neko desktop pet.
;;;;
;;;; A classic Neko: it chases the global mouse cursor, stops when close,
;;;; then idles through awake/scratch/wash/yawn and sleeps until the cursor
;;;; moves away again. It hides while the screensaver is active.
;;;;
;;;; It lives in a click-through always-on-top compositor overlay window
;;;; (:layer :overlay), so it never steals mouse or keyboard input.
;;;;
;;;; The desktop icon calls (mezzano.gui.neko:toggle); clicking it again
;;;; stops the cat.

(defpackage :mezzano.gui.neko
  (:use :cl)
  (:local-nicknames (:gui :mezzano.gui)
                    (:comp :mezzano.gui.compositor)
                    (:logic :mezzano.gui.neko.logic)
                    (:scale :mezzano.gui.scale)
                    (:sup :mezzano.supervisor)
                    (:sync :mezzano.sync)
                    (:sound :mezzano.driver.sound))
  (:export #:spawn
           #:stop
           #:toggle
           #:*quiet*))

(in-package :mezzano.gui.neko)

(defvar *quiet* t
  "When true, the cat stays silent instead of playing WAV sounds.")

(defparameter *sound-volume* 0.14f0
  "Gentle gain applied to Neko sounds when *QUIET* is NIL.")

(defparameter *sound-cooldown-seconds* 25.0f0
  "Minimum seconds between Neko sounds when *QUIET* is NIL.")

(defvar *last-sound-time* nil)

(defun monotonic-seconds-since (hpt-then hpt-now)
  (let ((delta (- hpt-now hpt-then)))
    (if (plusp delta)
        (/ (float (sup:high-precision-time-units-to-internal-time-units delta) 0.0f0)
           (float internal-time-units-per-second 0.0f0))
        0.0f0)))

(defvar *neko-lock* (sup:make-mutex "Neko lock"))
(defvar *neko* nil
  "The running Neko pet instance, or NIL.")

(defvar *sheet-path* "LOCAL:>Neko>neko.png")
(defvar *sound-cache* (make-hash-table :test 'eq :synchronized t))

(defclass neko-pet ()
  ((%fifo :initarg :fifo :reader pet-fifo)
   (%model :initarg :model :reader pet-model)
   (%sheet :initarg :sheet :reader pet-sheet)
   (%framebuffer :initform nil :accessor pet-framebuffer)
   (%window :initform nil :accessor pet-window)
   (%last-x :initform nil :accessor last-sprite-x)
   (%last-y :initform nil :accessor last-sprite-y)
   (%last-sprite :initform nil :accessor last-sprite)
   (%last-tick-time :initform nil :accessor last-tick-time)
   (%hidden :initform nil :accessor pet-hidden-p)
   (%quit :initform nil :accessor quit-requested)))

(defun load-sheet ()
  "Load the sprite sheet scaled for the current display scale.
Return the sheet surface and the scaled cell size."
  (let* ((base (mezzano.gui.image:load-image *sheet-path*))
         (display-scale scale:*display-scale*))
    (if (= display-scale 1)
        (values base logic:+sprite-size+)
        (let* ((cell (max 1 (round (* logic:+sprite-size+ display-scale))))
               (sheet (gui:make-surface (* logic:+sheet-columns+ cell)
                                        (* logic:+sheet-rows+ cell)))
               (tmp (gui:make-surface logic:+sprite-size+ logic:+sprite-size+)))
          (dotimes (row logic:+sheet-rows+)
            (dotimes (col logic:+sheet-columns+)
              (gui:bitblt :set logic:+sprite-size+ logic:+sprite-size+
                          base (* col logic:+sprite-size+) (* row logic:+sprite-size+)
                          tmp 0 0)
              (let ((scaled (scale:scale-surface tmp display-scale)))
                (gui:bitblt :set cell cell scaled 0 0 sheet (* col cell) (* row cell)))))
          (values sheet cell)))))

(defun read-binary-file (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((data (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence data stream)
      data)))

(defun sound-filename (name)
  "Map logical sound keywords to filenames under LOCAL:>Neko>."
  (case name
    (:yawn "idle3")
    (otherwise (string-downcase (symbol-name name)))))

(defun sound-samples (name)
  "Return (values float-samples sample-rate) for sound NAME, or NIL."
  (multiple-value-bind (cached presentp) (gethash name *sound-cache*)
    (if presentp
        cached
        (let* ((path (make-pathname :host :local
                                    :directory '(:absolute "Neko")
                                    :name (sound-filename name)
                                    :type "wav"))
               (decoded
                (handler-case
                    (multiple-value-bind (samples rate)
                        (logic:wav->stereo-floats (read-binary-file path))
                      (when samples
                        (list samples rate)))
                  (error () nil))))
          (setf (gethash name *sound-cache*) decoded)
          decoded))))

(defun play-sound (name)
  (unless *quiet*
    (let ((now (sup:get-high-precision-timer)))
      (when (and *last-sound-time*
                 (< (monotonic-seconds-since *last-sound-time* now)
                    *sound-cooldown-seconds*))
        (return-from play-sound nil))
      (setf *last-sound-time* now))
    (let ((decoded (sound-samples name)))
      (when decoded
        (let* ((samples (first decoded))
               (rate (second decoded))
               (gain (float *sound-volume* 0.0f0)))
          (sup:make-thread
           (lambda ()
             (handler-case
                 (let ((sink (sound:make-sound-output-sink
                              :format :pcm-single-float
                              :sample-rate rate
                              :volume gain
                              :buffer-duration 0.2)))
                   (loop with offset = 0
                         with limit = (length samples)
                         with stalled-since = nil
                         while (< offset limit)
                         do (let ((new-offset (sound:output-sound samples sink
                                                                  :start offset
                                                                  :wait-p nil)))
                              (if (> new-offset offset)
                                  (setf offset new-offset
                                        stalled-since nil)
                                  ;; No sound card draining the sink; give up after a second.
                                  (progn
                                    (when (null stalled-since)
                                      (setf stalled-since (sup:get-high-precision-timer)))
                                    (when (> (monotonic-seconds-since stalled-since
                                                                      (sup:get-high-precision-timer))
                                             1.0f0)
                                      (return))
                                    (sleep 0.02))))))
               (error () nil)))
           :name (format nil "Neko sound ~(~A~)" name)))))))

(defun draw-neko (pet framebuffer)
  (let* ((model (pet-model pet))
         (sheet (pet-sheet pet))
         (window (pet-window pet))
         (sprite-key (logic:neko-model-sprite-key model))
         (size (logic:neko-model-sprite-size model))
         (half (truncate size 2))
         (x (- (round (logic:neko-model-x model)) half))
         (y (- (round (logic:neko-model-y model)) half))
         (old-x (last-sprite-x pet))
         (old-y (last-sprite-y pet))
         (old-sprite (last-sprite pet))
         (pos-changed (not (and old-x old-y (= old-x x) (= old-y y))))
         (sprite-changed (not (eql old-sprite sprite-key))))
    (when (or pos-changed sprite-changed)
      (when sprite-changed
        (multiple-value-bind (col row) (logic:sprite-sheet-cell sprite-key)
          (gui:bitblt :set size size sheet (* col size) (* row size) framebuffer 0 0)))
      (when pos-changed
        (comp:move-window window x y))
      (when (and sprite-changed (not pos-changed))
        (comp:damage-window window 0 0 size size))
      (setf (last-sprite-x pet) x
            (last-sprite-y pet) y
            (last-sprite pet) sprite-key))))

(defun clear-neko (pet framebuffer)
  "Erase the sprite buffer while hidden (e.g. screensaver active)."
  (when (last-sprite pet)
    (let ((size (logic:neko-model-sprite-size (pet-model pet))))
      (gui:bitset :set size size #x00000000 framebuffer 0 0)
      (comp:damage-window (pet-window pet) 0 0 size size)
      (setf (last-sprite pet) nil))))

(defun neko-tick (pet)
  (let* ((model (pet-model pet))
         (framebuffer (pet-framebuffer pet))
         (now (sup:get-high-precision-timer))
         (prev (last-tick-time pet))
         (dt (if prev
                 (let ((elapsed (monotonic-seconds-since prev now)))
                   (if (> elapsed 2.0f0)
                       (/ 1.0f0 15.0f0)
                       (max 0.001f0 (min 0.35f0 elapsed))))
                 (/ 1.0f0 15.0f0))))
    (setf (last-tick-time pet) now)
    (when framebuffer
      (if (pet-hidden-p pet)
          (clear-neko pet framebuffer)
          (multiple-value-bind (buttons mouse-x mouse-y) (comp:global-mouse-state)
            (declare (ignore buttons))
            (let ((sound (logic:update-neko-model model dt mouse-x mouse-y)))
              (when sound
                (play-sound sound))
              (draw-neko pet framebuffer)))))))

(defun neko-dispatch-event (pet event)
  (cond
    ((typep event 'comp:screen-geometry-update)
     (logic:set-neko-model-screen-size (pet-model pet)
                                       (comp:width event)
                                       (comp:height event))
     (when (and (pet-framebuffer pet) (not (pet-hidden-p pet)))
       (draw-neko pet (pet-framebuffer pet))))
    ((typep event 'comp:active-window-update)
     (let ((activep (comp:active-window-update-activep event))
           (wx (comp:active-window-update-x event))
           (wy (comp:active-window-update-y event))
           (ww (comp:active-window-update-width event))
           (wh (comp:active-window-update-height event))
           (kind (comp:active-window-update-kind event))
           (grabp (comp:active-window-update-grabp event)))
       (logic:set-neko-model-active-window (pet-model pet) activep wx wy ww wh kind grabp)
       ;; The overlay sits above the screensaver layer; hide the cat while
       ;; the screensaver is active so it does not draw over it.
       (let ((hidden (and activep (eql kind :screensaver))))
         (setf (pet-hidden-p pet) hidden)
         (when (pet-framebuffer pet)
           (if hidden
               (clear-neko pet (pet-framebuffer pet))
               (neko-tick pet))))))
    ((or (typep event 'comp:window-close-event)
         (typep event 'comp:quit-event))
     (throw 'neko-quit nil))))

(defun neko-tick-interval (pet)
  "Lockstep cadence (exact multiples of 125ms hop interval — zero beat jitter!):
0 Hz when hidden, 8 Hz asleep (snappy 125ms wake), 16 Hz active."
  (cond
    ((pet-hidden-p pet) nil)
    ((eql (logic:neko-model-state (pet-model pet)) :sleep) 1/8)
    (t 1/16)))

(defun neko-main (pet)
  (unwind-protect
       (catch 'neko-quit
         (let ((size (logic:neko-model-sprite-size (pet-model pet))))
           (comp:with-window (window (pet-fifo pet)
                                     size size
                                     :layer :overlay
                                     :kind :neko
                                     :name "Neko")
             (setf (pet-window pet) window
                   (pet-framebuffer pet) (comp:window-buffer window))
             (comp:subscribe-notification window :screen-geometry)
             (comp:subscribe-notification window :active-window)
             (mezzano.internals::log-and-ignore-errors
               (neko-tick pet))
             (sup:with-timer (timer :relative 0 :name "Neko")
               (let ((timer-armed-p nil))
                 (loop
                    (when (quit-requested pet)
                      (return))
                    (when (and timer-armed-p (sup:timer-expired-p timer))
                      (setf timer-armed-p nil)
                      (mezzano.internals::log-and-ignore-errors
                        (neko-tick pet)))
                    (let ((interval (neko-tick-interval pet)))
                      (cond
                        (interval
                         (unless timer-armed-p
                           (sup:timer-arm interval timer)
                           (setf timer-armed-p t))
                         (sync:wait-for-objects timer (pet-fifo pet)))
                        (t
                         (when timer-armed-p
                           (sup:timer-disarm-absolute timer)
                           (setf timer-armed-p nil))
                         (sync:wait-for-objects (pet-fifo pet)))))
                    (loop
                       (multiple-value-bind (event validp)
                           (sync:mailbox-receive (pet-fifo pet) :wait-p nil)
                         (unless validp
                           (return))
                         (mezzano.internals::log-and-ignore-errors
                           (neko-dispatch-event pet event))))))))))
    (setf (pet-window pet) nil
          (pet-framebuffer pet) nil)
    (sup:with-mutex (*neko-lock*)
      (when (eql *neko* pet)
        (setf *neko* nil)))))

(defun spawn-locked ()
  (let ((model (logic:make-neko-model)))
    (multiple-value-bind (width height) (comp:screen-dimensions)
      (logic:set-neko-model-screen-size model width height)
      (logic:set-neko-model-position model (truncate width 2) (truncate height 2)))
    (multiple-value-bind (sheet sprite-size) (load-sheet)
      (logic:set-neko-model-sprite-size model sprite-size)
      (let ((pet (make-instance 'neko-pet
                                :fifo (sup:make-fifo 50)
                                :model model
                                :sheet sheet)))
        (setf *neko* pet)
        (sup:make-thread (lambda () (neko-main pet)) :name "Neko")
        pet))))

(defun spawn ()
  "Start the Neko desktop pet, if it is not already running."
  (sup:with-mutex (*neko-lock*)
    (unless *neko*
      (spawn-locked))))

(defun stop ()
  "Stop the Neko desktop pet, if it is running."
  (sup:with-mutex (*neko-lock*)
    (let ((pet *neko*))
      (when pet
        (setf (quit-requested pet) t
              *neko* nil)
        (ignore-errors
          (sync:mailbox-send (make-instance 'comp:quit-event) (pet-fifo pet) :wait-p nil))
        t))))

(defun toggle ()
  "Start the Neko desktop pet, or stop it if it is already running."
  (sup:with-mutex (*neko-lock*)
    (cond (*neko*
           (let ((pet *neko*))
             (setf (quit-requested pet) t
                   *neko* nil)
             (ignore-errors
               (sync:mailbox-send (make-instance 'comp:quit-event) (pet-fifo pet) :wait-p nil)))
           nil)
          (t
           (spawn-locked)
           t))))

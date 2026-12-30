;;;; Cathedral Bookcase Music Player window:
;;;; - Multi-Shelf Bookcase Overview (Spines with cover art <-> Square Covers)
;;;; - Opened Cathedral Book Chamber (parting spines, rising acoustic liquid-light
;;;;   fill + optical sight-rail scrubbing, bounded metro track scroll with
;;;;   folding first/last bookends, jewel vertical mullion seismograph)
;;;; - 100% Full-Bleed lazy-initialized projectM Visualizer with preset switcher
;;;; - Compact Pocket Widget (MINI) mode + resizable window + offscreen double buffer.
(in-package #:mezzano.gui.music-player)

;;; Structures

(defstruct fonts
  title-xl
  track-hi
  track-mid
  track-lo
  spine-bold
  spine
  body
  body-bold
  small
  small-bold
  mono
  mono-bold
  numeral)

(defstruct book-item
  (playlist-index 0 :type fixnum)
  (num-str "01" :type string)
  (display-title "" :type string)
  track)

(defconstant +spine-weight+ 0.14f0)
(defconstant +open-weight+ 1.75f0)

(defstruct (album-book (:conc-name book-) (:constructor make-book))
  (key "" :type string)
  (roman "I" :type string)
  (name "" :type string)
  (year-or-fmt "" :type string)
  (artist "" :type string)
  dir-path
  palette
  (items #())
  (focused-idx 0 :type fixnum)
  (scroll-pos 0.0f0 :type single-float)
  (weight +spine-weight+ :type single-float)
  (selecting-p nil)
  (weight-vel 0.0f0 :type single-float)
  (hover-lift 0.0f0 :type single-float))

(defstruct shelf
  (artist "" :type string)
  (books #()))

(defstruct (content-layout (:conc-name layout-) (:constructor make-layout))
  (fw 0 :type fixnum) (fh 0 :type fixnum)
  (cx 0 :type fixnum) (cy 0 :type fixnum)
  (cw 1 :type fixnum) (ch 1 :type fixnum))

(defstruct hit-rect
  kind
  data
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (min-y 0 :type fixnum)
  (max-y 0 :type fixnum))

(defstruct (player-view (:constructor make-ui-state) (:conc-name ui-))
  window fifo frame layout fonts
  ;; Offscreen double buffer (cw x ch) + transition scratch + static layer cache
  backbuffer trans-buffer
  static-buffer
  (static-key nil)
  (static-hits nil)
  (chamber-rect nil)
  (chamber-base-key nil)
  (chamber-hits nil)
  (chamber-liq-rail-hit nil)
  ;; Playback interpolation and animation
  (liquid-sim (make-liquid-sim))
  (trans-key nil)
  (spring-accum 0.0f0 :type single-float)
  (bass-env 0.0f0 :type single-float)
  (bass-flux 0.0f0 :type single-float)
  (mid-flux 0.0f0 :type single-float)
  (smooth-frac 0.0f0 :type single-float)
  (anchor-voice nil)
  (anchor-pos -1 :type integer)
  (anchor-ticks 0 :type integer)
  (marquee-offset 0.0f0 :type single-float)
  (morph-anim 0.0f0 :type single-float)
  (crest-hover 0.0f0 :type single-float)
  (radio-mode nil)
  (radio-state nil)
  (radio-last-gen -1 :type fixnum)
  (radio-anim 0.0f0 :type single-float)
  (marquee-key nil)
  (marquee-str nil)
  (last-anim-draw 0)
  (last-diamond-kick -1.0f0 :type single-float)
  (springs-active nil)
  (shell-springs-active nil)
  ;; Library model
  (shelves #())
  (library-gen -1 :type fixnum)
  (folder-mounted-map nil)
  ;; Spatial & mode state
  (book-open nil)
  (open-anim 0.0f0 :type single-float)
  (open-vel 0.0f0 :type single-float)
  (square-mode nil)
  (vis-mode nil)
  (vis-hud-visible t)
  (mini-mode nil)
  (folders-mode nil)
  (browse-dir nil)
  (browse-hosts nil)
  (browse-subdirs nil)
  (browse-audio-count 0 :type fixnum)
  (browse-scroll 0 :type fixnum)
  (folders-scroll 0 :type fixnum)
  (saved-full-w 0 :type fixnum)
  (saved-full-h 0 :type fixnum)
  (shelf-idx 0 :type fixnum)
  (book-idx 0 :type fixnum)
  (play-shelf -1 :type fixnum)
  (play-book -1 :type fixnum)
  (play-tr -1 :type fixnum)
  (shelf-scroll 0.0f0 :type single-float)
  (shelf-scroll-target 0.0f0 :type single-float)
  ;; Animation timers & visual FX (monotonic get-internal-run-time ticks + single-float anims)
  (last-tick-time 0)
  (anim-t 0.0f0 :type single-float)
  (enter 1.0f0 :type single-float)
  (page-wash 0.0f0 :type single-float)
  (page-dir 1 :type fixnum)
  (kick 0.0f0 :type single-float)
  (pulse 0.0f0 :type single-float)
  levels peaks
  ;; Visualizer metadata cache
  (vis-serial 0)
  (vis-preset-name nil)
  (vis-preset-next-poll 0)
  (vis-last-state nil)
  (vis-last-error nil)
  ;; Interaction state
  (hover-kind nil)
  (hover-data nil)
  (hover-shelf -1 :type fixnum)
  (hover-book -1 :type fixnum)
  (hover-row -1 :type fixnum)
  (hover-liquid nil)
  (press-hit nil)
  (dragging nil) ; NIL, :liquid, :vis-seek, :mini-seek
  (seek-preview nil)
  (hits nil)
  (liquid-rail-hit nil)
  ;; Status toast with auto-expiration
  (message nil)
  (message-error-p nil)
  (message-until 0)
  ;; Async cover worker (multi-album cache + cached Gaussian blurred backdrops)
  cover-map blurred-cover-map cover-pending cover-queue cover-results
  cover-lock cover-cvar cover-worker-stop cover-worker-thread
  ;; Async playback startup & background library scan sync
  async-lock async-error async-loaded
  (scan-running nil)
  (scan-gen 0 :type fixnum)
  (scan-done-gen 0 :type fixnum)
  (scan-done-count 0 :type fixnum)
  (scan-done-msg nil)
  ;; Lifecycle & redraw tracking
  (closing nil)
  (dirty t)
  (last-state nil)
  (last-playing-index :init))

(defvar *thread* nil)
(defvar *player-fifo* nil)
(defvar *pending-path* nil)
(defvar *spawn-lock* (sup:make-mutex "Music spawn"))

(defun clamp (value low high)
  (max low (min high value)))

(defun now-ticks ()
  "Monotonic internal run-time ticks (zero-cons fixnum, never jumps on RTC/NTP updates)."
  (get-internal-run-time))

(defun seconds-to-ticks (seconds)
  (truncate (* (float seconds 0.0f0) #.(float internal-time-units-per-second 0.0f0))))

(defun clock-text (seconds)
  (let ((secs (if (and (numberp seconds) (plusp seconds)) (floor seconds) 0)))
    (multiple-value-bind (minutes rest) (floor secs 60)
      (format nil "~D:~2,'0D" minutes rest))))

(defun roman-numeral (n)
  (let ((table '((1000 . "M") (900 . "CM") (500 . "D") (400 . "CD")
                 (100 . "C") (90 . "XC") (50 . "L") (40 . "XL")
                 (10 . "X") (9 . "IX") (5 . "V") (4 . "IV") (1 . "I")))
        (val (max 1 (round n))))
    (with-output-to-string (out)
      (dolist (pair table)
        (loop while (>= val (car pair))
              do (write-string (cdr pair) out)
                 (decf val (car pair)))))))

(defun set-toast (ui text &key (duration 3.2f0) error-p)
  (setf (ui-message ui) text
        (ui-message-error-p ui) error-p
        (ui-message-until ui) (if text (+ (now-ticks) (seconds-to-ticks duration)) 0)
        (ui-dirty ui) t))

(defun clear-toast (ui)
  (when (ui-message ui)
    (setf (ui-message ui) nil
          (ui-message-error-p ui) nil
          (ui-message-until ui) 0
          (ui-dirty ui) t)))

(defun inside-hit-p (x y hit)
  (and hit
       (<= (hit-rect-x hit) x (+ (hit-rect-x hit) (hit-rect-w hit)))
       (<= (hit-rect-y hit) y (+ (hit-rect-y hit) (hit-rect-h hit)))))

(defun push-hit (ui kind data x y w h &key (min-y 0) (max-y 0))
  (let ((hit (make-hit-rect :kind kind :data data
                            :x (round x) :y (round y)
                            :w (max 0 (round w)) :h (max 0 (round h))
                            :min-y (round min-y) :max-y (round max-y))))
    (push hit (ui-hits ui))
    hit))

;;; Layout & Double Buffer Management

(defun compute-layout (frame framebuffer)
  (multiple-value-bind (fl fr ft fb) (widgets:frame-size frame)
    (let* ((fw (gui:surface-width framebuffer))
           (fh (gui:surface-height framebuffer))
           (cw (max 1 (- fw fl fr)))
           (ch (max 1 (- fh ft fb))))
      (make-layout :fw fw :fh fh
                   :cx fl :cy ft :cw cw :ch ch))))

(defun ensure-backbuffer (ui)
  (let* ((layout (ui-layout ui))
         (cw (layout-cw layout))
         (ch (layout-ch layout))
         (buf (ui-backbuffer ui)))
    (unless (and buf
                 (= (gui:surface-width buf) cw)
                 (= (gui:surface-height buf) ch))
      (setf (ui-backbuffer ui) (gui:make-surface cw ch :format :argb32)
            (ui-trans-buffer ui) nil
            (ui-static-buffer ui) nil
            (ui-static-key ui) nil
            (ui-chamber-base-key ui) nil))
    (ui-backbuffer ui)))

(defun ensure-static-buffer (ui)
  (let* ((layout (ui-layout ui))
         (cw (layout-cw layout))
         (ch (layout-ch layout))
         (buf (ui-static-buffer ui)))
    (unless (and buf
                 (= (gui:surface-width buf) cw)
                 (= (gui:surface-height buf) ch))
      (setf (ui-static-buffer ui) (gui:make-surface cw ch :format :argb32)
            (ui-static-key ui) nil
            (ui-chamber-base-key ui) nil))
    (ui-static-buffer ui)))

(defun ensure-trans-buffer (ui)
  (let* ((layout (ui-layout ui))
         (cw (layout-cw layout))
         (ch (layout-ch layout))
         (buf (ui-trans-buffer ui)))
    (unless (and buf
                 (= (gui:surface-width buf) cw)
                 (= (gui:surface-height buf) ch))
      (setf (ui-trans-buffer ui) (gui:make-surface cw ch :format :argb32)
            (ui-chamber-base-key ui) nil))
    (ui-trans-buffer ui)))

(defun handle-resize-request (ui event)
  (let* ((win (ui-window ui))
         (old-w (comp:width win))
         (old-h (comp:height win))
         (min-w (if (ui-mini-mode ui) (px 340) (px 420)))
         (min-h (if (ui-mini-mode ui) (px 104) (px 320)))
         (new-w (max min-w (comp:width event)))
         (new-h (max min-h (comp:height event))))
    (when (or (/= old-w new-w) (/= old-h new-h))
      (let ((new-fb (gui:make-surface new-w new-h :format :argb32)))
        (widgets:resize-frame (ui-frame ui) new-fb)
        (comp:resize-window win new-fb :origin (comp:resize-origin event))))))

(defun handle-resize-complete (ui)
  (let* ((fb (comp:window-buffer (ui-window ui)))
         (layout (compute-layout (ui-frame ui) fb)))
    (setf (ui-layout ui) layout
          (ui-dirty ui) t)
    (ensure-backbuffer ui)
    (widgets:draw-frame (ui-frame ui))
    (draw-ui ui)))

(defun request-window-size (ui target-w target-h)
  (let* ((win (ui-window ui))
         (w (max (px 320) (round target-w)))
         (h (max (px 104) (round target-h))))
    (unless (and (= w (comp:width win)) (= h (comp:height win)))
      (let ((new-fb (gui:make-surface w h :format :argb32)))
        (widgets:resize-frame (ui-frame ui) new-fb)
        (comp:resize-window win new-fb :origin :top-left)))))

(defmacro reuse-cache-key (previous &rest fields)
  "Evaluate fields once, allocating a fresh list only when a field changed."
  (let ((key (gensym)) (tail (gensym))
        (vars (loop repeat (length fields) collect (gensym))))
    `(let* ((,key ,previous)
            (,tail ,key)
            ,@(mapcar #'list vars fields))
       (if (and ,@(loop for v in vars collect `(and ,tail (equal (pop ,tail) ,v)))
                (null ,tail))
           ,key
           (list ,@vars)))))

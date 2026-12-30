(in-package #:mezzano.gui.music-player)

;;; Window Lifecycle & Entry Points

(defun open-music-font (preferred fallback size)
  (or (ignore-errors (font:open-font preferred size))
      (font:open-font fallback size)))

(defun make-ui (window fifo frame layout pending-path)
  (let* ((fonts (make-fonts
                 :title-xl   (open-music-font "Cantarell-ExtraBold" font:*default-bold-font* 18)
                 :track-hi   (open-music-font "Cantarell-Bold"      font:*default-bold-font* 19)
                 :track-mid  (open-music-font "Cantarell-Regular"   font:*default-font* 15)
                 :track-lo   (open-music-font "Cantarell-Light"     font:*default-font* 12)
                 :spine-bold (open-music-font "Cantarell-Bold"      font:*default-bold-font* 11)
                 :spine      (open-music-font "Cantarell-Regular"   font:*default-font* 11)
                 :body       (open-music-font "Cantarell-Regular"   font:*default-font* 11)
                 :body-bold  (open-music-font "Cantarell-Bold"      font:*default-bold-font* 11)
                 :small      (open-music-font "Cantarell-Regular"   font:*default-font* 9)
                 :small-bold (open-music-font "Cantarell-Bold"      font:*default-bold-font* 9)
                 :mono       (font:open-font font:*default-monospace-font* 10)
                 :mono-bold  (font:open-font font:*default-monospace-bold-font* 10)
                 :numeral    (open-music-font "Cantarell-ExtraBold" font:*default-bold-font* 152)))
         (ui (make-ui-state
              :window window
              :fifo fifo
              :frame frame
              :layout layout
              :fonts fonts
              :saved-full-w (layout-fw layout)
              :saved-full-h (layout-fh layout)
              :levels (make-array 48 :element-type 'single-float :initial-element 0.0f0)
              :peaks (make-array 48 :element-type 'single-float :initial-element 0.0f0)
              :cover-map (make-hash-table :test 'equal)
              :blurred-cover-map (make-hash-table :test 'equal)
              :cover-pending (make-hash-table :test 'equal)
              :cover-lock (sup:make-mutex "Music cover")
              :cover-cvar (sup:make-condition-variable "Music cover")
              :async-lock (sup:make-mutex "Music async")
              :folder-mounted-map (make-hash-table :test 'equal)
              :last-tick-time (now-ticks)
              :dirty t)))
    (clear-ui-caches)
    (ensure-backbuffer ui)
    (setf radio:*radio-wake-fn* (lambda () (wake-ui ui)))
    ;; Start multi-album async cover art worker (NEVER starts projectM eagerly!)
    (setf (ui-cover-worker-thread ui)
          (sup:make-thread (lambda () (cover-worker ui))
                           :name "Music artwork"))
    ;; Auto-scan persistent *library-folders* on first open (no config files on disk!)
    (let ((playlist (music:ensure-playlist)))
      (when (zerop (music:playlist-count playlist))
        (ignore-errors (music:rescan-library playlist)))
      (when pending-path
        (music:playlist-add-files playlist (list pending-path))
        (ignore-errors
          (music:playlist-add-files playlist (list (music:directory-pathname pending-path))))
        (let ((index (music:playlist-find-path playlist pending-path)))
          (when index
            (music:playlist-select playlist index))))
      (when (and (null (music:playlist-current playlist))
                 (plusp (music:playlist-count playlist)))
        (music:playlist-select playlist 0)))
    (music:ensure-spectrum)
    (rebuild-library ui)
    ;; NOTE: projectM visualizer is strictly LAZY-INITIALIZED when the user
    ;; activates VIS mode (V key or VIS button) — zero eager startup warmup!
    (when pending-path
      (let* ((playlist (music:ensure-playlist))
             (index (music:playlist-find-path playlist pending-path)))
        (when index
          (music:playlist-select playlist index)
          (multiple-value-bind (si bi ti) (find-playlist-index-in-library ui index)
            (when si
              (setf (ui-shelf-idx ui) si
                    (ui-book-idx ui) bi
                    (ui-book-open ui) t
                    (ui-open-anim ui) 1.0f0
                    (book-focused-idx (aref (shelf-books (aref (ui-shelves ui) si)) bi)) ti
                    (book-scroll-pos (aref (shelf-books (aref (ui-shelves ui) si)) bi))
                    (float ti 0.0f0))))
          (set-toast ui "Loading track..." :duration 8.0f0)
          (sup:make-thread
           (lambda ()
             (unless (ui-closing ui)
               (handler-case
                   (progn
                     (music:play-playlist-index index)
                     (if (ui-closing ui)
                         (handler-case (music:stop) (error () nil))
                         (progn
                           (sup:with-mutex ((ui-async-lock ui))
                             (setf (ui-async-loaded ui) t))
                           (wake-ui ui))))
                 (error (condition)
                   (sup:with-mutex ((ui-async-lock ui))
                     (setf (ui-async-error ui) (princ-to-string condition)))
                   (wake-ui ui)))))
           :name "Music start track"))))
    ui))

(defun ui-needs-timer-p (ui)
  "Return T if UI has active animation, playback, settling liquid, radio, or expiring toasts; NIL -> 0 Hz sleep!
Background cover art, live ICY metadata, and library rescans wake the event loop directly via WAKE-UI."
  (or (eq (music:playback-state) :playing)
      (and (> (ui-radio-anim ui) 0.01f0) (< (ui-radio-anim ui) 0.99f0))
      (and (ui-radio-mode ui)
           (not (ui-mini-mode ui))
           (not (ui-vis-mode ui)))
      (marquee-active-p ui nil)
      (> (ui-pulse ui) 0.004f0)
      (> (ui-kick ui) 0.005f0)
      (and (ui-liquid-sim ui) (> (liquid-sim-energy (ui-liquid-sim ui)) 0.025f0))
      (ui-springs-active ui)
      (> (ui-page-wash ui) 0.015f0)
      (< (ui-enter ui) 0.998f0)
      (and (ui-vis-mode ui) (or (vis:active-p) (vis:starting-p)))
      (and (ui-message ui) (plusp (ui-message-until ui)))
      (sup:with-mutex ((ui-cover-lock ui))
        (not (null (ui-cover-results ui))))
      (sup:with-mutex ((ui-async-lock ui))
        (or (ui-async-error ui)
            (ui-async-loaded ui)
            (plusp (ui-scan-done-gen ui))))))

(defun ui-timer-interval-ticks (ui)
  "Return exact frame period in internal-time-units, locked 1:1 (60 Hz) or 1:2 (30 Hz) to Mezzano's 60 Hz compositor!"
  (cond
    ((or (ui-mini-mode ui) (ui-folders-mode ui) (ui-vis-mode ui))
     #.(truncate internal-time-units-per-second 30))
    ((or (ui-springs-active ui)
         (and (> (ui-radio-anim ui) 0.01f0) (< (ui-radio-anim ui) 0.99f0))
         (and (>= (ui-open-anim ui) 0.02f0) (<= (ui-open-anim ui) 0.98f0))
         (ui-radio-mode ui)
         (eq (music:playback-state) :playing)
         (and (ui-liquid-sim ui) (> (liquid-sim-energy (ui-liquid-sim ui)) 0.025f0))
         (marquee-active-p ui nil))
     #.(truncate internal-time-units-per-second 60))
    (t #.(truncate internal-time-units-per-second 30))))

(defun player-window (window fifo pending-path)
  (let* ((frame (make-instance 'widgets:frame
                               :framebuffer (comp:window-buffer window)
                               :title "Music" :close-button-p t :resizablep t
                               :damage-function (widgets:default-damage-function window)
                               :set-cursor-function (widgets:default-cursor-function window)))
         (layout (compute-layout frame (comp:window-buffer window)))
         (ui (make-ui window fifo frame layout pending-path)))
    (widgets:draw-frame frame)
    (tick ui)
    (draw-ui ui)
    (unwind-protect
         (sup:with-timer (timer :name "Music")
           (let ((timer-armed-p nil)
                 (next-deadline 0))
             (loop
               (when (and timer-armed-p (sup:timer-expired-p timer))
                 (setf timer-armed-p nil)
                 (tick ui)
                 (draw-ui ui))
               ;; Phase-locked absolute deadline (true 60.0 Hz / 30.0 Hz — zero relative-sleep drift!);
               ;; disarms completely for 0 Hz sleep when idle!
               (cond
                 ((ui-needs-timer-p ui)
                  (unless timer-armed-p
                    (let* ((now (now-ticks))
                           (step (ui-timer-interval-ticks ui)))
                      (setf next-deadline
                            (if (or (zerop next-deadline)
                                    (> (- now next-deadline) (* 2 step)))
                                (+ now step)
                                (+ next-deadline step)))
                      (sup:timer-arm-absolute next-deadline timer)
                      (setf timer-armed-p t)))
                  (sync:wait-for-objects timer fifo))
                 (t
                  (when timer-armed-p
                    (sup:timer-disarm-absolute timer)
                    (setf timer-armed-p nil))
                  (setf next-deadline 0)
                  (sync:wait-for-objects fifo)))
               ;; Drain ALL queued input/compositor events before painting ONCE!
               (let ((got-events nil)
                     (urgent-p nil))
                 (loop
                   (multiple-value-bind (event valid) (sync:mailbox-receive fifo :wait-p nil)
                     (unless valid (return))
                     (setf got-events t)
                     (let ((close nil))
                       (handler-case
                           (typecase event
                             ((or comp:window-close-event comp:quit-event)
                              (setf close t))
                             (comp:window-activation-event
                              (setf (widgets:activep frame) (comp:state event))
                              (widgets:draw-frame frame))
                             (comp:resize-request-event
                              (setf urgent-p t)
                              (handle-resize-request ui event))
                             (comp:resize-event
                              (setf urgent-p t)
                              (handle-resize-complete ui))
                             (comp:key-event
                              (setf urgent-p t)
                              (when (eql :close (handle-key ui event))
                                (setf close t)))
                             (comp:mouse-event
                              (when (not (zerop (comp:mouse-button-change event)))
                                (setf urgent-p t))
                              (handler-case
                                  (widgets:frame-mouse-event frame event)
                                (widgets:close-button-clicked ()
                                  (setf close t)))
                              (unless close
                                (handler-case (handle-mouse ui event)
                                  (error (condition)
                                    (set-toast ui (princ-to-string condition) :error-p t)))))
                             (list
                              (setf urgent-p t)
                              (handle-command ui event))
                             (t nil))
                         (error (condition)
                           (set-toast ui (princ-to-string condition) :error-p t)))
                       (when close
                         (return-from player-window nil)))))
                 ;; Coalesce pure hover motion onto the active 60 Hz timer so moving the mouse never
                 ;; triggers 200+ FPS redraw storms; paint clicks/keys/hover-changes promptly!
                 (when got-events
                   (when (or urgent-p
                             (not timer-armed-p)
                             (and (or (ui-dragging ui) (ui-dirty ui))
                                  (>= (- (now-ticks) (ui-last-anim-draw ui))
                                      #.(truncate internal-time-units-per-second 60))))
                     (when (or (ui-dirty ui) (ui-needs-timer-p ui))
                       (tick ui))
                     (when (ui-dirty ui)
                       (setf (ui-last-anim-draw ui) (now-ticks))
                       (draw-ui ui))))))))
      (setf (ui-closing ui) t
            radio:*radio-wake-fn* nil)
      (sup:with-mutex ((ui-cover-lock ui))
        (setf (ui-cover-worker-stop ui) t)
        (sup:condition-notify (ui-cover-cvar ui) t)))))

(defun spawn (&optional path)
  (let ((fifo (and *thread* (bt:thread-alive-p *thread*) *player-fifo*)))
    (sup:with-mutex (*spawn-lock*)
      (cond
        ((and *thread* (bt:thread-alive-p *thread*))
         (if fifo
             (when path
               (sync:mailbox-send (list :play path) fifo :wait-p nil))
             (when path (setf *pending-path* path))))
        (t
         (setf *pending-path* path)
         (setf *thread*
               (sup:make-thread
                (lambda ()
                  (unwind-protect
                       (let ((fifo (sup:make-fifo 64))
                             (pending *pending-path*))
                         (setf *player-fifo* fifo
                               *pending-path* nil)
                         (multiple-value-bind (sw sh)
                             (handler-case (comp::screen-dimensions)
                               (error () (values (px 1024) (px 768))))
                           (unless (and (integerp sw) (plusp sw) (integerp sh) (plusp sh))
                             (setf sw (px 1024) sh (px 768)))
                           (let* ((init-w (clamp (px 760) (px 460) (max (px 460) (- sw (px 80)))))
                                  (init-h (clamp (min (px 520) (round (* sh 0.72f0)))
                                                 (px 380) (max (px 380) (- sh (px 80))))))
                             (comp:with-window (window fifo init-w init-h :kind :music)
                               (player-window window fifo pending)))))
                    (handler-case (vis:stop) (error () nil))
                    (handler-case (music:stop) (error () nil))
                    (setf *player-fifo* nil
                          *thread* nil)))
                :name "Music"))))))
  *thread*)

(pushnew '(:audio "flac" "mod" "xm" "s3m" "it" "mp3") mezzano.gui.filer::*type-registry* :test #'equal)
(let ((icon '("LOCAL:>Icons>Music.png" "Music" "(mezzano.gui.music-player:spawn)")))
  ;; Keep Music next to Filer, ahead of the release image's :NEXT-COLUMN
  ;; markers. Older REGISTER-APP versions assume every entry is a list.
  (let ((mezzano.gui.desktop::*icons* nil))
    (mezzano.gui.apps:register-app (second icon) (first icon) (third icon) :kind :music))
  (let* ((icons (remove "Music" mezzano.gui.desktop::*icons*
                        :key (lambda (item) (and (consp item) (second item))) :test #'equal))
         (at (position "Filer" icons :key (lambda (item) (and (consp item) (second item))) :test #'equal))
         (end (if at (1+ at) 0)))
    (setf mezzano.gui.desktop::*icons* (append (subseq icons 0 end) (list icon) (nthcdr end icons)))))

(in-package #:mezzano.music)
(defun music (&optional file)
  (mezzano.gui.music-player:spawn file))

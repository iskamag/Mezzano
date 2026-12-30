(in-package #:mezzano.gui.music-player)

(defun marquee-active-p (ui playing-p)
  (and (not (ui-radio-mode ui))
       (< (ui-radio-anim ui) 0.05f0)
       (not (ui-folders-mode ui))
       (not (ui-mini-mode ui))
       (not (ui-vis-mode ui))
       (< (ui-open-anim ui) 0.05f0)
       (not (eql (ui-hover-kind ui) :jump-playing))
       (or playing-p (music:radio-active-p) (playing-item ui))))

(defun step-chamber-weights (ui dt)
  "Only the opened shelf has springs. Keep selection damping until both
the outgoing and incoming books settle, even through the hover range."
  (declare (type single-float dt))
  (let ((shelf (current-shelf ui))
        (moved nil))
    (when (and shelf (ui-book-open ui))
      (let* ((books (shelf-books shelf))
             (hover (and (eq (ui-hover-kind ui) :sibling-spine)
                         (ui-hover-book ui))))
        (dotimes (i (length books))
          (let* ((book (aref books i))
                 (active (= i (ui-book-idx ui)))
                 (target (cond (active +open-weight+)
                               ((eql i hover) (+ +spine-weight+ 0.11f0))
                               (t +spine-weight+)))
                 (weight (book-weight book))
                 (velocity (book-weight-vel book)))
            (declare (type single-float target weight velocity))
            (unless (and (= weight target) (zerop velocity))
              ;; Selection omega 26, zeta .98. Hover omega 26.5, zeta .40.
              (let* ((selecting (or active (book-selecting-p book) (> weight 0.42f0)))
                     (acc (- (* (if selecting 676.0f0 702.25f0) (- target weight))
                             (* (if selecting 50.96f0 21.20f0) velocity)))
                     (v (+ velocity (* acc dt)))
                     (x (max 0.05f0 (+ weight (* v dt)))))
                (declare (type single-float acc v x))
                (setf moved t)
                (if (or (= (length books) 1)
                        (and (< (abs (- target x)) 0.003f0) (< (abs v) 0.015f0)))
                    (setf (book-weight book) target
                          (book-weight-vel book) 0.0f0
                          (book-selecting-p book) nil)
                    (setf (book-weight book) x
                          (book-weight-vel book) v
                          (book-selecting-p book) selecting))))))))
    moved))

(defun step-overview-lift (ui alpha)
  "A monotonic pickup independent of spine widths and hit rectangles."
  (declare (type single-float alpha))
  (let ((shelves (ui-shelves ui))
        (hover (eq (ui-hover-kind ui) :book))
        (moved nil))
    (dotimes (si (length shelves) moved)
      (let ((books (shelf-books (aref shelves si))))
        (dotimes (bi (length books))
          (let* ((book (aref books bi))
                 (target (cond ((and hover (= si (ui-hover-shelf ui)) (= bi (ui-hover-book ui))) 1.0f0)
                               ((and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))) 0.32f0)
                               (t 0.0f0)))
                 (lift (book-hover-lift book)))
            (declare (type single-float target lift))
            (unless (= lift target)
              (incf lift (* (- target lift) alpha))
              (setf (book-hover-lift book) (if (< (abs (- target lift)) 0.008f0) target lift)
                    moved t))))))))

(defun step-springs (ui dt playing-p)
  "Advance damped UI springs and 1D shallow-water liquid simulation on a fixed 60 Hz clock.
Strictly decouples animation speed from input/mouse event rate (zero mouse-movement speedup!).
Returns (values any-moved shell-moved)."
  (declare (type single-float dt))
  (incf (ui-anim-t ui) dt)
  (incf (ui-spring-accum ui) dt)
  (let* ((step-dt #.(/ 1.0f0 60.0f0))
         (steps 0)
         (moved nil)
         (shell-moved nil)
         (cur-si (ui-shelf-idx ui))
         (viewing-playing-p (and (ui-book-open ui)
                                 (= cur-si (ui-play-shelf ui))
                                 (= (ui-book-idx ui) (ui-play-book ui))))
         (b-env (ui-bass-env ui))
         (b-flux (ui-bass-flux ui))
         (m-flux (ui-mid-flux ui)))
    (declare (type single-float step-dt b-env b-flux m-flux)
             (type fixnum steps cur-si))
    ;; Bound the work after a delayed frame. Consume each audio onset once.
    (loop while (and (>= (ui-spring-accum ui) step-dt) (< steps 3)) do
      (decf (ui-spring-accum ui) step-dt)
      (incf steps))
    (when (> (ui-spring-accum ui) (* 2.0f0 step-dt))
      (setf (ui-spring-accum ui) 0.0f0))
    (let ((hot-liq (or (ui-hover-liquid ui) (eql (ui-dragging ui) :liquid))))
      (loop for step-i fixnum from 0 below steps do
        (when (ui-liquid-sim ui)
          (step-liquid-sim (ui-liquid-sim ui)
                           (and playing-p viewing-playing-p)
                           b-env
                           (if (zerop step-i) b-flux 0.0f0)
                           (if (zerop step-i) m-flux 0.0f0)
                           (if hot-liq 0.15f0 1.0f0)))
        ;; Bookcase Overview <-> Opened Chamber: stiff, critically-damped (selecting album = zero wobble!)
        (let* ((target (if (ui-book-open ui) 1.0f0 0.0f0))
               (diff (- target (ui-open-anim ui))))
          (declare (type single-float target diff))
          (when (or (> (abs diff) 0.002f0) (> (abs (ui-open-vel ui)) 0.002f0))
            (let* ((acc (- (* 576.0f0 diff) (* 47.04f0 (ui-open-vel ui)))) ; w=24, zeta=0.98
                   (nv (+ (ui-open-vel ui) (* acc step-dt)))
                   (nx (clamp (+ (ui-open-anim ui) (* nv step-dt)) 0.0f0 1.0f0)))
              (declare (type single-float acc nv nx))
              (if (and (< (abs (- target nx)) 0.004f0) (< (abs nv) 0.015f0))
                  (setf (ui-open-anim ui) target (ui-open-vel ui) 0.0f0)
                  (setf (ui-open-anim ui) nx (ui-open-vel ui) nv))
              (setf moved t shell-moved t))))
        (when (step-chamber-weights ui step-dt)
          (setf moved t shell-moved t))))
    (when (plusp steps)
      (setf (ui-bass-flux ui) 0.0f0
            (ui-mid-flux ui) 0.0f0))
    ;; 2. True continuous-DT UI springs, Iris wipe & marquee (zero 0/1/2 step aliasing!)
    (let* ((cdt (clamp dt 0.002f0 0.045f0))
           (s (* cdt 60.0f0))
           (a16 (- 1.0f0 (expt 0.84f0 s)))
           (a24 (- 1.0f0 (expt 0.76f0 s)))
           (a26 (- 1.0f0 (expt 0.74f0 s)))
           (d86 (expt 0.86f0 s))
           (d84 (- 1.0f0 a16)))
      (declare (type single-float cdt s a16 a24 a26 d86 d84))
      ;; Enter slide-in & directional page wash
      (when (< (ui-enter ui) 0.998f0)
        (incf (ui-enter ui) (* (- 1.0f0 (ui-enter ui)) a16))
        (when (> (ui-enter ui) 0.996f0) (setf (ui-enter ui) 1.0f0))
        (setf moved t))
      (when (> (ui-page-wash ui) 0.015f0)
        (setf (ui-page-wash ui) (* (ui-page-wash ui) d86))
        (when (<= (ui-page-wash ui) 0.015f0) (setf (ui-page-wash ui) 0.0f0))
        (setf moved t))
      ;; Shelf scroll spring
      (let ((sdiff (- (ui-shelf-scroll-target ui) (ui-shelf-scroll ui))))
        (declare (type single-float sdiff))
        (when (> (abs sdiff) 0.5f0)
          (incf (ui-shelf-scroll ui) (* sdiff a26))
          (when (< (abs (- (ui-shelf-scroll-target ui) (ui-shelf-scroll ui))) 0.5f0)
            (setf (ui-shelf-scroll ui) (ui-shelf-scroll-target ui)))
          (setf moved t shell-moved t)))
      (when (and (not (ui-book-open ui))
                 (step-overview-lift ui (- 1.0f0 (expt 0.72f0 s))))
        (setf moved t shell-moved t))
      ;; Only the open book can be scrolling.
      (let ((bk (current-book ui)))
        (when bk
          (let* ((target (float (book-focused-idx bk) 0.0f0))
                 (delta (- target (book-scroll-pos bk))))
            (unless (zerop delta)
              (incf (book-scroll-pos bk) (* a26 delta))
              (when (< (abs (- target (book-scroll-pos bk))) 0.006f0)
                (setf (book-scroll-pos bk) target))
              (setf moved t)))))
      ;; Reactive kick decay
      (when (> (ui-kick ui) 0.005f0)
        (setf (ui-kick ui) (* (ui-kick ui) d84))
        (when (<= (ui-kick ui) 0.005f0) (setf (ui-kick ui) 0.0f0)))
      ;; Smooth 2-tone soft-pink morpher
      (let* ((m-target (if (ui-square-mode ui) 1.0f0 0.0f0))
             (mdiff (- m-target (ui-morph-anim ui))))
        (declare (type single-float m-target mdiff))
        (when (> (abs mdiff) 0.008f0)
          (incf (ui-morph-anim ui) (* mdiff a24))
          (when (< (abs (- m-target (ui-morph-anim ui))) 0.008f0)
            (setf (ui-morph-anim ui) m-target))
          (setf moved t shell-moved t)))
      ;; Smooth Astrolabe Iris Aperture transition (Library <-> Radio, ~270ms continuous!)
      (let* ((r-target (if (ui-radio-mode ui) 1.0f0 0.0f0))
             (r-cur (ui-radio-anim ui))
             (rdiff (- r-target r-cur)))
        (declare (type single-float r-target r-cur rdiff))
        (when (> (abs rdiff) 0.004f0)
          (let* ((step-r (* (if (> rdiff 0.0f0) 0.062f0 -0.068f0) s))
                 (next-r (clamp (+ r-cur step-r) 0.0f0 1.0f0)))
            (if (or (and (= r-target 1.0f0) (>= next-r 0.996f0))
                    (and (= r-target 0.0f0) (<= next-r 0.004f0)))
                (setf (ui-radio-anim ui) r-target)
                (setf (ui-radio-anim ui) next-r)))
          (setf moved t)))
      ;; Smooth top-edge Astrolabe Radio Crest hover swell
      (let* ((c-target (if (eql (ui-hover-kind ui) :open-radio) 1.0f0 0.0f0))
             (cdiff (- c-target (ui-crest-hover ui))))
        (declare (type single-float c-target cdiff))
        (when (> (abs cdiff) 0.01f0)
          (incf (ui-crest-hover ui) (* cdiff a24))
          (when (< (abs (- c-target (ui-crest-hover ui))) 0.01f0)
            (setf (ui-crest-hover ui) c-target))
          (setf moved t shell-moved t)))
      (when (marquee-active-p ui playing-p)
        (incf (ui-marquee-offset ui) (* 36.0f0 cdt))))
    (values moved shell-moved)))

(defun update-smooth-fraction (ui dt playing-p now)
  "Maintain a butter-smooth subpixel playback fraction by dead-reckoning between
Harmony's 10..40ms chunk updates and low-pass filtering out chunk arrival jitter."
  (declare (type single-float dt))
  (let ((scrubbing (member (ui-dragging ui) '(:liquid :vis-seek :mini-seek))))
    (cond
      (scrubbing
       (setf (ui-smooth-frac ui) (clamp (or (ui-seek-preview ui) 0.0f0) 0.0f0 1.0f0)))
      (t
       (multiple-value-bind (pos-frames total-frames rate) (music:playback-position)
         (let ((voice music:*voice*))
           (cond
             ((and voice (numberp total-frames) (plusp total-frames) (numberp rate) (plusp rate))
              (let* ((total-sec (/ (float total-frames 0.0f0) (float rate 0.0f0)))
                     (raw-sec (/ (float pos-frames 0.0f0) (float rate 0.0f0)))
                     (raw-frac (clamp (/ raw-sec (max 0.001f0 total-sec)) 0.0f0 1.0f0))
                     (voice-changed (not (eq voice (ui-anchor-voice ui))))
                     (jumped (or (< pos-frames (ui-anchor-pos ui))
                                 (> (abs (- pos-frames (ui-anchor-pos ui))) rate))))
                (cond
                  ((or voice-changed jumped (< (ui-anchor-pos ui) 0))
                   (when voice-changed
                     (reset-liquid-sim (ui-liquid-sim ui)))
                   (setf (ui-anchor-voice ui) voice
                         (ui-anchor-pos ui) pos-frames
                         (ui-anchor-ticks ui) now
                         (ui-smooth-frac ui) raw-frac))
                  (t
                   (when (/= pos-frames (ui-anchor-pos ui))
                     (setf (ui-anchor-pos ui) pos-frames
                           (ui-anchor-ticks ui) now))
                   (let* ((elapsed (if playing-p
                                       (clamp (/ (float (- now (ui-anchor-ticks ui)) 0.0f0)
                                                 #.(float internal-time-units-per-second 0.0f0))
                                              0.0f0 0.12f0)
                                       0.0f0))
                          (est-sec (+ (/ (float (ui-anchor-pos ui) 0.0f0) (float rate 0.0f0))
                                      elapsed))
                          (target-frac (clamp (/ est-sec (max 0.001f0 total-sec)) 0.0f0 1.0f0))
                          (cur (ui-smooth-frac ui))
                          (diff (- target-frac cur)))
                     (if (> (abs diff) 0.03f0)
                         (setf (ui-smooth-frac ui) target-frac)
                         (let ((slew (clamp (* dt 10.0f0) 0.02f0 0.35f0)))
                           ;; Never slide backwards during normal forward playback!
                           (if (and playing-p (< diff 0.0f0) (> diff -0.015f0))
                               cur
                               (setf (ui-smooth-frac ui)
                                     (clamp (+ cur (* diff slew)) 0.0f0 1.0f0))))))))))
             (t
              (setf (ui-anchor-voice ui) nil
                    (ui-anchor-pos ui) -1
                    (ui-anchor-ticks ui) now
                    (ui-smooth-frac ui) 0.0f0)))))))))

(defun tick (ui)
  (let* ((now (now-ticks))
         (prev (ui-last-tick-time ui))
         (dt (if (plusp prev)
                 (clamp (/ (float (- now prev) 0.0f0)
                           #.(float internal-time-units-per-second 0.0f0))
                        0.0f0 0.05f0)
                 #.(/ 1.0f0 60.0f0))))
    (setf (ui-last-tick-time ui) now)
    ;; Advance playback automatically when a track finishes
    (handler-case (music:service-playback)
      (error (condition)
        (set-toast ui (princ-to-string condition) :duration 4.5f0 :error-p t)))
    ;; Collect async playback startup & background library scan results
    (let ((async-err nil)
          (async-ok nil)
          (scan-finished nil)
          (scan-count 0)
          (scan-msg nil))
      (sup:with-mutex ((ui-async-lock ui))
        (when (ui-async-error ui)
          (setf async-err (ui-async-error ui)
                (ui-async-error ui) nil))
        (when (ui-async-loaded ui)
          (setf async-ok t
                (ui-async-loaded ui) nil))
        (when (plusp (ui-scan-done-gen ui))
          (setf scan-finished t
                scan-count (ui-scan-done-count ui)
                scan-msg (ui-scan-done-msg ui)
                (ui-scan-done-gen ui) 0
                (ui-scan-done-msg ui) nil)))
      (when scan-finished
        (refresh-folder-mounted-cache ui)
        (setf (ui-static-key ui) nil
              (ui-chamber-base-key ui) nil)
        (rebuild-library ui)
        (cond
          (scan-msg
           (set-toast ui (format nil "~A (~D track~:P)" scan-msg scan-count)))
          ((plusp scan-count)
           (set-toast ui (format nil "Library: ~D track~:P across ~D folder~:P"
                                 scan-count (length music:*library-folders*))))
          (t
           (set-toast ui "No audio tracks found — add a drive or folder"))))
      (cond
        (async-err
         (set-toast ui async-err :duration 4.5f0 :error-p t))
        (async-ok
         (clear-toast ui)
         (sync-playing-location ui)
         (setf (ui-dirty ui) t))))
    ;; Auto-expire status toast
    (when (and (ui-message ui) (plusp (ui-message-until ui))
               (>= now (ui-message-until ui)))
      (clear-toast ui))
    ;; Drain newly decoded album covers from worker thread
    (drain-cover-results ui)
    ;; Zero-cons check if playlist or library organization changed externally
    (let* ((playlist (music:ensure-playlist))
           (gen (library-generation-id playlist)))
      (unless (eql gen (ui-library-gen ui))
        (rebuild-library ui)))
    ;; Sync playing location whenever music:*playing-index* changes (e.g. auto-advance)
    (unless (eql music:*playing-index* (ui-last-playing-index ui))
      (setf (ui-last-playing-index ui) music:*playing-index*
            (ui-chamber-base-key ui) nil)
      (sync-playing-location ui)
      ;; If auto-advanced within the currently open book, follow smoothly
      (when (and (ui-book-open ui)
                 (= (ui-shelf-idx ui) (ui-play-shelf ui))
                 (= (ui-book-idx ui) (ui-play-book ui))
                 (>= (ui-play-tr ui) 0))
        (let ((bk (current-book ui)))
          (when (and bk (/= (book-focused-idx bk) (ui-play-tr ui)))
            (setf (ui-page-dir ui) (if (> (ui-play-tr ui) (book-focused-idx bk)) 1 -1)
                  (book-focused-idx bk) (ui-play-tr ui)
                  (ui-page-wash ui) 0.95f0
                  (ui-kick ui) 0.9f0))))
      (setf (ui-dirty ui) t))
    ;; Real live spectrum snapshot (lazy UI 1024-pt FFT) + low-frequency bass/mid flux
    (let* ((state (music:playback-state))
           (playing-p (eq state :playing))
           (levels (ui-levels ui)))
      (multiple-value-bind (raw-pulse raw-bass-env raw-bass-flux raw-mid-flux)
          (music:copy-spectrum-levels levels (ui-peaks ui))
        (let ((pulse (or raw-pulse 0.0f0))
              (b-env (or raw-bass-env 0.0f0))
              (b-flux (or raw-bass-flux 0.0f0))
              (m-flux (or raw-mid-flux 0.0f0)))
          (setf (ui-pulse ui) pulse
                (ui-bass-env ui) b-env)
          (when (> b-flux (ui-bass-flux ui)) (setf (ui-bass-flux ui) b-flux))
          (when (> m-flux (ui-mid-flux ui)) (setf (ui-mid-flux ui) m-flux))
          (when (and (not playing-p) (> pulse 0.0f0))
            (music:decay-spectrum-levels))
          (when playing-p
            (let ((drive (min 1.0f0 (+ (* b-env 0.72f0) (* b-flux 2.4f0)))))
              (when (> drive (ui-kick ui))
                (setf (ui-kick ui) drive))))
          (unless (eql state (ui-last-state ui))
            (setf (ui-last-state ui) state
                  (ui-static-key ui) nil
                  (ui-trans-key ui) nil
                  (ui-chamber-base-key ui) nil
                  (ui-dirty ui) t))
          ;; Keep silky subpixel playback fraction dead-reckoned & jitter-free!
          (update-smooth-fraction ui dt playing-p now)
          ;; Step fixed-60Hz springs & 1D liquid wave (track scroll never invalidates shell!)
          (multiple-value-bind (moved shell-moved) (step-springs ui dt playing-p)
            (setf (ui-springs-active ui) moved
                  (ui-shell-springs-active ui) shell-moved)
            (when moved
              (setf (ui-dirty ui) t)))
          ;; Mark dirty on every paced tick when audio/liquid/marquee are live (exact 60Hz / 30Hz cadence!).
          (let ((liq-alive (and (ui-liquid-sim ui)
                                (> (liquid-sim-energy (ui-liquid-sim ui)) 0.025f0)))
                (marquee-alive (marquee-active-p ui playing-p)))
            (when (and (not (ui-folders-mode ui))
                       (not (ui-vis-mode ui))
                       (or playing-p (> pulse 0.002f0) liq-alive marquee-alive))
              (setf (ui-last-anim-draw ui) now
                    (ui-dirty ui) t)))))
      ;; Sync live radio updates (ICY StreamTitle, directory refresh, status)
      (when (/= radio:*radio-generation* (ui-radio-last-gen ui))
        (setf (ui-radio-last-gen ui) radio:*radio-generation*
              (ui-static-key ui) nil
              (ui-dirty ui) t))
      ;; Advance Astrolabe Radio animations + Dual-Layer FFT visualizer ONLY when visible (never while Mini/VIS!)
      (when (and (or (ui-radio-mode ui) (> (ui-radio-anim ui) 0.01f0))
                 (not (ui-mini-mode ui))
                 (not (ui-vis-mode ui)))
        (when (tick-astrolabe-radio ui dt playing-p)
          (setf (ui-dirty ui) t)))
      ;; Visualizer frame & preset refresh
      (when (ui-vis-mode ui)
        (let* ((vis-state (cond ((vis:active-p) :active)
                                ((vis:starting-p) :starting)
                                (t :unavailable)))
               (vis-err (vis:error-message)))
          (when (or (not (eq vis-state (ui-vis-last-state ui)))
                    (not (equal vis-err (ui-vis-last-error ui))))
            (setf (ui-vis-last-state ui) vis-state
                  (ui-vis-last-error ui) vis-err
                  (ui-dirty ui) t))
          (case vis-state
            (:active
             (let ((serial (vis:frame-serial)))
               (unless (eql serial (ui-vis-serial ui))
                 (setf (ui-vis-serial ui) serial
                       (ui-dirty ui) t)))
             (when (>= now (ui-vis-preset-next-poll ui))
               (refresh-vis-preset-info ui)))
            (:starting
             (setf (ui-dirty ui) t))))))))

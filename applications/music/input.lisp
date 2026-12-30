(in-package #:mezzano.gui.music-player)

;;; Input Handling (Mouse, Wheel, Drag Scrubbing, Keyboard, Filer Commands)

(defun find-hit-at (ui lx ly)
  "Find topmost hit-rect containing content-local coordinates (LX,LY)."
  (dolist (hit (ui-hits ui))
    (when (inside-hit-p lx ly hit)
      (return hit))))

(defun apply-liquid-scrub (ui ly)
  (let ((lr (ui-liquid-rail-hit ui)))
    (when lr
      (let* ((span (max 1 (- (hit-rect-max-y lr) (hit-rect-min-y lr))))
             (frac (clamp (- 1.0f0 (/ (float (- ly (hit-rect-min-y lr)) 0.0f0)
                                      (float span 0.0f0)))
                          0.0f0 1.0f0)))
        (setf (ui-seek-preview ui) frac
              (ui-dirty ui) t)))))

(defun apply-song-rail-scrub (ui hit ly)
  (let ((bk (current-book ui)))
    (when (and bk hit (> (length (book-items bk)) 1))
      (let* ((n (length (book-items bk)))
             (span (max 1 (- (hit-rect-max-y hit) (hit-rect-min-y hit))))
             (frac (clamp (/ (float (- ly (hit-rect-min-y hit)) 0.0f0)
                             (float span 0.0f0))
                          0.0f0 1.0f0))
             (idx (clamp (round (* frac (float (1- n) 0.0f0))) 0 (1- n))))
        (unless (= idx (book-focused-idx bk))
          (setf (book-focused-idx bk) idx
                (ui-dirty ui) t)
          (music:play-tactile-tick 12.0f0))))))

(defun apply-horiz-scrub (ui hit lx)
  (when (and hit (plusp (hit-rect-w hit)))
    (let ((frac (clamp (/ (float (- lx (hit-rect-x hit)) 0.0f0)
                          (float (hit-rect-w hit) 0.0f0))
                       0.0f0 1.0f0)))
      (setf (ui-seek-preview ui) frac
            (ui-dirty ui) t))))

(defun update-hover (ui lx ly)
  (let* ((old-kind (ui-hover-kind ui))
         (old-data (ui-hover-data ui))
         (old-sh (ui-hover-shelf ui))
         (old-bk (ui-hover-book ui))
         (old-row (ui-hover-row ui))
         (old-liq (ui-hover-liquid ui))
         (hit (find-hit-at ui lx ly)))
    (setf (ui-hover-kind ui) (and hit (hit-rect-kind hit))
          (ui-hover-data ui) (and hit (hit-rect-data hit))
          (ui-hover-shelf ui) -1
          (ui-hover-book ui) -1
          (ui-hover-row ui) -1
          (ui-hover-liquid ui) nil)
    (when hit
      (case (hit-rect-kind hit)
        (:book
         (setf (ui-hover-shelf ui) (car (hit-rect-data hit))
               (ui-hover-book ui) (cdr (hit-rect-data hit))))
        (:sibling-spine
         (setf (ui-hover-shelf ui) (ui-shelf-idx ui)
               (ui-hover-book ui) (hit-rect-data hit)))
        (:row
         (setf (ui-hover-row ui) (hit-rect-data hit)))
        ((:liquid-rail :liquid-line)
         (setf (ui-hover-liquid ui) t))))
    (unless (and (eql old-kind (ui-hover-kind ui))
                 (equal old-data (ui-hover-data ui))
                 (= old-sh (ui-hover-shelf ui))
                 (= old-bk (ui-hover-book ui))
                 (= old-row (ui-hover-row ui))
                 (eql old-liq (ui-hover-liquid ui)))
      (setf (ui-dirty ui) t))))

(defun action-cycle-repeat (ui)
  (let ((playlist (music:ensure-playlist)))
    (music:playlist-cycle-repeat playlist)
    (when music:*voice*
      (ignore-errors
        (setf (harmony:repeat music:*voice*)
              (eql (music:playlist-repeat playlist) :one))))
    (set-toast ui (ecase (music:playlist-repeat playlist)
                    (:none "Repeat: Off")
                    (:all "Repeat: All")
                    (:one "Repeat: One")))))

(defun action-toggle-shuffle (ui)
  (let ((playlist (music:ensure-playlist)))
    (setf (music:playlist-shuffle playlist)
          (not (music:playlist-shuffle playlist)))
    (when (music:playlist-shuffle playlist)
      (music:playlist-rebuild-order playlist :keep-current t))
    (set-toast ui (if (music:playlist-shuffle playlist) "Shuffle: On" "Shuffle: Off"))))

(defun browse-parent (ui)
  (let* ((dir (ui-browse-dir ui))
         (segs (and dir (pathname-directory dir))))
    (when (and segs (> (length segs) 1))
      (refresh-folder-browser
       ui (make-pathname :directory (butlast segs) :name nil :type nil :defaults dir)))))

(defun jump-to-playing (ui)
  (cond
    ((music:radio-active-p)
     (open-radio-mode ui)
     (radio-open-focus-on-active ui))
    ((and (>= (ui-play-shelf ui) 0) (>= (ui-play-book ui) 0))
     (open-book-from-shelf ui (ui-play-shelf ui) (ui-play-book ui)))
    ((plusp (length (ui-shelves ui)))
     (open-book-from-shelf ui (ui-shelf-idx ui) (ui-book-idx ui)))))

(defun move-overview-selection (ui ds db)
  (let ((shelves (ui-shelves ui)))
    (when (plusp (length shelves))
      (let* ((si (clamp (+ (ui-shelf-idx ui) ds) 0 (1- (length shelves))))
             (books (shelf-books (aref shelves si)))
             (bi (clamp (+ (ui-book-idx ui) db) 0 (max 0 (1- (length books))))))
        (setf (ui-shelf-idx ui) si
              (ui-book-idx ui) bi
              (ui-hover-shelf ui) si
              (ui-hover-book ui) bi
              (ui-hover-kind ui) :book
              (ui-hover-data ui) (cons si bi)
              (ui-dirty ui) t)))))

(defun activate-hit (ui hit)
  (when hit
    (case (hit-rect-kind hit)
      (:top-btn
       (case (hit-rect-data hit)
         (:view
          (cond ((ui-folders-mode ui) (close-folders-panel ui))
                ((ui-book-open ui) (close-to-bookcase ui))
                ((plusp (length (ui-shelves ui)))
                 (open-book-from-shelf ui (ui-shelf-idx ui) (ui-book-idx ui)))))
         (:ov-mode
          (close-folders-panel ui)
          (setf (ui-square-mode ui) (not (ui-square-mode ui))
                (ui-dirty ui) t)
          (when (ui-book-open ui)
            (close-to-bookcase ui)))
         (:group-by (action-cycle-group-by ui))
         (:sort-by (action-cycle-sort-by ui))
         (:folders (action-toggle-folders ui))
         (:scan (action-scan-folder ui))
         (:open (action-open-filer ui))
         (:mini (action-toggle-mini ui))
         (:vis (action-toggle-visualizer ui))
         (:repeat (action-cycle-repeat ui))
         (:shuffle (action-toggle-shuffle ui))))
      (:pin-book (action-toggle-pin-book ui))
      (:folders-rescan (action-rescan-library ui))
      (:folder-remove (action-remove-library-folder ui (hit-rect-data hit)))
      (:drives-refresh (refresh-folder-browser ui))
      (:browse-host
       (refresh-folder-browser ui (music:host-root-pathname (hit-rect-data hit))))
      (:browse-up (browse-parent ui))
      (:browse-enter (refresh-folder-browser ui (hit-rect-data hit)))
      ((:browse-add-cur :browse-add-sub) (action-add-library-folder ui (hit-rect-data hit)))
      (:jump-playing (jump-to-playing ui))
      (:open-radio
       (open-radio-mode ui))
      (:wedge
       (cond
         ((ui-radio-mode ui)
          (radio-wedge-action ui))
         ((ui-folders-mode ui)
          (close-folders-panel ui))
         ((ui-book-open ui)
          (close-to-bookcase ui))
         (t (jump-to-playing ui))))
      (:book
       (open-book-from-shelf ui (car (hit-rect-data hit)) (cdr (hit-rect-data hit))))
      (:back
       (close-to-bookcase ui))
      (:sibling-spine
       (switch-book-on-shelf ui (hit-rect-data hit)))
      (:play
       (action-play-pause ui))
      (:row
       (play-book-item ui (ui-shelf-idx ui) (ui-book-idx ui) (hit-rect-data hit)))
      (:vis-btn
       (case (hit-rect-data hit)
         (:exit (action-toggle-visualizer ui))
         (:prev (action-vis-prev-preset ui))
         (:next (action-vis-next-preset ui))
         (:rand (action-vis-random-preset ui))))
      (:mini-btn
       (case (hit-rect-data hit)
         (:full (action-toggle-mini ui))
         (:vis (action-toggle-visualizer ui))
         (:prev (action-prev-track ui))
         (:next (action-next-track ui))
         (:alb-prev (action-cycle-album ui -1))
         (:alb-next (action-cycle-album ui 1))))
      (otherwise
       (when (ui-radio-mode ui)
         (activate-radio-hit ui hit))))))

(defun handle-mouse (ui event)
  (let* ((layout (ui-layout ui))
         (x (comp:mouse-x-position event))
         (y (comp:mouse-y-position event))
         (lx (- x (layout-cx layout)))
         (ly (- y (layout-cy layout)))
         (in-content (and (<= 0 lx) (< lx (layout-cw layout))
                          (<= 0 ly) (< ly (layout-ch layout))))
         (state (comp:mouse-button-state event))
         (change (comp:mouse-button-change event))
         (down (and (logbitp 0 change) (logbitp 0 state)))
         (up (and (logbitp 0 change) (not (logbitp 0 state))))
         ;; Mezzano PS/2 Intellimouse maps +dz (wheel down) to bit 3 and -dz (wheel up) to bit 4.
         (wheel-down (and (logbitp 3 change) (logbitp 3 state)))
         (wheel-up (and (logbitp 4 change) (logbitp 4 state))))
    ;; Delegate mouse events cleanly to Astrolabe Radio when in Radio Mode (preserving MINI/VIS/Wedge!)
    (when (and (ui-radio-mode ui)
               (not (ui-mini-mode ui))
               (not (ui-vis-mode ui)))
      (when (handle-radio-mouse ui lx ly in-content down up wheel-up wheel-down)
        (return-from handle-mouse nil)))
    (cond
      ((or wheel-up wheel-down)
       (let ((delta (if wheel-up -1 1)))
         (cond
           ((ui-vis-mode ui)
            (if (minusp delta)
                (action-vis-prev-preset ui)
                (action-vis-next-preset ui)))
           ((ui-mini-mode ui)
            (if (minusp delta)
                (action-prev-track ui)
                (action-next-track ui)))
           ((ui-folders-mode ui)
            (if (< lx (truncate (layout-cw layout) 2))
                (setf (ui-folders-scroll ui) (max 0 (+ (ui-folders-scroll ui) delta)))
                (setf (ui-browse-scroll ui) (max 0 (+ (ui-browse-scroll ui) delta))))
            (setf (ui-dirty ui) t))
           ((ui-book-open ui)
            (step-book-track ui delta))
           (t
            (if (and (minusp delta) (<= (ui-shelf-scroll-target ui) 0.5f0) (< ly (px 64)))
                (open-radio-mode ui)
                (setf (ui-shelf-scroll-target ui)
                      (max 0.0f0 (+ (ui-shelf-scroll-target ui) (float (* delta (px 48)) 0.0f0)))
                      (ui-dirty ui) t))))))
      (down
       (when (and in-content
                  (>= x (+ (layout-cx layout) 2))
                  (< x (- (layout-fw layout) 2))
                  (< y (- (layout-fh layout) 2)))
         (let ((hit (find-hit-at ui lx ly)))
           (setf (ui-press-hit ui) hit
                 (ui-dragging ui) nil
                 (ui-seek-preview ui) nil)
           (cond
             ((and hit (member (hit-rect-kind hit) '(:liquid-rail :liquid-line)))
              (setf (ui-dragging ui) :liquid)
              (apply-liquid-scrub ui ly))
             ((and hit (eql (hit-rect-kind hit) :song-rail))
              (setf (ui-dragging ui) :song-rail)
              (apply-song-rail-scrub ui hit ly))
             ((and hit (eql (hit-rect-kind hit) :vis-seek))
              (setf (ui-dragging ui) :vis-seek)
              (apply-horiz-scrub ui hit lx))
             ((and hit (eql (hit-rect-kind hit) :mini-seek))
              (setf (ui-dragging ui) :mini-seek)
              (apply-horiz-scrub ui hit lx))
             ((and (ui-vis-mode ui) (null hit))
              (action-play-pause ui))))))
      (up
       (let ((drag (ui-dragging ui))
             (press (ui-press-hit ui))
             (hit (and in-content (find-hit-at ui lx ly))))
         (cond
           ((eql drag :song-rail)
            (setf (ui-dragging ui) nil
                  (ui-dirty ui) t)
            (if in-content
                (update-hover ui lx ly)
                (setf (ui-hover-kind ui) nil
                      (ui-hover-data ui) nil)))
           ((member drag '(:liquid :vis-seek :mini-seek))
            (let ((frac (ui-seek-preview ui)))
              (setf (ui-dragging ui) nil
                    (ui-seek-preview ui) nil
                    (ui-dirty ui) t)
              (when frac
                (setf (ui-anchor-pos ui) -1)
                (attempt ui (lambda () (music:seek-fraction frac))))))
           ((and press hit
                 (eql (hit-rect-kind press) (hit-rect-kind hit))
                 (equal (hit-rect-data press) (hit-rect-data hit)))
            (activate-hit ui hit)))
         (setf (ui-press-hit ui) nil
               (ui-dragging ui) nil)))
      (t
       (case (ui-dragging ui)
         (:liquid (apply-liquid-scrub ui ly))
         (:song-rail (apply-song-rail-scrub ui (ui-press-hit ui) ly))
         (:vis-seek (apply-horiz-scrub ui (ui-press-hit ui) lx))
         (:mini-seek (apply-horiz-scrub ui (ui-press-hit ui) lx))
         (otherwise
          (if in-content
              (update-hover ui lx ly)
              (when (or (ui-hover-kind ui) (>= (ui-hover-book ui) 0)
                        (>= (ui-hover-row ui) 0) (ui-hover-liquid ui))
                (setf (ui-hover-kind ui) nil
                      (ui-hover-data ui) nil
                      (ui-hover-shelf ui) -1
                      (ui-hover-book ui) -1
                      (ui-hover-row ui) -1
                      (ui-hover-liquid ui) nil
                      (ui-dirty ui) t)))))))))

(defun handle-key (ui event)
  (unless (comp:key-releasep event)
    (let ((key (comp:key-key event)))
      (cond
        ;; Visualizer mode keys
        ((ui-vis-mode ui)
         (case key
           ((#\Esc #\v #\V) (action-toggle-visualizer ui))
           ((#\h #\H)
            (setf (ui-vis-hud-visible ui) (not (ui-vis-hud-visible ui))
                  (ui-dirty ui) t))
           ((#\p #\P #\Right-Arrow) (action-vis-next-preset ui))
           (#\Left-Arrow (action-vis-prev-preset ui))
           ((#\r #\R) (action-vis-random-preset ui))
           (#\Space (action-play-pause ui))
           (#\Up-Arrow (action-prev-track ui))
           (#\Down-Arrow (action-next-track ui))
           ((#\m #\M) (action-toggle-mini ui))
           ((#\- #\_) (action-adjust-volume ui -0.05f0))
           ((#\= #\+) (action-adjust-volume ui 0.05f0))
           (#\0 (action-toggle-mute ui))
           ((#\s #\S) (attempt ui #'music:stop))))
        ;; Compact Mini mode keys
        ((ui-mini-mode ui)
         (case key
           ((#\Esc #\m #\M) (action-toggle-mini ui))
           (#\Space (action-play-pause ui))
           ((#\Left-Arrow #\p #\P) (action-prev-track ui))
           ((#\Right-Arrow #\n #\N) (action-next-track ui))
           (#\Up-Arrow (action-cycle-album ui -1))
           (#\Down-Arrow (action-cycle-album ui 1))
           ((#\v #\V) (action-toggle-visualizer ui))
           ((#\- #\_) (action-adjust-volume ui -0.05f0))
           ((#\= #\+) (action-adjust-volume ui 0.05f0))
           (#\0 (action-toggle-mute ui))
           ((#\s #\S) (attempt ui #'music:stop))))
        ;; Astrolabe Radio Mode keys (handles type-to-search, http dialer, arrows, Esc, Space)
        ((ui-radio-mode ui)
         (handle-radio-key ui key))
        ;; Folders Manager keys
        ((ui-folders-mode ui)
         (case key
           ((#\Esc #\l #\L) (close-folders-panel ui))
           ((#\r #\R) (action-rescan-library ui))
           ((#\- #\_) (action-adjust-volume ui -0.05f0))
           ((#\= #\+) (action-adjust-volume ui 0.05f0))
           (#\0 (action-toggle-mute ui))
           (#\Backspace (browse-parent ui))))
        ;; Opened Cathedral Book Chamber keys
        ((ui-book-open ui)
         (case key
           ((#\Esc #\Backspace) (close-to-bookcase ui))
           ((#\f #\F) (action-toggle-pin-book ui))
           ((#\l #\L) (open-folders-panel ui))
           (#\Space (action-play-pause ui))
           ((#\Newline #\Return)
            (let ((bk (current-book ui)))
              (when bk
                (play-book-item ui (ui-shelf-idx ui) (ui-book-idx ui) (book-focused-idx bk)))))
           ((#\Up-Arrow #\k #\K) (step-book-track ui -1))
           ((#\Down-Arrow #\j #\J) (step-book-track ui 1))
           (#\Left-Arrow (switch-book-on-shelf ui (1- (ui-book-idx ui))))
           (#\Right-Arrow (switch-book-on-shelf ui (1+ (ui-book-idx ui))))
           ((#\n #\N) (action-next-track ui))
           ((#\p #\P) (action-prev-track ui))
           ((#\b #\B)
            (setf (ui-square-mode ui) (not (ui-square-mode ui)))
            (close-to-bookcase ui))
           ((#\v #\V) (action-toggle-visualizer ui))
           ((#\m #\M) (action-toggle-mini ui))
           ((#\- #\_) (action-adjust-volume ui -0.05f0))
           ((#\= #\+) (action-adjust-volume ui 0.05f0))
           (#\0 (action-toggle-mute ui))
           (#\Tab (open-radio-mode ui))
           ((#\a #\A) (action-scan-folder ui))
           ((#\o #\O) (action-open-filer ui))
           ((#\s #\S) (attempt ui #'music:stop))
           ((#\r #\R) (action-cycle-repeat ui))
           ((#\x #\X) (action-toggle-shuffle ui))
           (#\Delete (action-remove-focused ui))))
        ;; Multi-Shelf Bookcase Overview keys
        (t
         (case key
           (#\Esc (return-from handle-key :close))
           (#\Space (action-play-pause ui))
           ((#\Newline #\Return)
            (when (plusp (length (ui-shelves ui)))
              (open-book-from-shelf ui (ui-shelf-idx ui) (ui-book-idx ui))))
           ((#\b #\B)
            (setf (ui-square-mode ui) (not (ui-square-mode ui))
                  (ui-dirty ui) t))
           ((#\Up-Arrow #\k #\K) (move-overview-selection ui -1 0))
           ((#\Down-Arrow #\j #\J) (move-overview-selection ui 1 0))
           (#\Left-Arrow (move-overview-selection ui 0 -1))
           (#\Right-Arrow (move-overview-selection ui 0 1))
           ((#\r #\R) (action-cycle-repeat ui))
           ((#\x #\X) (action-toggle-shuffle ui))
           ((#\v #\V) (action-toggle-visualizer ui))
           ((#\m #\M) (action-toggle-mini ui))
           ((#\- #\_) (action-adjust-volume ui -0.05f0))
           ((#\= #\+) (action-adjust-volume ui 0.05f0))
           (#\0 (action-toggle-mute ui))
           (#\Tab (open-radio-mode ui))
           ((#\a #\A) (action-scan-folder ui))
           ((#\l #\L) (open-folders-panel ui))
           ((#\g #\G) (action-cycle-group-by ui))
           ((#\o #\O) (action-open-filer ui))
           ((#\s #\S) (attempt ui #'music:stop)))))))
  nil)

(defun handle-command (ui event)
  (destructuring-bind (command &optional argument) event
    (case command
      (:play
       (let* ((playlist (music:ensure-playlist))
              (dir (and argument (music:directory-pathname argument))))
         (when argument
           (music:playlist-add-files playlist (list argument))
           (when dir
             (ignore-errors (music:playlist-add-files playlist (list dir)))))
         (rebuild-library ui)
         (let ((index (and argument (music:playlist-find-path playlist argument))))
           (when index
             (music:playlist-select playlist index)
             (multiple-value-bind (si bi ti) (find-playlist-index-in-library ui index)
               (if si
                   (progn
                     (open-book-from-shelf ui si bi)
                     (play-book-item ui si bi ti))
                   (attempt ui (lambda () (music:play-playlist-index index)))))))))
      (t nil))))

(in-package #:mezzano.gui.music-player)

;;; Playback Helpers & Actions

(defun current-selected-path (ui)
  (let ((bk (or (current-book ui) (playing-book ui))))
    (cond
      ((and bk (plusp (length (book-items bk))))
       (let ((item (aref (book-items bk)
                         (clamp (book-focused-idx bk) 0 (1- (length (book-items bk)))))))
         (music:track-path (book-item-track item))))
      (t
       (let* ((playlist (music:ensure-playlist))
              (track (music:playlist-current-track playlist)))
         (or (and track (music:track-path track))
             music:*track*))))))

(defun playback-fraction (ui)
  (multiple-value-bind (position total rate) (music:playback-position)
    (let* ((item (or (playing-item ui)
                     (let ((bk (current-book ui)))
                       (and bk (plusp (length (book-items bk)))
                            (aref (book-items bk)
                                  (clamp (book-focused-idx bk) 0 (1- (length (book-items bk)))))))))
           (track (and item (book-item-track item)))
           (track-dur (and track (music:track-duration track)))
           (has-voice (and music:*voice* (numberp total) (plusp total)))
           (total-sec (cond (has-voice (/ (float total 0.0f0) (max 1 rate)))
                            ((and track-dur (plusp track-dur)) (float track-dur 0.0f0))
                            (t 0.0f0)))
           (pos-sec (if has-voice
                        (/ (float position 0.0f0) (max 1 rate))
                        0.0f0))
           (scrubbing (member (ui-dragging ui) '(:liquid :vis-seek :mini-seek)))
           (fraction (if scrubbing
                         (or (ui-seek-preview ui) 0.0f0)
                         (if (plusp total-sec)
                             (clamp (/ pos-sec total-sec) 0.0f0 1.0f0)
                             0.0f0))))
      (values fraction total-sec
              (if scrubbing (clamp (* fraction total-sec) 0.0f0 total-sec) pos-sec)
              has-voice))))

(defun attempt (ui thunk)
  (handler-case
      (progn (funcall thunk) t)
    (error (condition)
      (set-toast ui (princ-to-string condition) :duration 4.5d0 :error-p t)
      nil)))

(defun open-book-from-shelf (ui si bi)
  (let ((shelves (ui-shelves ui)))
    (when (and (<= 0 si) (< si (length shelves)))
      (let ((books (shelf-books (aref shelves si))))
        (when (and (<= 0 bi) (< bi (length books)))
          (reset-liquid-sim (ui-liquid-sim ui))
          (setf (ui-shelf-idx ui) si
                (ui-book-idx ui) bi
                (ui-book-open ui) t
                (ui-trans-key ui) nil
                (ui-enter ui) 0.0f0
                (ui-page-wash ui) 1.0f0
                (ui-page-dir ui) 1
                (ui-kick ui) 0.85f0
                (ui-dirty ui) t))))))

(defun close-to-bookcase (ui)
  (when (ui-book-open ui)
    (setf (ui-book-open ui) nil
          (ui-trans-key ui) nil
          (ui-hover-row ui) -1
          (ui-hover-liquid ui) nil
          (ui-dirty ui) t)))

(defun switch-book-on-shelf (ui bi)
  (let ((sh (current-shelf ui)))
    (when (and sh (<= 0 bi) (< bi (length (shelf-books sh))))
      (unless (= bi (ui-book-idx ui))
        (reset-liquid-sim (ui-liquid-sim ui))
        (setf (ui-page-dir ui) (if (> bi (ui-book-idx ui)) 1 -1)
              (ui-book-idx ui) bi
              (ui-trans-key ui) nil
              (ui-enter ui) 0.0f0
              (ui-page-wash ui) 1.0f0
              (ui-kick ui) 0.85f0
              (ui-dirty ui) t)))))

(defun play-book-item (ui si bi ti)
  (let ((shelves (ui-shelves ui)))
    (when (and (<= 0 si) (< si (length shelves)))
      (let ((books (shelf-books (aref shelves si))))
        (when (and (<= 0 bi) (< bi (length books)))
          (let* ((bk (aref books bi))
                 (items (book-items bk)))
            (when (and (<= 0 ti) (< ti (length items)))
              (let* ((old-ti (book-focused-idx bk))
                     (item (aref items ti))
                     (pidx (book-item-playlist-index item)))
                (setf (ui-page-dir ui) (if (>= ti old-ti) 1 -1)
                      (ui-page-wash ui) 1.0f0
                      (book-focused-idx bk) ti
                      (ui-kick ui) 1.0f0
                      (ui-dirty ui) t)
                (music:play-tactile-switch)
                (when (attempt ui (lambda () (music:play-playlist-index pidx)))
                  (clear-toast ui)
                  (setf (ui-play-shelf ui) si
                        (ui-play-book ui) bi
                        (ui-play-tr ui) ti))))))))))

(defun step-book-track (ui delta)
  "Bounded metro scroll 0..N-1 inside the currently open book (NO infinite wrap)."
  (let ((bk (current-book ui)))
    (when (and bk (plusp (length (book-items bk))))
      (let* ((n (length (book-items bk)))
             (next (clamp (+ (book-focused-idx bk) delta) 0 (1- n))))
        (unless (= next (book-focused-idx bk))
          (setf (book-focused-idx bk) next
                (ui-dirty ui) t)
          (music:play-tactile-tick))))))

(defun action-adjust-volume (ui delta)
  (multiple-value-bind (vol muted) (music:adjust-volume delta)
    (let ((pct (round (* vol 100.0f0))))
      (set-toast ui (if muted
                        (format nil "Muted (~D%)" pct)
                        (format nil "Volume ~D%" pct))
                 :duration 1.5f0))))

(defun action-toggle-mute (ui)
  (let ((muted (music:toggle-mute)))
    (set-toast ui (if muted
                      "Muted"
                      (format nil "Volume ~D%" (round (* (music:volume) 100.0f0))))
               :duration 1.5f0)))

(defun action-play-pause (ui)
  (let* ((state (music:playback-state))
         (bk (current-book ui)))
    (cond
      ((or (ui-radio-mode ui) (music:radio-active-p))
       (cond
         ((member state '(:playing :paused))
          (music:toggle-pause)
          (setf (ui-kick ui) 0.7f0
                (ui-dirty ui) t))
         (t
          (let ((st (or radio:*active-station*
                        (and (plusp (length radio:*radio-stations*))
                             (aref radio:*radio-stations* 0)))))
            (when st
              (attempt ui (lambda () (music:play-radio-station st)))
              (setf (ui-dirty ui) t))))))
      ((and (ui-book-open ui) bk
            (or (not (= (ui-shelf-idx ui) (ui-play-shelf ui)))
                (not (= (ui-book-idx ui) (ui-play-book ui)))
                (member state '(:stopped :finished))))
       (play-book-item ui (ui-shelf-idx ui) (ui-book-idx ui) (book-focused-idx bk)))
      ((member state '(:playing :paused))
       (music:toggle-pause)
       (setf (ui-kick ui) 0.7f0
             (ui-dirty ui) t))
      (bk
       (play-book-item ui (ui-shelf-idx ui) (ui-book-idx ui) (book-focused-idx bk)))
      (music:*track*
       (attempt ui (lambda () (music:play-file music:*track*)))))))

(defun action-next-track (ui)
  (when (or (ui-radio-mode ui) (music:radio-active-p))
    (radio-step-station ui 1 :open-focus nil)
    (return-from action-next-track nil))
  (let ((pb (playing-book ui)))
    (if (and pb (plusp (length (book-items pb))))
        (let* ((n (length (book-items pb)))
               (next (1+ (ui-play-tr ui))))
          (if (< next n)
              (play-book-item ui (ui-play-shelf ui) (ui-play-book ui) next)
              (when (attempt ui #'music:next-track)
                (sync-playing-location ui)
                (setf (ui-page-wash ui) 1.0f0 (ui-page-dir ui) 1 (ui-dirty ui) t))))
        (when (attempt ui #'music:next-track)
          (sync-playing-location ui)
          (setf (ui-dirty ui) t)))))

(defun action-prev-track (ui)
  (when (or (ui-radio-mode ui) (music:radio-active-p))
    (radio-step-station ui -1 :open-focus nil)
    (return-from action-prev-track nil))
  (let ((pb (playing-book ui)))
    (if (and pb (plusp (length (book-items pb))))
        (let ((prev (1- (ui-play-tr ui))))
          (if (>= prev 0)
              (play-book-item ui (ui-play-shelf ui) (ui-play-book ui) prev)
              (when (attempt ui #'music:prev-track)
                (sync-playing-location ui)
                (setf (ui-page-wash ui) 1.0f0 (ui-page-dir ui) -1 (ui-dirty ui) t))))
        (when (attempt ui #'music:prev-track)
          (sync-playing-location ui)
          (setf (ui-dirty ui) t)))))

(defun action-cycle-album (ui delta)
  "Cycle through all books across all shelves (or Radio stations when in Radio Mode)."
  (when (or (ui-radio-mode ui) (music:radio-active-p))
    (radio-step-station ui delta :open-focus nil)
    (return-from action-cycle-album nil))
  (let ((flat '())
        (shelves (ui-shelves ui)))
    (dotimes (si (length shelves))
      (let ((books (shelf-books (aref shelves si))))
        (dotimes (bi (length books))
          (push (cons si bi) flat))))
    (setf flat (nreverse flat))
    (when flat
      (let* ((cur-si (if (>= (ui-play-shelf ui) 0) (ui-play-shelf ui) (ui-shelf-idx ui)))
             (cur-bi (if (>= (ui-play-book ui) 0) (ui-play-book ui) (ui-book-idx ui)))
             (pos (or (position (cons cur-si cur-bi) flat :test #'equal) 0))
             (next-pair (nth (mod (+ pos delta) (length flat)) flat)))
        (setf (ui-shelf-idx ui) (car next-pair)
              (ui-book-idx ui) (cdr next-pair))
        (play-book-item ui (car next-pair) (cdr next-pair) 0)))))

(defun action-open-filer (ui)
  (let* ((path (current-selected-path ui))
         (dir (cond
                (path (music:directory-pathname path))
                ((ignore-errors (probe-file #p"LOCAL:>Games>Music>"))
                 #p"LOCAL:>Games>Music>")
                (t (parse-namestring "LOCAL:>")))))
    (mezzano.gui.filer:spawn :initial-path dir)))

(defun refresh-folder-mounted-cache (ui)
  "Cache mounted status for *LIBRARY-FOLDERS* so hover repaints never hit disk."
  (let ((ht (or (ui-folder-mounted-map ui)
                (setf (ui-folder-mounted-map ui) (make-hash-table :test 'equal)))))
    (clrhash ht)
    (dolist (folder music:*library-folders*)
      (setf (gethash (music:library-folder-key folder) ht)
            (music:library-folder-mounted-p folder)))
    ht))

(defun refresh-folder-browser (ui &optional new-dir)
  "Refresh mounted drives list and subdirectory entries for the in-app Folders browser."
  (refresh-folder-mounted-cache ui)
  (let* ((hosts (music:list-mounted-storage-hosts))
         (dir (or new-dir
                  (ui-browse-dir ui)
                  ;; Default to first external drive if plugged in, else LOCAL:>
                  (let ((ext (find-if (lambda (h)
                                        (not (string-equal
                                              (princ-to-string
                                               #+mezzano (mezzano.file-system:host-name h)
                                               #-mezzano h)
                                              "LOCAL")))
                                      hosts)))
                    (if ext
                        (music:host-root-pathname ext)
                        (if hosts
                            (music:host-root-pathname (first hosts))
                            #p"LOCAL:>"))))))
    (setf (ui-browse-hosts ui) hosts
          (ui-browse-dir ui) (music:directory-pathname dir)
          (ui-browse-subdirs ui) (music:list-subdirectories dir)
          (ui-browse-audio-count ui) (music:count-audio-files-in-dir dir)
          (ui-browse-scroll ui) 0
          (ui-dirty ui) t)))

(defun open-folders-panel (ui)
  (when (ui-mini-mode ui) (action-toggle-mini ui))
  (when (ui-vis-mode ui) (action-toggle-visualizer ui))
  (when (ui-radio-mode ui) (setf (ui-radio-mode ui) nil))
  (setf (ui-radio-anim ui) 0.0f0
        (ui-folders-mode ui) t)
  (refresh-folder-browser ui)
  (setf (ui-dirty ui) t))

(defun open-radio-mode (ui)
  (let ((from-overlay (or (ui-mini-mode ui) (ui-vis-mode ui) (ui-folders-mode ui))))
    (when (ui-mini-mode ui) (action-toggle-mini ui))
    (when (ui-vis-mode ui) (action-toggle-visualizer ui))
    (when (ui-folders-mode ui) (setf (ui-folders-mode ui) nil))
    (setf (ui-radio-mode ui) t
          (ui-trans-key ui) nil
          (ui-dirty ui) t)
    (if from-overlay
        (setf (ui-radio-anim ui) 1.0f0)
        (when (< (ui-radio-anim ui) 0.03f0)
          (setf (ui-radio-anim ui) 0.03f0)))
    (invalidate-astrolabe-bg-cache ui)
    (enter-astrolabe-radio ui)))

(defun close-radio-mode (ui)
  (when (ui-radio-mode ui)
    (setf (ui-radio-mode ui) nil
          (ui-trans-key ui) nil
          (ui-dirty ui) t)
    (when (> (ui-radio-anim ui) 0.97f0)
      (setf (ui-radio-anim ui) 0.97f0))
    (invalidate-astrolabe-bg-cache ui)))

(defun close-folders-panel (ui)
  (when (ui-folders-mode ui)
    (setf (ui-folders-mode ui) nil
          (ui-dirty ui) t)))

(defun action-toggle-folders (ui)
  (if (ui-folders-mode ui)
      (close-folders-panel ui)
      (open-folders-panel ui)))

(defun start-async-library-rescan (ui &optional done-prefix)
  "Scan all mounted library folders on a background thread so the UI never freezes."
  (let ((gen 0))
    (sup:with-mutex ((ui-async-lock ui))
      (setf gen (incf (ui-scan-gen ui))
            (ui-scan-running ui) t))
    (set-toast ui "Scanning library..." :duration 60.0d0)
    (setf (ui-static-key ui) nil
          (ui-dirty ui) t)
    (sup:make-thread
     (lambda ()
       (unless (ui-closing ui)
         (handler-case
             (let* ((playlist (music:ensure-playlist))
                    (count (music:rescan-library playlist)))
               (sup:with-mutex ((ui-async-lock ui))
                 (when (>= gen (ui-scan-done-gen ui))
                   (setf (ui-scan-done-gen ui) gen
                         (ui-scan-done-count ui) count
                         (ui-scan-done-msg ui) done-prefix)
                   (when (= gen (ui-scan-gen ui))
                     (setf (ui-scan-running ui) nil))))
               (wake-ui ui))
           (error (condition)
             (sup:with-mutex ((ui-async-lock ui))
               (setf (ui-async-error ui) (princ-to-string condition))
               (when (= gen (ui-scan-gen ui))
                 (setf (ui-scan-running ui) nil)))
             (wake-ui ui)))))
     :name "Music library scan")))

(defun action-rescan-library (ui)
  (start-async-library-rescan ui nil))

(defun action-add-library-folder (ui dir-path)
  (let ((added (music:add-library-folder dir-path)))
    (setf (ui-static-key ui) nil
          (ui-dirty ui) t)
    (start-async-library-rescan
     ui
     (when added
       (format nil "Added ~A" (namestring (music:directory-pathname dir-path)))))))

(defun action-remove-library-folder (ui dir-path)
  (when (music:remove-library-folder dir-path)
    (setf (ui-static-key ui) nil
          (ui-dirty ui) t)
    (start-async-library-rescan
     ui
     (format nil "Removed ~A" (namestring (music:directory-pathname dir-path))))))

(defun action-cycle-group-by (ui)
  (let ((mode (music:cycle-library-group-by)))
    (rebuild-library ui)
    (set-toast ui (format nil "Organized by ~A"
                          (ecase mode (:artist "Artist") (:folder "Folder") (:album "Album"))))))

(defun action-cycle-sort-by (ui)
  (let ((mode (music:cycle-library-sort-by)))
    (rebuild-library ui)
    (set-toast ui (format nil "Sorted by ~A"
                          (ecase mode (:name "Name A-Z") (:year "Year") (:tracks "Track Count"))))))

(defun action-toggle-pin-book (ui)
  (let ((bk (current-book ui)))
    (when bk
      (let ((pinned (music:toggle-pin-album (book-key bk))))
        (rebuild-library ui)
        (set-toast ui (if pinned
                          (format nil "Pinned ~A to top shelf" (book-name bk))
                          (format nil "Unpinned ~A" (book-name bk))))))))

(defun action-scan-folder (ui)
  (action-rescan-library ui))

(defun action-remove-focused (ui)
  (let ((bk (current-book ui)))
    (when (and (ui-book-open ui) bk (plusp (length (book-items bk))))
      (let* ((playlist (music:ensure-playlist))
             (item (aref (book-items bk)
                         (clamp (book-focused-idx bk) 0 (1- (length (book-items bk))))))
             (pidx (book-item-playlist-index item))
             (playing music:*playing-index*)
             (removed (music:playlist-remove-at playlist pidx)))
        (when (and playing (<= pidx playing))
          (music:stop))
        (rebuild-library ui)
        (when removed
          (set-toast ui (format nil "Removed ~A" (music:track-title removed))))))))

(defun refresh-vis-preset-info (ui)
  (when (vis:active-p)
    (setf (ui-vis-preset-name ui) (ignore-errors (vis:current-preset-name))
          (ui-vis-preset-next-poll ui) (+ (now-ticks) (seconds-to-ticks 2.5f0))
          (ui-dirty ui) t)))

(defun vis-target-dimensions (ui)
  "Compute crisp fast VirGL render size preserving aspect ratio (max ~560x360, multiples of 4)."
  (let* ((layout (ui-layout ui))
         (cw (max 160 (layout-cw layout)))
         (ch (max 120 (layout-ch layout)))
         (scale (min 1.0f0 (/ 560.0f0 cw) (/ 360.0f0 ch)))
         (vw (max 160 (* 4 (truncate (* cw scale) 4))))
         (vh (max 120 (* 4 (truncate (* ch scale) 4)))))
    (values vw vh)))

(defun action-toggle-visualizer (ui)
  (cond
    ((ui-vis-mode ui)
     (setf (ui-vis-mode ui) nil
           (ui-dirty ui) t)
     (when (vis:active-p)
       (vis:set-paused t)))
    (t
     (when (ui-mini-mode ui)
       (action-toggle-mini ui))
     (setf (ui-vis-mode ui) t
           (ui-vis-hud-visible ui) t
           (ui-vis-last-state ui) nil
           (ui-vis-last-error ui) nil
           (ui-dirty ui) t)
     (cond
       ((vis:active-p)
        (vis:set-paused nil)
        (refresh-vis-preset-info ui))
       ((vis:starting-p) nil)
       (t
        (setf (ui-vis-preset-next-poll ui) 0)
        (multiple-value-bind (vw vh) (vis-target-dimensions ui)
          (handler-case
              (vis:start-async :width vw :height vh)
            (error (condition)
              (set-toast ui (princ-to-string condition) :error-p t)))))))))

(defun action-vis-prev-preset (ui)
  (when (vis:active-p)
    (ignore-errors (vis:prev-preset :hard-cut t))
    (refresh-vis-preset-info ui)))

(defun action-vis-next-preset (ui)
  (when (vis:active-p)
    (ignore-errors (vis:next-preset :hard-cut t))
    (refresh-vis-preset-info ui)))

(defun action-vis-random-preset (ui)
  (when (vis:active-p)
    (ignore-errors (vis:random-preset :hard-cut t))
    (refresh-vis-preset-info ui)))

(defun action-toggle-mini (ui)
  (multiple-value-bind (fl fr ft fb) (widgets:frame-size (ui-frame ui))
    (cond
      ((ui-mini-mode ui)
       (setf (ui-mini-mode ui) nil
             (ui-dirty ui) t)
       (let ((rw (if (plusp (ui-saved-full-w ui)) (ui-saved-full-w ui) (px 860)))
             (rh (if (plusp (ui-saved-full-h ui)) (ui-saved-full-h ui) (px 560))))
         (request-window-size ui rw rh)))
      (t
       (when (ui-vis-mode ui)
         (setf (ui-vis-mode ui) nil)
         (when (vis:active-p)
           (vis:set-paused t)))
       (setf (ui-saved-full-w ui) (comp:width (ui-window ui))
             (ui-saved-full-h ui) (comp:height (ui-window ui))
             (ui-mini-mode ui) t
             (ui-dirty ui) t)
       (request-window-size ui
                            (+ fl fr (px 412))
                            (+ ft fb (px 112)))))))

(in-package #:mezzano.gui.music-player)

;;; Astrolabe Radio Input Handlers (Mouse, Inertial Drag, Wheel, Keyboard)

(defun activate-radio-hit (ui hit)
  (let ((as (ensure-astrolabe ui)))
    (case (hit-rect-kind hit)
      (:radio-mood
       (radio-set-mood ui (hit-rect-data hit)))
      (:radio-ring-pick
       (let* ((lst (astro-ring-list as))
              (st (and lst (nth (mod (hit-rect-data hit) (length lst)) lst))))
         (when st
           (setf (astrolabe-state-sel-idx as) (mod (hit-rect-data hit) (length lst)))
           (radio-tune-station ui st :open-focus nil))))
      (:radio-open-focus
       (let* ((lst (astro-ring-list as))
              (st (and lst (nth (mod (hit-rect-data hit) (length lst)) lst))))
         (when st
           (setf (astrolabe-state-sel-idx as) (mod (hit-rect-data hit) (length lst))
                 (astrolabe-state-stage as) :focus
                 (astrolabe-state-page-wash as) 1.0f0
                 (ui-dirty ui) t))))
      (:radio-search-row
       (let* ((st (hit-rect-data hit))
              (sl (astro-search-list as))
              (pos (position st sl)))
         (when pos (setf (astrolabe-state-search-sel as) pos))
         (if (eq st radio:*active-station*)
             (progn
               (setf (fill-pointer (astrolabe-state-query as)) 0
                     (astrolabe-state-stage as) :focus
                     (astrolabe-state-page-wash as) 1.0f0
                     (ui-dirty ui) t))
             (radio-tune-station ui st :open-focus nil))))
      (:radio-dial-url
       (radio-connect-direct-url ui (hit-rect-data hit)))
      (:radio-recent-url
       (let ((url (hit-rect-data hit)))
         (setf (fill-pointer (astrolabe-state-query as)) 0)
         (loop for ch across url do (vector-push-extend ch (astrolabe-state-query as)))
         (radio-connect-direct-url ui url)))
      (:radio-play-toggle
       (let ((st (astro-active-station as)))
         (cond
           ((and (music:radio-active-p) (eq st radio:*active-station*))
            (music:toggle-pause)
            (setf (ui-dirty ui) t))
           (st (radio-tune-station ui st :open-focus nil)))))
      (:radio-star
       (let ((saved (radio:toggle-station-saved (hit-rect-data hit))))
         (set-toast ui (if saved "Saved station ★" "Removed from Saved") :duration 1.8f0)
         (setf (ui-dirty ui) t)))
      (:radio-pin-song
       (let* ((song (hit-rect-data hit))
              (fav (radio:toggle-track-favorited song)))
         (set-toast ui (if fav (format nil "Favorited · ~A" song) "Unfavorited track") :duration 2.0f0)
         (setf (ui-dirty ui) t)))
      (:radio-toggle-info
       (setf (astrolabe-state-info-open as) (not (astrolabe-state-info-open as))
             (ui-dirty ui) t))
      (:radio-info-noop
       nil)
      (:radio-clear-q
       (setf (fill-pointer (astrolabe-state-query as)) 0
             (astrolabe-state-search-sel as) 0
             (astrolabe-state-search-anim-idx as) 0.0f0
             (ui-dirty ui) t)))))

(defun handle-radio-mouse (ui lx ly in-content down up wheel-up wheel-down)
  "Handle inertial wheel dragging, dual-ring scrolling, and hit clicks in Astrolabe Radio.
Returns T when handled."
  (let* ((as (ensure-astrolabe ui))
         (layout (ui-layout ui))
         (cw (layout-cw layout))
         (ch (layout-ch layout)))
    (cond
      ((or wheel-up wheel-down)
       (let ((dir (if wheel-up -1 1)))
         (cond
           ((and (eq (astrolabe-state-stage as) :ring)
                 (plusp (length (astrolabe-state-query as)))
                 (not (astro-http-mode-p as)))
            (let ((sl (astro-search-list as)))
              (when sl
                (setf (astrolabe-state-search-sel as)
                      (clamp (+ (astrolabe-state-search-sel as) dir) 0 (1- (length sl)))
                      (ui-dirty ui) t))))
           ((and (eq (astrolabe-state-stage as) :ring)
                 (zerop (length (astrolabe-state-query as))))
            (if (< lx (round (* (float cw 0.0f0) 0.18f0)))
                (radio-set-mood ui (+ (astrolabe-state-mood-idx as) dir))
                (let ((lst (astro-ring-list as)))
                  (when lst
                    (setf (astrolabe-state-drag-vel as) 0.0f0
                          (astrolabe-state-sel-idx as) (mod (+ (astrolabe-state-sel-idx as) dir) (length lst))
                          (ui-dirty ui) t)))))
           ((eq (astrolabe-state-stage as) :focus)
            (let ((lst (astro-ring-list as)))
              (when lst
                (let* ((ni (mod (+ (astrolabe-state-sel-idx as) dir) (length lst)))
                       (st (nth ni lst)))
                  (setf (astrolabe-state-sel-idx as) ni)
                  (radio-tune-station ui st :open-focus t)))))))
       t)
      (down
       (when in-content
         (let ((hit (find-hit-at ui lx ly)))
           (setf (ui-press-hit ui) hit)
           (when (and (eq (astrolabe-state-stage as) :ring)
                      (zerop (length (astrolabe-state-query as)))
                      (> lx (round (* (float cw 0.0f0) 0.16f0)))
                      (< ly (- ch (px 58)))
                      (not (member (and hit (hit-rect-kind hit)) '(:wedge :top-btn :radio-star))))
             (setf (astrolabe-state-drag-active as) t
                   (astrolabe-state-drag-moved as) nil
                   (astrolabe-state-drag-last-y as) ly
                   (astrolabe-state-drag-vel as) 0.0f0))))
       t)
      (up
       (let ((was-drag (astrolabe-state-drag-moved as))
             (press (ui-press-hit ui))
             (hit (and in-content (find-hit-at ui lx ly))))
         (setf (astrolabe-state-drag-active as) nil
               (astrolabe-state-drag-moved as) nil
               (ui-press-hit ui) nil)
         (unless was-drag
           (cond
             ((and press hit
                   (eql (hit-rect-kind press) (hit-rect-kind hit))
                   (equal (hit-rect-data press) (hit-rect-data hit)))
              (activate-hit ui hit))
             ;; Clicking anywhere outside the open `?` dossier closes it gently!
             ((and (eq (astrolabe-state-stage as) :focus)
                   (astrolabe-state-info-open as)
                   (null hit))
              (setf (astrolabe-state-info-open as) nil
                    (ui-dirty ui) t)))))
       t)
      (t
       (when (astrolabe-state-drag-active as)
         (let* ((dy (- ly (astrolabe-state-drag-last-y as)))
                (n (max 1 (length (astro-ring-list as))))
                (delta (/ (float (- dy) 0.0f0) (float (px 40) 0.0f0))))
           (when (> (abs dy) 3)
             (setf (astrolabe-state-drag-moved as) t))
           (setf (astrolabe-state-sel-anim as) (mod (+ (astrolabe-state-sel-anim as) delta) (float n 0.0f0))
                 (astrolabe-state-drag-vel as) delta
                 (astrolabe-state-drag-last-y as) ly
                 (ui-dirty ui) t)))
       (if in-content
           (update-hover ui lx ly)
           (when (ui-hover-kind ui)
             (setf (ui-hover-kind ui) nil (ui-hover-data ui) nil (ui-dirty ui) t)))
       t))))

(defun radio-query-changed (ui as)
  (setf (astrolabe-state-search-sel as) 0
        (astrolabe-state-search-anim-idx as) 0.0f0
        (ui-dirty ui) t)
  (let ((query (astro-query-trimmed as)))
    (when (and (>= (length query) 3)
               (not (astro-http-mode-p as))
               (< (length (astro-search-list as)) 6))
      (radio:search-directory-async query))))

(defun browse-radio-station (ui as delta)
  (let ((stations (astro-ring-list as)))
    (when stations
      (let ((index (mod (+ (astrolabe-state-sel-idx as) delta) (length stations))))
        (setf (astrolabe-state-drag-vel as) 0.0f0
              (astrolabe-state-sel-idx as) index
              (ui-dirty ui) t)
        (when (eq (astrolabe-state-stage as) :focus)
          (radio-tune-station ui (nth index stations) :open-focus t))))))

(defun handle-radio-key (ui key)
  (let* ((as (ensure-astrolabe ui))
         (q (astrolabe-state-query as))
         (typing-p (and (eq (astrolabe-state-stage as) :ring) (plusp (length q)))))
    (cond
      ((eql key #\Esc)
       (radio-wedge-action ui))
      ((and (eql key #\Tab) (not typing-p))
       (close-radio-mode ui))
      ((and (eql key #\Space) (not typing-p))
       (let ((st (astro-active-station as)))
         (cond
           ((and (music:radio-active-p) (eq st radio:*active-station*))
            (music:toggle-pause)
            (setf (ui-dirty ui) t))
           (st (radio-tune-station ui st :open-focus nil)))))
      ((member key '(#\Newline #\Return))
       (when (eq (astrolabe-state-stage as) :ring)
         (cond
           ((astro-http-mode-p as)
            (radio-connect-direct-url ui q))
           (typing-p
            (let* ((sl (astro-search-list as))
                   (st (and sl (nth (clamp (astrolabe-state-search-sel as) 0 (1- (length sl))) sl))))
              (when st (radio-tune-station ui st :open-focus t))))
           (t
            (multiple-value-bind (st) (astro-current-ring-station as)
              (when st (radio-tune-station ui st :open-focus t)))))))
      ((eql key #\Down-Arrow)
       (cond
         ((and typing-p (not (astro-http-mode-p as)))
          (let ((sl (astro-search-list as)))
            (when sl
              (setf (astrolabe-state-search-sel as)
                    (min (1- (length sl)) (1+ (astrolabe-state-search-sel as)))
                    (ui-dirty ui) t))))
         ((not typing-p) (browse-radio-station ui as 1))))
      ((eql key #\Up-Arrow)
       (cond
         ((and typing-p (not (astro-http-mode-p as)))
          (setf (astrolabe-state-search-sel as) (max 0 (1- (astrolabe-state-search-sel as)))
                (ui-dirty ui) t))
         ((not typing-p) (browse-radio-station ui as -1))))
      ((and (eql key #\Right-Arrow) (not typing-p))
       (radio-set-mood ui (1+ (astrolabe-state-mood-idx as))))
      ((and (eql key #\Left-Arrow) (not typing-p))
       (radio-set-mood ui (1- (astrolabe-state-mood-idx as))))
      ((and (eql key #\Backspace) (eq (astrolabe-state-stage as) :ring))
       (when (plusp (length q))
         (decf (fill-pointer q))
         (radio-query-changed ui as)))
      ;; Type-anywhere on Astrolabe Ring -> instant XMB search (or http direct stream dialer!)
      ((and (eq (astrolabe-state-stage as) :ring)
            (characterp key)
            (graphic-char-p key))
       (when (< (length q) 240)
         (vector-push-extend key q)
         (radio-query-changed ui as)))
      ((and (eq (astrolabe-state-stage as) :focus) (member key '(#\i #\I #\?)))
       (setf (astrolabe-state-info-open as) (not (astrolabe-state-info-open as))
             (ui-dirty ui) t))
      ((and (eq (astrolabe-state-stage as) :focus) (member key '(#\v #\V)))
       (action-toggle-visualizer ui))
      ((and (eq (astrolabe-state-stage as) :focus) (member key '(#\m #\M)))
       (action-toggle-mini ui))
      ((and (eq (astrolabe-state-stage as) :focus) (member key '(#\- #\_)))
       (action-adjust-volume ui -0.05f0))
      ((and (eq (astrolabe-state-stage as) :focus) (member key '(#\= #\+)))
       (action-adjust-volume ui 0.05f0))
      ((and (eq (astrolabe-state-stage as) :focus) (eql key #\0))
       (action-toggle-mute ui)))))

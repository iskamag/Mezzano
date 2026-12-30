;;;; Cathedral Bookcase Music Player window:
;;;; - Multi-Shelf Bookcase Overview (Spines with cover art <-> Square Covers)
;;;; - Opened Cathedral Book Chamber (parting spines, rising acoustic liquid-light
;;;;   fill + optical sight-rail scrubbing, bounded metro track scroll with
;;;;   folding first/last bookends, jewel vertical mullion seismograph)
;;;; - 100% Full-Bleed lazy-initialized projectM Visualizer with preset switcher
;;;; - Compact Pocket Widget (MINI) mode + resizable window + offscreen double buffer.
(in-package #:mezzano.gui.music-player)

;;; =========================================================================
;;; Structures
;;; =========================================================================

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

(defstruct book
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
  (scroll-vel 0.0f0 :type single-float)
  (weight 0.14f0 :type single-float)
  (weight-vel 0.0f0 :type single-float)
  (hover-lift 0.0f0 :type single-float))

(defstruct (book-v2 (:include book) (:constructor make-book-v2))
  (hover-vel 0.0f0 :type single-float))

(defun book-hover-vel (bk)
  (if (book-v2-p bk) (book-v2-hover-vel bk) 0.0f0))

(defun (setf book-hover-vel) (val bk)
  (when (book-v2-p bk)
    (setf (book-v2-hover-vel bk) val))
  val)

(defstruct shelf
  (artist "" :type string)
  (books #()))

(defstruct layout
  (fw 0 :type fixnum) (fh 0 :type fixnum)
  (cx 0 :type fixnum) (cy 0 :type fixnum)
  (cw 1 :type fixnum) (ch 1 :type fixnum)
  (top-h 30 :type fixnum))

(defstruct hit-rect
  kind
  data
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (min-y 0 :type fixnum)
  (max-y 0 :type fixnum))

(defstruct ui-fx
  (liquid-sim (make-liquid-sim))
  (trans-key nil)
  (spring-accum 0.0f0 :type single-float)
  (bass-env 0.0f0 :type single-float)
  (bass-flux 0.0f0 :type single-float)
  (mid-flux 0.0f0 :type single-float))

(defstruct (ui-fx-v2 (:include ui-fx))
  (smooth-frac 0.0f0 :type single-float)
  (anchor-voice nil)
  (anchor-pos -1 :type integer)
  (anchor-ticks 0 :type integer))

(defstruct (ui-fx-v3 (:include ui-fx-v2))
  (marquee-offset 0.0f0 :type single-float)
  (morph-anim 0.0f0 :type single-float)
  (crest-hover 0.0f0 :type single-float)
  (radio-mode nil)
  (radio-state nil)
  (radio-last-gen -1 :type fixnum))

(defstruct (ui-fx-v4 (:include ui-fx-v3))
  (radio-anim 0.0f0 :type single-float)
  (marquee-key nil)
  (marquee-str nil))

(defstruct (ui (:constructor make-ui-state))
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
  ;; Stores UI-FX side struct (preserves exact UI struct layout for hot-reloading!)
  (liquid-cache-key nil)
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
  (vis-preset-count 0 :type fixnum)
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
  (last-playing-index :init)
  (last-progress-sec -1 :type fixnum))

(defvar *thread* nil)
(defvar *player-fifo* nil)
(defvar *pending-path* nil)
(defvar *spawn-lock* (sup:make-mutex "Music spawn"))

;;; =========================================================================
;;; Utility Helpers
;;; =========================================================================

(declaim (inline ensure-ui-fx ui-liquid-sim ui-trans-key (setf ui-trans-key)
                 ui-spring-accum (setf ui-spring-accum)
                 ui-bass-env (setf ui-bass-env)
                 ui-bass-flux (setf ui-bass-flux)
                 ui-mid-flux (setf ui-mid-flux)))

(defun ensure-ui-fx (ui)
  (let ((fx (ui-liquid-cache-key ui)))
    (cond
      ((ui-fx-v4-p fx) fx)
      ((ui-fx-v3-p fx)
       (setf (ui-liquid-cache-key ui)
             (make-ui-fx-v4 :liquid-sim (ui-fx-liquid-sim fx)
                            :trans-key (ui-fx-trans-key fx)
                            :spring-accum (ui-fx-spring-accum fx)
                            :bass-env (ui-fx-bass-env fx)
                            :bass-flux (ui-fx-bass-flux fx)
                            :mid-flux (ui-fx-mid-flux fx)
                            :smooth-frac (ui-fx-v2-smooth-frac fx)
                            :anchor-voice (ui-fx-v2-anchor-voice fx)
                            :anchor-pos (ui-fx-v2-anchor-pos fx)
                            :anchor-ticks (ui-fx-v2-anchor-ticks fx)
                            :marquee-offset (ui-fx-v3-marquee-offset fx)
                            :morph-anim (ui-fx-v3-morph-anim fx)
                            :crest-hover (ui-fx-v3-crest-hover fx)
                            :radio-mode (ui-fx-v3-radio-mode fx)
                            :radio-state (ui-fx-v3-radio-state fx)
                            :radio-last-gen (ui-fx-v3-radio-last-gen fx)
                            :radio-anim (if (ui-fx-v3-radio-mode fx) 1.0f0 0.0f0))))
      ((ui-fx-v2-p fx)
       (setf (ui-liquid-cache-key ui)
             (make-ui-fx-v4 :liquid-sim (ui-fx-liquid-sim fx)
                            :trans-key (ui-fx-trans-key fx)
                            :spring-accum (ui-fx-spring-accum fx)
                            :bass-env (ui-fx-bass-env fx)
                            :bass-flux (ui-fx-bass-flux fx)
                            :mid-flux (ui-fx-mid-flux fx)
                            :smooth-frac (ui-fx-v2-smooth-frac fx)
                            :anchor-voice (ui-fx-v2-anchor-voice fx)
                            :anchor-pos (ui-fx-v2-anchor-pos fx)
                            :anchor-ticks (ui-fx-v2-anchor-ticks fx))))
      (t
       (setf (ui-liquid-cache-key ui) (make-ui-fx-v4))))))

(defun ui-marquee-offset (ui) (ui-fx-v3-marquee-offset (ensure-ui-fx ui)))
(defun (setf ui-marquee-offset) (val ui) (setf (ui-fx-v3-marquee-offset (ensure-ui-fx ui)) val))
(defun ui-morph-anim (ui) (ui-fx-v3-morph-anim (ensure-ui-fx ui)))
(defun (setf ui-morph-anim) (val ui) (setf (ui-fx-v3-morph-anim (ensure-ui-fx ui)) val))
(defun ui-crest-hover (ui) (ui-fx-v3-crest-hover (ensure-ui-fx ui)))
(defun (setf ui-crest-hover) (val ui) (setf (ui-fx-v3-crest-hover (ensure-ui-fx ui)) val))
(defun ui-radio-mode (ui) (ui-fx-v3-radio-mode (ensure-ui-fx ui)))
(defun (setf ui-radio-mode) (val ui) (setf (ui-fx-v3-radio-mode (ensure-ui-fx ui)) val))
(defun ui-radio-state (ui) (ui-fx-v3-radio-state (ensure-ui-fx ui)))
(defun (setf ui-radio-state) (val ui) (setf (ui-fx-v3-radio-state (ensure-ui-fx ui)) val))
(defun ui-radio-anim (ui) (ui-fx-v4-radio-anim (ensure-ui-fx ui)))
(defun (setf ui-radio-anim) (val ui) (setf (ui-fx-v4-radio-anim (ensure-ui-fx ui)) val))
(defun ui-marquee-key (ui) (ui-fx-v4-marquee-key (ensure-ui-fx ui)))
(defun (setf ui-marquee-key) (val ui) (setf (ui-fx-v4-marquee-key (ensure-ui-fx ui)) val))
(defun ui-marquee-str (ui) (ui-fx-v4-marquee-str (ensure-ui-fx ui)))
(defun (setf ui-marquee-str) (val ui) (setf (ui-fx-v4-marquee-str (ensure-ui-fx ui)) val))
(defun ui-radio-last-gen (ui) (ui-fx-v3-radio-last-gen (ensure-ui-fx ui)))
(defun (setf ui-radio-last-gen) (val ui) (setf (ui-fx-v3-radio-last-gen (ensure-ui-fx ui)) val))

(defun ui-smooth-frac (ui) (ui-fx-v2-smooth-frac (ensure-ui-fx ui)))
(defun (setf ui-smooth-frac) (val ui) (setf (ui-fx-v2-smooth-frac (ensure-ui-fx ui)) val))

(defun ui-liquid-sim (ui) (ui-fx-liquid-sim (ensure-ui-fx ui)))
(defun ui-trans-key (ui) (ui-fx-trans-key (ensure-ui-fx ui)))
(defun (setf ui-trans-key) (val ui) (setf (ui-fx-trans-key (ensure-ui-fx ui)) val))
(defun ui-spring-accum (ui) (ui-fx-spring-accum (ensure-ui-fx ui)))
(defun (setf ui-spring-accum) (val ui) (setf (ui-fx-spring-accum (ensure-ui-fx ui)) val))
(defun ui-bass-env (ui) (ui-fx-bass-env (ensure-ui-fx ui)))
(defun (setf ui-bass-env) (val ui) (setf (ui-fx-bass-env (ensure-ui-fx ui)) val))
(defun ui-bass-flux (ui) (ui-fx-bass-flux (ensure-ui-fx ui)))
(defun (setf ui-bass-flux) (val ui) (setf (ui-fx-bass-flux (ensure-ui-fx ui)) val))
(defun ui-mid-flux (ui) (ui-fx-mid-flux (ensure-ui-fx ui)))
(defun (setf ui-mid-flux) (val ui) (setf (ui-fx-mid-flux (ensure-ui-fx ui)) val))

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

;;; =========================================================================
;;; Track Path Classification & Library Bookcase Grouping
;;; =========================================================================

(defparameter *generic-root-dirs*
  '("games" "music" "audio" "sounds" "sound" "home" "users" "user" "source" "data" "local"))

(defun generic-root-dir-p (name)
  (member (string-downcase name) *generic-root-dirs* :test #'string=))

(defun trim-spaces (str)
  (string-trim '(#\Space #\Tab #\Return #\Newline) (or str "")))

(defun clean-track-title (raw)
  "Strip redundant leading track numbers like '01 - ', '01. ', '13 ' while preserving titles like '148', '0x10c', '72 Minutes', '3 A.M.'."
  (let* ((s (trim-spaces raw))
         (len (length s))
         (i 0))
    (loop while (and (< i len) (< i 3) (digit-char-p (char s i)))
          do (incf i))
    (if (and (> i 0) (< i len))
        (let* ((ch (char s i))
               (punct-sep (or (char= ch #\-) (char= ch #\.) (char= ch #\_)))
               (space-sep (and (char= ch #\Space)
                               (= i 2)
                               (let ((num (parse-integer s :end 2 :junk-allowed t)))
                                 (and num (<= 1 num 45))))))
          (if (or punct-sep space-sep)
              (let ((j i))
                (loop while (and (< j len)
                                 (member (char s j) '(#\Space #\- #\. #\_) :test #'char=))
                      do (incf j))
                (if (< j len)
                    (subseq s j)
                    s))
              s))
        s)))

(defun four-digit-year-p (str start)
  (and (<= (+ start 4) (length str))
       (every #'digit-char-p (subseq str start (+ start 4)))
       (let ((yr (parse-integer str :start start :end (+ start 4) :junk-allowed t)))
         (and yr (<= 1900 yr 2099) yr))))

(defun extract-year-and-album (raw-album default-fmt)
  "Extract optional (YYYY) or [YYYY] from RAW-ALBUM. Returns (values clean-name year-or-fmt)."
  (let ((s (trim-spaces raw-album))
        (year nil)
        (cleaned nil))
    (loop for i from 0 below (max 0 (- (length s) 5))
          for c0 = (char s i)
          for c5 = (char s (+ i 5))
          when (or (and (char= c0 #\() (char= c5 #\)))
                   (and (char= c0 #\[) (char= c5 #\])))
            do (let ((yr (four-digit-year-p s (1+ i))))
                 (when yr
                   (setf year (format nil "~D" yr)
                         cleaned (trim-spaces
                                  (concatenate 'string
                                               (subseq s 0 i)
                                               (subseq s (+ i 6)))))
                   (return))))
    (values (if (and cleaned (plusp (length cleaned))) cleaned s)
            (or year default-fmt))))

(defun split-artist-dash-album (folder)
  "Split 'Artist - Album' into (values artist album), or NIL if no separator."
  (let ((pos (search " - " folder)))
    (when (and pos (> pos 0) (< (+ pos 3) (length folder)))
      (let ((left (trim-spaces (subseq folder 0 pos)))
            (right (trim-spaces (subseq folder (+ pos 3)))))
        (when (and (plusp (length left)) (plusp (length right)))
          (values left right))))))

(defun classify-track-path (track)
  "Return (values artist-label album-name year-or-fmt book-key) for TRACK."
  (let* ((path (pathname (music:track-path track)))
         (dir-parts (remove-if-not #'stringp (pathname-directory path)))
         (meaningful (loop for tail on dir-parts
                           while (generic-root-dir-p (car tail))
                           finally (return tail)))
         (fmt (string-upcase (symbol-name (or (music:track-format track) :audio))))
         (dir-key (string-downcase (namestring (music:directory-pathname path)))))
    (multiple-value-bind (raw-artist raw-album)
        (cond
          ((>= (length meaningful) 2)
           (let* ((rev (reverse meaningful))
                  (alb (first rev))
                  (art (second rev)))
             (values art alb)))
          ((= (length meaningful) 1)
           (let ((only (first meaningful)))
             (multiple-value-bind (art alb) (split-artist-dash-album only)
               (if art
                   (values art alb)
                   (values (or (and dir-parts (car (last (butlast dir-parts)))) "MUSIC")
                           only)))))
          (t
           (values (or (and dir-parts (car (last dir-parts))) "MUSIC")
                   "Collection")))
      (multiple-value-bind (clean-album year-or-fmt)
          (extract-year-and-album raw-album fmt)
        (values (string-upcase (trim-spaces raw-artist))
                (if (plusp (length clean-album)) clean-album "Collection")
                year-or-fmt
                (format nil "~A|~A" dir-key (string-downcase clean-album)))))))

(defun current-book (ui)
  (let ((shelves (ui-shelves ui)))
    (when (and (plusp (length shelves))
               (<= 0 (ui-shelf-idx ui) (1- (length shelves))))
      (let* ((sh (aref shelves (ui-shelf-idx ui)))
             (books (shelf-books sh)))
        (when (and (plusp (length books))
                   (<= 0 (ui-book-idx ui) (1- (length books))))
          (aref books (ui-book-idx ui)))))))

(defun current-shelf (ui)
  (let ((shelves (ui-shelves ui)))
    (when (and (plusp (length shelves))
               (<= 0 (ui-shelf-idx ui) (1- (length shelves))))
      (aref shelves (ui-shelf-idx ui)))))

(defun playing-book (ui)
  (let ((shelves (ui-shelves ui))
        (si (ui-play-shelf ui))
        (bi (ui-play-book ui)))
    (when (and (<= 0 si) (< si (length shelves)))
      (let ((books (shelf-books (aref shelves si))))
        (when (and (<= 0 bi) (< bi (length books)))
          (aref books bi))))))

(defun playing-item (ui)
  (let ((bk (playing-book ui))
        (ti (ui-play-tr ui)))
    (when (and bk (<= 0 ti) (< ti (length (book-items bk))))
      (aref (book-items bk) ti))))

(defun active-or-playing-palette (ui)
  (let ((bk (or (and (ui-book-open ui) (current-book ui))
                (playing-book ui)
                (current-book ui))))
    (if bk
        (book-palette bk)
        (palette-for-index 0))))

(defun find-playlist-index-in-library (ui playlist-index)
  "Return (values si bi ti) for PLAYLIST-INDEX, or NIL."
  (when playlist-index
    (let ((shelves (ui-shelves ui)))
      (dotimes (si (length shelves))
        (let ((books (shelf-books (aref shelves si))))
          (dotimes (bi (length books))
            (let ((items (book-items (aref books bi))))
              (dotimes (ti (length items))
                (when (eql (book-item-playlist-index (aref items ti)) playlist-index)
                  (return-from find-playlist-index-in-library
                    (values si bi ti))))))))))
  nil)

(defun sync-playing-location (ui)
  (multiple-value-bind (si bi ti)
      (find-playlist-index-in-library ui music:*playing-index*)
    (if si
        (setf (ui-play-shelf ui) si
              (ui-play-book ui) bi
              (ui-play-tr ui) ti)
        (setf (ui-play-shelf ui) -1
              (ui-play-book ui) -1
              (ui-play-tr ui) -1))))

(defun library-generation-id (playlist)
  "Zero-cons integer change token for playlist + library organization state."
  (the fixnum (+ (music:playlist-generation playlist) music:*library-generation*)))

(defun request-book-cover (ui bk)
  "Queue asynchronous album cover loading for BK if not cached/pending."
  (when (and bk (book-dir-path bk))
    (let ((key (book-key bk))
          (lock (ui-cover-lock ui))
          (notify nil))
      (sup:with-mutex (lock)
        (unless (or (gethash key (ui-cover-map ui))
                    (gethash key (ui-cover-pending ui)))
          (setf (gethash key (ui-cover-pending ui)) t)
          (push (list key
                      (book-dir-path bk)
                      (book-palette-art-cols (book-palette bk))
                      (book-name bk))
                (ui-cover-queue ui))
          (setf notify t)))
      (when notify
        (sup:condition-notify (ui-cover-cvar ui) t)))))

(defun track-folder-shelf-label (track)
  "Compute shelf label when organizing by :FOLDER (host + root library folder)."
  (let* ((path (pathname (music:track-path track)))
         (host (pathname-host path))
         (hname (if host
                    (string-upcase
                     (princ-to-string
                      #+mezzano (mezzano.file-system:host-name host)
                      #-mezzano host))
                    "LOCAL"))
         (dirs (remove-if-not #'stringp (pathname-directory path)))
         (top (first dirs)))
    (if (and top (plusp (length top)))
        (format nil "~A · ~A" hname (string-upcase top))
        hname)))

(defun book-sort-predicate (sort-by)
  "Return a comparator on book-entry lists (key album year-or-fmt art-name dir-path raw-items)."
  (case sort-by
    (:year
     (lambda (a b)
       (let ((ya (or (parse-integer (third a) :junk-allowed t) 9999))
             (yb (or (parse-integer (third b) :junk-allowed t) 9999)))
         (if (/= ya yb)
             (< ya yb)
             (string-lessp (second a) (second b))))))
    (:tracks
     (lambda (a b)
       (let ((ca (length (sixth a)))
             (cb (length (sixth b))))
         (if (/= ca cb)
             (> ca cb)
             (string-lessp (second a) (second b))))))
    (t
     (lambda (a b)
       (string-lessp (second a) (second b))))))

(defun rebuild-library (ui)
  "Group music:*playlist* into organized Shelves -> Album Books according to
music:*library-group-by*, music:*library-sort-by*, and music:*library-pinned*."
  (let* ((playlist (music:ensure-playlist))
         (tracks (music:playlist-tracks playlist))
         (n (length tracks))
         (group-by music:*library-group-by*)
         (sort-by music:*library-sort-by*)
         (old-active-key (let ((bk (current-book ui))) (and bk (book-key bk))))
         (old-books (make-hash-table :test 'equal)))
    ;; Snapshot existing per-book spring/focus state
    (loop for sh across (ui-shelves ui)
          do (loop for bk across (shelf-books sh)
                   do (setf (gethash (book-key bk) old-books) bk)))
    ;; Group tracks -> shelf-key -> book-key -> items
    (let ((shelf-order '())
          (shelf-map (make-hash-table :test 'equal))
          (book-map (make-hash-table :test 'equal))
          (pinned-bkeys '()))
      (dotimes (idx n)
        (let ((track (aref tracks idx)))
          (multiple-value-bind (artist album year-or-fmt bkey)
              (classify-track-path track)
            (let* ((shelf-label (case group-by
                                  (:folder (track-folder-shelf-label track))
                                  (:album "ALL ALBUMS")
                                  (t artist)))
                   (sh-entry (gethash shelf-label shelf-map)))
              (unless sh-entry
                (setf sh-entry (list shelf-label '())
                      (gethash shelf-label shelf-map) sh-entry)
                (push shelf-label shelf-order))
              (let ((bk-entry (gethash bkey book-map)))
                (unless bk-entry
                  (setf bk-entry (list bkey album year-or-fmt artist
                                       (music:track-path track) '())
                        (gethash bkey book-map) bk-entry)
                  (push bkey (second sh-entry))
                  (when (music:album-pinned-p bkey)
                    (push bkey pinned-bkeys)))
                (push (cons idx track) (sixth bk-entry)))))))
      ;; Sort shelves alphabetically and prepend ★ PINNED shelf if any albums are pinned
      (let* ((ordered-labels (sort (nreverse shelf-order) #'string-lessp))
             (shelf-specs (append
                           (when pinned-bkeys
                             (list (cons "★ PINNED" (nreverse pinned-bkeys))))
                           (loop for lbl in ordered-labels
                                 collect (cons lbl (nreverse (second (gethash lbl shelf-map)))))))
             (shelves (make-array (length shelf-specs)))
             (cmp (book-sort-predicate sort-by))
             (palette-cursor 0))
        (loop for (label . bkeys) in shelf-specs
              for si from 0
              do (let* ((sorted-entries
                          (sort (mapcar (lambda (k) (gethash k book-map)) bkeys) cmp))
                        (books (make-array (length sorted-entries))))
                   (loop for entry in sorted-entries
                         for bi from 0
                         do (destructuring-bind (key album year-or-fmt art-name dir-path raw-items)
                                entry
                              (let* ((ordered-items (reverse raw-items))
                                     (item-vec (make-array (length ordered-items)))
                                     (prev (gethash key old-books))
                                     (pal (palette-for-index (+ palette-cursor bi)))
                                     (item-count (length ordered-items)))
                                (loop for pair in ordered-items
                                      for ti from 0
                                      do (setf (aref item-vec ti)
                                               (make-book-item
                                                :playlist-index (car pair)
                                                :num-str (format nil "~2,'0D" (1+ ti))
                                                :display-title (clean-track-title
                                                                (music:track-title (cdr pair)))
                                                :track (cdr pair))))
                                (let* ((foc (if prev
                                                (clamp (book-focused-idx prev)
                                                       0 (max 0 (1- item-count)))
                                                0))
                                       (spos (if prev
                                                 (clamp (book-scroll-pos prev)
                                                        0.0f0 (float (max 0 (1- item-count)) 0.0f0))
                                                 (float foc 0.0f0)))
                                       (wt (if prev (book-weight prev) (if (zerop bi) 1.75f0 0.14f0))))
                                  (setf (aref books bi)
                                        (make-book-v2
                                         :key key
                                         :roman (roman-numeral (1+ bi))
                                         :name album
                                         :year-or-fmt year-or-fmt
                                         :artist art-name
                                         :dir-path dir-path
                                         :palette pal
                                         :items item-vec
                                         :focused-idx foc
                                         :scroll-pos spos
                                         :weight wt))))))
                   (incf palette-cursor (max 1 (mod (+ (length sorted-entries) 1) 4)))
                   (setf (aref shelves si)
                         (make-shelf :artist label :books books))))
        (setf (ui-shelves ui) shelves
              (ui-library-gen ui) (library-generation-id playlist)
              (ui-static-key ui) nil
              (ui-chamber-base-key ui) nil)
        ;; Restore active shelf/book index
        (let ((found nil))
          (when old-active-key
            (dotimes (si (length shelves))
              (let ((books (shelf-books (aref shelves si))))
                (dotimes (bi (length books))
                  (when (string= old-active-key (book-key (aref books bi)))
                    (setf (ui-shelf-idx ui) si
                          (ui-book-idx ui) bi
                          found t))))))
          (unless found
            (setf (ui-shelf-idx ui) (if (plusp (length shelves))
                                        (clamp (ui-shelf-idx ui) 0 (1- (length shelves)))
                                        0)
                  (ui-book-idx ui) 0))
          (when (zerop (length shelves))
            (setf (ui-book-open ui) nil
                  (ui-open-anim ui) 0.0f0)))
        ;; Queue async cover loading for all books
        (loop for sh across shelves
              do (loop for bk across (shelf-books sh)
                       do (request-book-cover ui bk)))
        (sync-playing-location ui)
        (setf (ui-dirty ui) t)))))

;;; =========================================================================
;;; Async Cover Art Worker
;;; =========================================================================

(defun wake-ui (ui)
  "Wake the Music UI event loop cleanly from background worker threads."
  (let ((fifo (and ui (ui-fifo ui))))
    (when (and fifo (not (ui-closing ui)))
      (ignore-errors (sync:mailbox-send '(:wake) fifo :wait-p nil)))))

(defun cover-worker (ui)
  (let ((lock (ui-cover-lock ui))
        (cvar (ui-cover-cvar ui)))
    (loop
      (sup:with-mutex (lock)
        (sup:condition-wait-for (cvar lock)
          (or (ui-cover-queue ui) (ui-cover-worker-stop ui))))
      (let ((job nil))
        (sup:with-mutex (lock)
          (when (ui-cover-worker-stop ui)
            (return))
          (setf job (pop (ui-cover-queue ui))))
        (when job
          (destructuring-bind (key path art-cols album-name) job
            (let ((surface (handler-case
                               (art:album-cover-surface path 128 128
                                                        :art-cols art-cols
                                                        :album-name album-name)
                             (error () nil))))
              (let ((pushed nil))
                (sup:with-mutex (lock)
                  (remhash key (ui-cover-pending ui))
                  (unless (ui-cover-worker-stop ui)
                    (when surface
                      (push (cons key surface) (ui-cover-results ui))
                      (setf pushed t))))
                (when pushed
                  (wake-ui ui))))))))))

(defun drain-cover-results (ui)
  (let ((results nil))
    (sup:with-mutex ((ui-cover-lock ui))
      (when (ui-cover-results ui)
        (setf results (ui-cover-results ui)
              (ui-cover-results ui) nil)))
    (when results
      (dolist (pair results)
        (setf (gethash (car pair) (ui-cover-map ui)) (cdr pair))
        (remhash (car pair) (ui-blurred-cover-map ui)))
      (setf (ui-static-key ui) nil
            (ui-chamber-base-key ui) nil
            (ui-trans-key ui) nil
            (ui-dirty ui) t))))

(defun book-cover-surface (ui bk)
  (and bk (gethash (book-key bk) (ui-cover-map ui))))

(defun book-blurred-cover-surface (ui bk)
  "Return cached softly-blurred 64x64 cover surface for BK, building it lazily once."
  (when bk
    (let* ((key (book-key bk))
           (bmap (ui-blurred-cover-map ui)))
      (or (gethash key bmap)
          (let ((cov (book-cover-surface ui bk)))
            (when cov
              (let ((blurred (make-blurred-cover-surface cov :size 80 :radius 2 :passes 2)))
                (when blurred
                  (setf (gethash key bmap) blurred))
                blurred)))))))

;;; =========================================================================
;;; Layout & Double Buffer Management
;;; =========================================================================

(defun compute-layout (frame framebuffer)
  (multiple-value-bind (fl fr ft fb) (widgets:frame-size frame)
    (let* ((fw (gui:surface-width framebuffer))
           (fh (gui:surface-height framebuffer))
           (cw (max 1 (- fw fl fr)))
           (ch (max 1 (- fh ft fb))))
      (make-layout :fw fw :fh fh
                   :cx fl :cy ft :cw cw :ch ch
                   :top-h 0))))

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

;;; =========================================================================
;;; Playback Helpers & Actions
;;; =========================================================================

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
    (when (fboundp 'radio-step-station)
      (funcall 'radio-step-station ui 1 :open-focus nil))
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
    (when (fboundp 'radio-step-station)
      (funcall 'radio-step-station ui -1 :open-focus nil))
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
    (when (fboundp 'radio-step-station)
      (funcall 'radio-step-station ui delta :open-focus nil))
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
    (when (fboundp 'invalidate-astrolabe-bg-cache)
      (funcall 'invalidate-astrolabe-bg-cache ui))
    (when (fboundp 'enter-astrolabe-radio)
      (funcall 'enter-astrolabe-radio ui))))

(defun close-radio-mode (ui)
  (when (ui-radio-mode ui)
    (setf (ui-radio-mode ui) nil
          (ui-trans-key ui) nil
          (ui-dirty ui) t)
    (when (> (ui-radio-anim ui) 0.97f0)
      (setf (ui-radio-anim ui) 0.97f0))
    (when (fboundp 'invalidate-astrolabe-bg-cache)
      (funcall 'invalidate-astrolabe-bg-cache ui))))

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
          (ui-vis-preset-count ui) (or (ignore-errors (vis:preset-count)) 0)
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

;;; =========================================================================
;;; Damped Spring Physics & Frame Tick (Pure Immediate single-float, Zero-Cons)
;;; =========================================================================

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
    ;; 1. Fixed-60Hz substeps for 1D shallow-water ripple PDE AND crisp 2nd-order hover springs!
    (loop while (and (>= (ui-spring-accum ui) step-dt) (< steps 3)) do
      (decf (ui-spring-accum ui) step-dt)
      (incf steps))
    (when (> (ui-spring-accum ui) (* 2.0f0 step-dt))
      (setf (ui-spring-accum ui) 0.0f0))
    (let ((hot-liq (or (ui-hover-liquid ui) (eql (ui-dragging ui) :liquid)))
          (shelves (ui-shelves ui)))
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
        ;; Per-shelf book weights & overview hover jelly (w=26.5, zeta=0.40 on hover; stiff zeta=0.98 on album select!)
        (dotimes (si (length shelves))
          (let* ((books (shelf-books (aref shelves si)))
                 (nb (length books)))
            (dotimes (bi nb)
              (let* ((bk (aref books bi))
                     (is-act (and (= si cur-si) (= bi (ui-book-idx ui))))
                     (is-hov (and (= si (ui-hover-shelf ui)) (= bi (ui-hover-book ui))))
                     (is-play (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
                     (target-w (cond (is-act 1.75f0)
                                     (is-hov 0.25f0) ; +0.11 sibling-spine chamber hover breath
                                     (t 0.14f0)))
                     (cur-w (book-weight bk))
                     (wdiff (- target-w cur-w)))
                (declare (type single-float target-w cur-w wdiff))
                (when (or (> (abs wdiff) 0.002f0) (> (abs (book-weight-vel bk)) 0.004f0))
                  (if (= nb 1)
                      (setf (book-weight bk) target-w (book-weight-vel bk) 0.0f0)
                      ;; Stiff critically-damped (w=26, zeta=0.98) when opening/switching an album;
                      ;; crisp jelly spring (w=26.5, zeta=0.40) when hovering sibling spines!
                      (let* ((selecting-p (or is-act (> cur-w 0.42f0)))
                             (w2 (if selecting-p 676.0f0 702.25f0))
                             (d2 (if selecting-p 50.96f0 21.20f0))
                             (acc (- (* w2 wdiff) (* d2 (book-weight-vel bk))))
                             (nv (+ (book-weight-vel bk) (* acc step-dt)))
                             (nw (max 0.05f0 (+ cur-w (* nv step-dt)))))
                        (declare (type single-float w2 d2 acc nv nw))
                        (if (and (< (abs (- target-w nw)) 0.003f0) (< (abs nv) 0.015f0))
                            (setf (book-weight bk) target-w (book-weight-vel bk) 0.0f0)
                            (setf (book-weight bk) nw (book-weight-vel bk) nv))
                        (setf moved t)
                        (when (= si cur-si)
                          (setf shell-moved t)))))
                ;; Crisp jelly spring on Bookcase Overview hover lift (w=26.5, zeta=0.40, 0px neighbor parting!)
                (let* ((l-target (cond (is-hov 1.0f0) (is-play 0.30f0) (t 0.0f0)))
                       (cur-l (book-hover-lift bk))
                       (cur-lv (book-hover-vel bk))
                       (ldiff (- l-target cur-l)))
                  (declare (type single-float l-target cur-l cur-lv ldiff))
                  (when (or (> (abs ldiff) 0.004f0) (> (abs cur-lv) 0.010f0))
                    (let* ((acc (- (* 702.25f0 ldiff) (* 21.20f0 cur-lv))) ; w=26.5, zeta=0.40
                           (nv (+ cur-lv (* acc step-dt)))
                           (nl (+ cur-l (* nv step-dt))))
                      (declare (type single-float acc nv nl))
                      (if (and (< (abs (- l-target nl)) 0.004f0) (< (abs nv) 0.015f0))
                          (setf (book-hover-lift bk) l-target (book-hover-vel bk) 0.0f0)
                          (setf (book-hover-lift bk) nl (book-hover-vel bk) nv))
                      (setf moved t)
                      (when (< (ui-open-anim ui) 0.5f0)
                        (setf shell-moved t)))))))))))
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
           (d84 (expt 0.84f0 s)))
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
      ;; Bounded monotonic track metro glide (critically-damped, ZERO backward bounce!)
      (let ((shelves (ui-shelves ui)))
        (dotimes (si (length shelves))
          (let ((books (shelf-books (aref shelves si))))
            (dotimes (bi (length books))
              (let* ((bk (aref books bi))
                     (t-target (float (book-focused-idx bk) 0.0f0))
                     (tdiff (- t-target (book-scroll-pos bk))))
                (declare (type single-float t-target tdiff))
                (when (> (abs tdiff) 0.004f0)
                  (let ((np (+ (book-scroll-pos bk) (* tdiff a26))))
                    (declare (type single-float np))
                    (if (< (abs (- t-target np)) 0.006f0)
                        (setf (book-scroll-pos bk) t-target (book-scroll-vel bk) 0.0f0)
                        (setf (book-scroll-pos bk) np (book-scroll-vel bk) 0.0f0))
                    (setf moved t))))))))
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
      ;; Smooth continuous downward-scrolling left-edge upright vertical marquee (36 px/sec, pauses on hover!)
      (when (and (not (ui-radio-mode ui))
                 (< (ui-radio-anim ui) 0.05f0)
                 (not (ui-folders-mode ui))
                 (not (ui-mini-mode ui))
                 (not (ui-vis-mode ui))
                 (< (ui-open-anim ui) 0.05f0)
                 (not (eql (ui-hover-kind ui) :jump-playing))
                 (or playing-p (music:radio-active-p) (playing-item ui)))
        (incf (ui-marquee-offset ui) (* 36.0f0 cdt))))
    (values moved shell-moved)))

(defun update-smooth-fraction (ui dt playing-p now)
  "Maintain a butter-smooth subpixel playback fraction by dead-reckoning between
Harmony's 10..40ms chunk updates and low-pass filtering out chunk arrival jitter."
  (declare (type single-float dt))
  (let ((fx (ensure-ui-fx ui))
        (scrubbing (member (ui-dragging ui) '(:liquid :vis-seek :mini-seek))))
    (cond
      (scrubbing
       (setf (ui-fx-v2-smooth-frac fx) (clamp (or (ui-seek-preview ui) 0.0f0) 0.0f0 1.0f0)))
      (t
       (multiple-value-bind (pos-frames total-frames rate) (music:playback-position)
         (let ((voice music:*voice*))
           (cond
             ((and voice (numberp total-frames) (plusp total-frames) (numberp rate) (plusp rate))
              (let* ((total-sec (/ (float total-frames 0.0f0) (float rate 0.0f0)))
                     (raw-sec (/ (float pos-frames 0.0f0) (float rate 0.0f0)))
                     (raw-frac (clamp (/ raw-sec (max 0.001f0 total-sec)) 0.0f0 1.0f0))
                     (voice-changed (not (eq voice (ui-fx-v2-anchor-voice fx))))
                     (jumped (or (< pos-frames (ui-fx-v2-anchor-pos fx))
                                 (> (abs (- pos-frames (ui-fx-v2-anchor-pos fx))) rate))))
                (cond
                  ((or voice-changed jumped (< (ui-fx-v2-anchor-pos fx) 0))
                   (when voice-changed
                     (reset-liquid-sim (ui-fx-liquid-sim fx)))
                   (setf (ui-fx-v2-anchor-voice fx) voice
                         (ui-fx-v2-anchor-pos fx) pos-frames
                         (ui-fx-v2-anchor-ticks fx) now
                         (ui-fx-v2-smooth-frac fx) raw-frac))
                  (t
                   (when (/= pos-frames (ui-fx-v2-anchor-pos fx))
                     (setf (ui-fx-v2-anchor-pos fx) pos-frames
                           (ui-fx-v2-anchor-ticks fx) now))
                   (let* ((elapsed (if playing-p
                                       (clamp (/ (float (- now (ui-fx-v2-anchor-ticks fx)) 0.0f0)
                                                 #.(float internal-time-units-per-second 0.0f0))
                                              0.0f0 0.12f0)
                                       0.0f0))
                          (est-sec (+ (/ (float (ui-fx-v2-anchor-pos fx) 0.0f0) (float rate 0.0f0))
                                      elapsed))
                          (target-frac (clamp (/ est-sec (max 0.001f0 total-sec)) 0.0f0 1.0f0))
                          (cur (ui-fx-v2-smooth-frac fx))
                          (diff (- target-frac cur)))
                     (if (> (abs diff) 0.03f0)
                         (setf (ui-fx-v2-smooth-frac fx) target-frac)
                         (let ((slew (clamp (* dt 10.0f0) 0.02f0 0.35f0)))
                           ;; Never slide backwards during normal forward playback!
                           (if (and playing-p (< diff 0.0f0) (> diff -0.015f0))
                               cur
                               (setf (ui-fx-v2-smooth-frac fx)
                                     (clamp (+ cur (* diff slew)) 0.0f0 1.0f0))))))))))
             (t
              (setf (ui-fx-v2-anchor-voice fx) nil
                    (ui-fx-v2-anchor-pos fx) -1
                    (ui-fx-v2-anchor-ticks fx) now
                    (ui-fx-v2-smooth-frac fx) 0.0f0)))))))))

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
                (marquee-alive (and (not (ui-radio-mode ui))
                                    (< (ui-radio-anim ui) 0.05f0)
                                    (not (ui-folders-mode ui))
                                    (not (ui-mini-mode ui))
                                    (not (ui-vis-mode ui))
                                    (< (ui-open-anim ui) 0.05f0)
                                    (not (eql (ui-hover-kind ui) :jump-playing))
                                    (or playing-p (music:radio-active-p) (playing-item ui)))))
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
                 (not (ui-vis-mode ui))
                 (fboundp 'tick-astrolabe-radio))
        (when (funcall 'tick-astrolabe-radio ui dt playing-p)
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

;;; =========================================================================
;;; Drawing: Chrome-Free Bookcase Overlays (Wedge, Marquee, Crest, Dock, Glyphs)
;;; =========================================================================

(defun draw-mode-wedge (ui surface w h)
  "Single unified bottom-left osu!stream 45-degree corner wedge across all views:
- Astrolabe Radio / Iris Transition / Shelves while Radio live: luminous Moonstone Silver glass
- Folders Manager: Cathedral Gold
- Bookcase / Chamber: Album Accent (contrast-aware arrow)."
  (let* ((wz (px 56))
         (hov (eql (ui-hover-kind ui) :wedge))
         (radio-silver-p (or (ui-radio-mode ui)
                             (> (ui-radio-anim ui) 0.12f0)
                             (and (not (ui-folders-mode ui))
                                  (not (ui-book-open ui))
                                  (< (ui-open-anim ui) 0.5f0)
                                  (music:radio-active-p)))))
    (cond
      (radio-silver-p
       (let ((dir (if (or (ui-radio-mode ui) (> (ui-radio-anim ui) 0.12f0)) :left :right)))
         (draw-corner-wedge surface w h wz
                            246 250 255 148 164 190
                            255 255 255 210
                            10 18 34
                            :dir dir :etched-arc-p t :hover-p hov :min-alpha 122)))
      ((ui-folders-mode ui)
       (draw-corner-wedge surface w h wz
                          245 196 76 130 92 20
                          255 235 176 190
                          10 15 12
                          :dir :left :etched-arc-p nil :hover-p hov :min-alpha 112))
      (t
       (let* ((pal (active-or-playing-palette ui))
              (argb (book-palette-accent-rgb pal))
              (er (first (book-palette-edge-rgb pal)))
              (eg (second (book-palette-edge-rgb pal)))
              (eb (third (book-palette-edge-rgb pal)))
              (r0 (first argb)) (g0 (second argb)) (b0 (third argb))
              (r1 (max 10 (truncate (* r0 54) 100)))
              (g1 (max 10 (truncate (* g0 54) 100)))
              (b1 (max 10 (truncate (* b0 54) 100)))
              (light-p (light-accent-p pal))
              (ar (if light-p 10 255))
              (ag (if light-p 15 255))
              (ab (if light-p 12 255))
              (dir (if (ui-book-open ui) :left :right)))
         (draw-corner-wedge surface w h wz
                            r0 g0 b0 r1 g1 b1
                            er eg eb 190
                            ar ag ab
                            :dir dir :etched-arc-p nil :hover-p hov :min-alpha 112))))
    (push-hit ui :wedge nil 0 (- h wz) wz wz)))

(defun draw-mini-vis-glyphs (ui surface w h &key dark-txt)
  "Consistent zero-padding bottom right-center micro-glyph pair across ALL views:
shrinking-box icon (MINI) + crisp bold letter V (VIS), plus quiet Repeat/Shuffle indicators ONLY when active."
  (let* ((fonts (ui-fonts ui))
         (gx (round (* (float w 0.0f0) 0.60f0)))
         (gy (- h (px 20)))
         (hov-m (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :mini)))
         (hov-v (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :vis)))
         (box-sz (px 12))
         (in-sz (px 6))
         (mx (- gx (px 18)))
         (vx (+ gx (px 6)))
         (m-col (cond
                  ((ui-mini-mode ui) *c-gold-bright*)
                  (hov-m (if dark-txt *c-ivory-ink* *c-white*))
                  (dark-txt (make-colour-octets 13 46 34 155))
                  (t (make-colour-octets 235 242 255 148))))
         (v-col (cond
                  ((ui-vis-mode ui) *c-gold-bright*)
                  (hov-v (if dark-txt *c-ivory-ink* *c-white*))
                  (dark-txt (make-colour-octets 13 46 34 155))
                  (t (make-colour-octets 235 242 255 148)))))
    ;; MINI: crisp shrinking-box icon (outer outline + filled bottom-right pocket + inward diagonal arrow)
    (stroke-rect surface mx gy box-sz box-sz m-col 1)
    (fill-rect surface (+ mx (- box-sz in-sz)) (+ gy (- box-sz in-sz)) in-sz in-sz m-col)
    (let ((lr (if dark-txt 13 235))
          (lg (if dark-txt 46 242))
          (lb (if dark-txt 34 255))
          (la (if hov-m 245 155)))
      (draw-line-aa surface (+ mx (px 2)) (+ gy (px 2))
                    (+ mx (px 5)) (+ gy (px 5)) lr lg lb la 1.15f0))
    (push-hit ui :top-btn :mini (- mx (px 4)) (- gy (px 4)) (+ box-sz (px 8)) (+ box-sz (px 8)))
    ;; VIS: crisp bold letter V
    (draw-text surface vx (- gy (px 1)) "V" (fonts-mono-bold fonts) v-col)
    (push-hit ui :top-btn :vis (- vx (px 4)) (- gy (px 4)) (px 18) (+ box-sz (px 8)))
    ;; Minimal persistent Repeat / Shuffle badges (STRICTLY invisible when off — zero UI bloat!)
    ;; Laid out LEFT of MINI into the wide open center-left margin so they NEVER collide with [BY: ARTIST]!
    (when (and (not (ui-radio-mode ui)) music::*playlist*)
      (let* ((pl music::*playlist*)
             (rep (music:playlist-repeat pl))
             (shuf (music:playlist-shuffle pl))
             (pal (active-or-playing-palette ui))
             (argb (book-palette-accent-rgb pal))
             (rx (- mx (px 14))))
        (when shuf
          (let* ((hov-s (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :shuffle)))
                 (tw (font:string-display-width "SHF" (fonts-small-bold fonts)))
                 (bx (- rx tw)))
            (draw-text surface bx gy "SHF" (fonts-small-bold fonts)
                       (if hov-s
                           (if dark-txt *c-ivory-ink* *c-white*)
                           (make-colour-octets (first argb) (second argb) (third argb) 195)))
            (push-hit ui :top-btn :shuffle (- bx (px 3)) (- gy (px 3)) (+ tw (px 6)) (+ box-sz (px 6)))
            (setf rx (- bx (px 10)))))
        (when (and rep (not (eq rep :none)))
          (let* ((lbl (if (eq rep :one) "RPT1" "RPT"))
                 (hov-r (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :repeat)))
                 (tw (font:string-display-width lbl (fonts-small-bold fonts)))
                 (bx (- rx tw)))
            (draw-text surface bx gy lbl (fonts-small-bold fonts)
                       (if hov-r
                           (if dark-txt *c-ivory-ink* *c-white*)
                           (make-colour-octets (first argb) (second argb) (third argb) 195)))
            (push-hit ui :top-btn :repeat (- bx (px 3)) (- gy (px 3)) (+ tw (px 6)) (+ box-sz (px 6)))))))))

(defun draw-shelves-dock (ui surface w h)
  "Shelves-only always-open bottom-right strip (NO submenu):
BY:... | SORT:... | fixed-slot 2-tone soft-pink vinyl<->spine morpher | + Library button."
  (let* ((fonts (ui-fonts ui))
         (rx (- w (px 42))) ; clear right-edge seismograph
         (bot (- h (px 10)))
         (gap (px 8))
         (plus-sz (px 32))
         (slot-sz (px 34))
         (wh-h (px 24))
         (wh-y (- bot (truncate (+ plus-sz wh-h) 2))))
    ;; 1. Far right: crisp [+] Library Folders & Drives button
    (decf rx plus-sz)
    (let* ((py (- bot plus-sz))
           (hov (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :folders)))
           (bg (if hov (make-colour-octets 28 42 36 242) (make-colour-octets 14 22 19 218)))
           (bdr (if hov (make-colour-octets 245 196 76 205) (make-colour-octets 245 196 76 96)))
           (fg (if hov *c-white* (make-colour-octets 245 230 196 245)))
           (cx (+ rx (truncate plus-sz 2)))
           (cy (+ py (truncate plus-sz 2)))
           (arm (px 6))
           (th (max 2 (px 2))))
      (fill-rect surface (+ rx 2) (+ py 2) plus-sz plus-sz (make-colour-octets 0 0 0 92))
      (fill-rect surface rx py plus-sz plus-sz bg)
      (stroke-rect surface rx py plus-sz plus-sz bdr 1)
      (fill-rect surface (- cx arm) (- cy (truncate th 2)) (* 2 arm) th fg)
      (fill-rect surface (- cx (truncate th 2)) (- cy arm) th (* 2 arm) fg)
      (push-hit ui :top-btn :folders rx py plus-sz plus-sz))
    ;; 2. Fixed-slot zero-reflow 2-tone soft-pink Morpher (#E5C3CE base + #8F5F72 darker shade)
    ;;    32x32 Vinyl Disk (when in Spines -> next: Covers) <-> 12x32 Slender Lisp Spine (when in Covers -> next: Spines)
    (decf rx (+ gap slot-sz))
    (let* ((sy (- bot plus-sz))
           (hov (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :ov-mode)))
           (m (clamp (ui-morph-anim ui) 0.0f0 1.0f0)) ; 0.0 = 32x32 square, 1.0 = 12x32 spine
           (cur-w (max (px 12) (round (+ (* (- 1.0f0 m) (float (px 32) 0.0f0))
                                         (* m (float (px 12) 0.0f0))))))
           (cur-h (px 32))
           (mx (+ rx (truncate (- slot-sz cur-w) 2)))
           (my (if hov (1- sy) sy))
           (base-r (if hov 237 229)) (base-g (if hov 208 195)) (base-b (if hov 218 206))
           (bdr-col (if hov (make-colour-octets 250 236 241 255) (make-colour-octets 240 215 224 255)))
           (base-col (make-colour-octets base-r base-g base-b 255))
           (shade-r 143) (shade-g 95) (shade-b 114))
      (fill-rect surface (+ mx 2) (+ my 2) cur-w cur-h (make-colour-octets 0 0 0 110))
      (fill-rect surface mx my cur-w cur-h base-col)
      (stroke-rect surface mx my cur-w cur-h bdr-col 1)
      ;; Vinyl disk fades smoothly out as shape narrows; 3 Lisp spine ribs fade smoothly in!
      (let ((vinyl-a (round (* (max 0.0f0 (- 1.0f0 (* m 1.8f0))) 255.0f0)))
            (spine-a (round (* (max 0.0f0 (min 1.0f0 (* (- m 0.35f0) 1.6f0))) 255.0f0))))
        (when (> vinyl-a 6)
          (let ((dcx (+ mx (truncate cur-w 2)))
                (dcy (+ my (truncate cur-h 2))))
            (fill-circle surface dcx dcy (float (px 11) 0.0f0) shade-r shade-g shade-b vinyl-a)
            (fill-circle surface dcx dcy (float (px 3) 0.0f0) base-r base-g base-b vinyl-a)))
        (when (> spine-a 6)
          (let ((rib-col (make-colour-octets shade-r shade-g shade-b spine-a))
                (rib-h (max 2 (px 2))))
            (fill-rect surface (+ mx 1) (+ my (px 4)) (max 1 (- cur-w 2)) rib-h rib-col)
            (fill-rect surface (+ mx 1) (+ my (px 11)) (max 1 (- cur-w 2)) rib-h rib-col)
            (fill-rect surface (+ mx 1) (+ my (- cur-h (px 5))) (max 1 (- cur-w 2)) rib-h rib-col))))
      (push-hit ui :top-btn :ov-mode rx (- sy (px 2)) slot-sz (+ plus-sz (px 4))))
    ;; 3. Whisper buttons: SORT & BY (sharp 1px corners, zero reflow!)
    (let* ((srt-lbl (ecase music:*library-sort-by*
                      (:name "SORT: A-Z")
                      (:year "SORT: YEAR")
                      (:tracks "SORT: TRACKS")))
           (srt-w (max (px 68) (+ (font:string-display-width srt-lbl (fonts-small-bold fonts)) (px 14))))
           (grp-lbl (ecase music:*library-group-by*
                      (:artist "BY: ARTIST")
                      (:folder "BY: FOLDER")
                      (:album "BY: ALBUM")))
           (grp-w (max (px 70) (+ (font:string-display-width grp-lbl (fonts-small-bold fonts)) (px 14)))))
      (flet ((whisper-btn (id bx bw lbl active-p)
               (let ((hov (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) id))))
                 (fill-rect surface bx wh-y bw wh-h
                            (cond (hov (make-colour-octets 24 34 29 236))
                                  (active-p (make-colour-octets 36 28 12 220))
                                  (t (make-colour-octets 10 16 14 192))))
                 (stroke-rect surface bx wh-y bw wh-h
                              (cond (hov (make-colour-octets 245 196 76 160))
                                    (active-p *c-gold-dim*)
                                    (t (make-colour-octets 255 255 255 38)))
                              1)
                 (draw-text-centered surface bx wh-y bw wh-h lbl (fonts-small-bold fonts)
                                     (cond (hov *c-white*)
                                           (active-p *c-gold-bright*)
                                           (t *c-white-soft*)))
                 (push-hit ui :top-btn id bx wh-y bw wh-h))))
        (decf rx (+ gap srt-w))
        (whisper-btn :sort-by rx srt-w srt-lbl (not (eql music:*library-sort-by* :name)))
        (decf rx (+ (px 6) grp-w))
        (whisper-btn :group-by rx grp-w grp-lbl (not (eql music:*library-group-by* :artist)))))))

(defun draw-left-marquee (ui surface h)
  "Shelves-only left-edge vertical rail with UPRIGHT (+90deg CW) text scrolling DOWNWARD.
Pauses on hover; clicking jumps straight to the currently playing Album Chamber (or live Radio Focus)."
  (let* ((fonts (ui-fonts ui))
         (rail-w (px 24))
         (rail-h (max (px 40) (- h (px 66))))
         (hov (eql (ui-hover-kind ui) :jump-playing))
         (radio-st (and (music:radio-active-p) radio:*active-station*))
         (p-item (playing-item ui))
         (p-bk (playing-book ui))
         (pal (active-or-playing-palette ui))
         (argb (if radio-st (radio:radio-station-tint radio-st) (book-palette-accent-rgb pal)))
         (mkey (cond
                 (radio-st (list :r (radio:radio-station-url radio-st) (radio:radio-station-icy radio-st)))
                 ((and p-item p-bk) (list :t (book-item-display-title p-item) (book-name p-bk)))
                 (t :idle)))
         (text (if (equal mkey (ui-marquee-key ui))
                   (ui-marquee-str ui)
                   (let ((s (cond
                              (radio-st
                               (format nil "◆ ~A  ·  ~A"
                                       (radio:radio-station-name radio-st)
                                       (radio:radio-station-icy radio-st)))
                              ((and p-item p-bk)
                               (format nil "◆ ~A  ·  ~A"
                                       (book-item-display-title p-item)
                                       (book-name p-bk)))
                              (t "◆ CATHEDRAL BOOKCASE"))))
                     (setf (ui-marquee-key ui) mkey
                           (ui-marquee-str ui) s)
                     s)))
         (col (cond
                (hov *c-white*)
                (radio-st (make-colour-octets (first argb) (second argb) (third argb) 235))
                (p-item *c-white-soft*)
                (t *c-white-mute*))))
    ;; Subtle dark translucent rail gradient + fine hairline right border
    (if hov
        (blend-hgrad surface 0 0 rail-w rail-h 16 26 22 242 18 28 24 195)
        (blend-hgrad surface 0 0 rail-w rail-h 6 10 9 228 10 16 14 96))
    (fill-rect surface (1- rail-w) 0 1 rail-h
               (if hov (make-colour-octets 245 196 76 155)
                   (if radio-st (make-colour-octets (first argb) (second argb) (third argb) 78)
                       (make-colour-octets 245 196 76 58))))
    ;; Tile upright +90deg CW text scrolling UPWARD seamlessly (natural top-to-bottom reading order!)
    (let* ((entry (vertical-text-cw-surface text (fonts-small-bold fonts) col))
           (text-len (max (px 40) (cdr entry)))
           (gap (px 32))
           (tile-h (+ text-len gap))
           (wrap-span (* 8.0f0 (float tile-h 0.0f0)))
           (raw-off (ui-marquee-offset ui)))
      (when (>= raw-off wrap-span)
        (setf raw-off (- raw-off wrap-span)
              (ui-marquee-offset ui) raw-off))
      (let ((off (mod (floor raw-off) tile-h))
            (cx (truncate rail-w 2)))
        (loop for y from (- off) below rail-h by tile-h do
          (draw-vertical-text-cw-clipped surface cx y text (fonts-small-bold fonts) col
                                         0 0 rail-w rail-h))))
    ;; Soft 14px top & bottom vignette fades so letters enter & exit gracefully (never hard-chopped!)
    (let ((fade-h (min (px 14) (truncate rail-h 3)))
          (fr (if hov 16 6))
          (fg (if hov 26 10))
          (fb (if hov 22 9)))
      (blend-vgrad-3 surface 0 0 (1- rail-w) fade-h fr fg fb 235 90 0.5f0 0)
      (blend-vgrad-3 surface 0 (- rail-h fade-h) (1- rail-w) fade-h fr fg fb 0 90 0.5f0 235))
    (push-hit ui :jump-playing nil 0 0 rail-w rail-h)))

(defun draw-radio-crest (ui surface w)
  "Shelves-only top-center curved Moonstone Silver Astrolabe Crest (NO cartoon antenna!).
Peeks gently from the top edge; swells smoothly on hover; clicks open Astrolabe Iris Radio."
  (let* ((fonts (ui-fonts ui))
         (ch (clamp (ui-crest-hover ui) 0.0f0 1.0f0))
         (cx (truncate w 2))
         (peek (+ (px 19) (round (* ch (px 7)))))
         (half-w (+ (px 64) (round (* ch (px 14)))))
         (rad (round (/ (+ (* half-w half-w) (* peek peek)) (max 1 (* 2 peek)))))
         (arc-cy (- peek rad))
         (radio-live (and (music:radio-active-p) radio:*active-station*))
         (dp1d (the (simple-array (unsigned-byte 32) (*))
                    (mezzano.internals::%complex-array-storage (gui:surface-pixels surface))))
         (sw (gui:surface-width surface))
         (sh (gui:surface-height surface))
         (r2 (float (* rad rad) 0.0f0))
         (fill-a (+ 165 (round (* ch 55)))))
    ;; Fill curved concave top crescent cleanly via scanlines
    (loop for py fixnum from 0 below (min sh peek)
          for dy single-float = (- (float py 0.0f0) (float arc-cy 0.0f0))
          for rem single-float = (- r2 (* dy dy))
          when (> rem 0.0f0)
            do (let* ((dx (the fixnum (truncate (sqrt rem))))
                      (x0 (max 0 (- cx dx)))
                      (x1 (min sw (+ cx dx)))
                      (span (- x1 x0)))
                 (when (plusp span)
                   (mezzano.gui::%bitset-blend-line
                    dp1d (+ (* py sw) x0) span (pack-argb 10 18 38 fill-a)))))
    ;; Crisp Moonstone Silver curved rim (use ATAN+SQRT instead of ASIN for Mezzano compatibility!)
    (let* ((sv (min 0.99f0 (/ (float half-w 0.0f0) (float (max 1 rad) 0.0f0))))
           (ang-half (atan sv (sqrt (max 1.0f-6 (- 1.0f0 (* sv sv))))))
           (mid-a #.(float (/ pi 2.0d0) 0.0f0)))
      (draw-arc-aa surface cx arc-cy (float rad 0.0f0)
                   (- mid-a ang-half) (+ mid-a ang-half)
                   232 239 250 (+ 115 (round (* ch 115)))
                   :thick (if (> ch 0.2f0) 1.4f0 1.0f0) :step-px 5.0f0))
    ;; Subtle diamond + RADIO / live station code label
    (let* ((lbl (if radio-live
                    (format nil "RADIO · ~A" (radio:radio-station-code radio-live))
                    "RADIO"))
           (ty (max 2 (- peek (font:line-height (fonts-small-bold fonts)) (px 3))))
           (tw (font:string-display-width lbl (fonts-small-bold fonts))))
      (fill-diamond surface (- cx (truncate tw 2) (px 7)) (+ ty (px 5)) (px 3)
                    (if radio-live 108 232) (if radio-live 232 239) (if radio-live 255 250)
                    (+ 180 (round (* ch 75))))
      (draw-text surface (+ cx (px 3)) ty lbl (fonts-small-bold fonts)
                 (if (or (> ch 0.2f0) radio-live)
                     (make-colour-octets 232 239 250 255)
                     (make-colour-octets 205 222 250 185))
                 :align :center))
    (push-hit ui :open-radio nil (- cx half-w (px 8)) 0 (+ (* 2 half-w) (px 16)) (+ peek (px 8)))))

(defun draw-floating-toast (ui surface w h &key (offset-bot 0))
  "Quiet ephemeral floating status toast (zero top bar!)."
  (when (ui-message ui)
    (let* ((fonts (ui-fonts ui))
           (max-w (max (px 120) (truncate w 2)))
           (msg (fit-text (ui-message ui) (fonts-small-bold fonts) max-w))
           (tw (font:string-display-width msg (fonts-small-bold fonts)))
           (pw (+ tw (px 16)))
           (ph (px 20))
           (rx (- w (px 44) pw))
           (ry (- h (px 10) offset-bot ph)))
      (fill-rect surface rx ry pw ph (make-colour-octets 8 13 18 218))
      (stroke-rect surface rx ry pw ph
                   (if (ui-message-error-p ui) *c-error* *c-gold-dim*) 1)
      (draw-text-centered surface rx ry pw ph msg (fonts-small-bold fonts)
                          (if (ui-message-error-p ui) *c-error* *c-gold-bright*)))))

(defun draw-bookcase-chrome (ui surface w h &key (draw-marquee t) (draw-crest t) (draw-dock t))
  "Composite all chrome-free Bookcase Shelves overlays in strict hit priority order."
  (when draw-marquee (draw-left-marquee ui surface h))
  (when draw-crest (draw-radio-crest ui surface w))
  (when draw-dock (draw-shelves-dock ui surface w h))
  (draw-mini-vis-glyphs ui surface w h)
  (draw-mode-wedge ui surface w h)
  (draw-floating-toast ui surface w h :offset-bot (if draw-dock (px 40) 0)))

;;; =========================================================================
;;; Drawing: State 1 — Multi-Shelf Bookcase Overview (Spines & Square Covers)
;;; =========================================================================

(defun draw-cover-art-tile (ui surface bk x y w h &optional clip-x clip-y clip-w clip-h)
  "Draw album cover for BK into (X,Y,W,H): loaded real cover or instant Cathedral fallback."
  (let ((cov (book-cover-surface ui bk)))
    (if cov
        (blit-surface-scaled cov surface x y w h clip-x clip-y clip-w clip-h)
        ;; Instant Cathedral geometric fallback before worker completes
        (let* ((pal (book-palette bk))
               (cols (book-palette-art-cols pal))
               (c0 (first cols)) (c1 (second cols)) (ca (third cols)))
          (fill-vgrad surface x y w h
                      (first c0) (second c0) (third c0)
                      (first c1) (second c1) (third c1))
          (let* ((cx (+ x (truncate w 2)))
                 (cy (+ y (truncate h 2)))
                 (r (max 3 (truncate (min w h) 4))))
            (fill-diamond surface cx cy r (first ca) (second ca) (third ca) 110)
            (stroke-rect surface (- cx r) (- cy r) (* 2 r) (* 2 r)
                         (apply #'make-colour-octets ca) 1))))))

(defun draw-empty-bookcase (ui surface top-y w h)
  (let* ((fonts (ui-fonts ui))
         (cx (truncate w 2))
         (mid-y (+ top-y (truncate h 2)))
         (plank-h (px 10)))
    (fill-vgrad surface 0 top-y w h 11 18 15 6 9 8)
    ;; Recessed shelf bay
    (blend-vgrad surface (px 16) (+ top-y (px 24)) (- w (px 32)) (- h (px 56))
                 0 0 0 115 12 22 18 45)
    ;; Walnut & brass shelf plank
    (fill-vgrad-3 surface (px 10) (- (+ top-y h) (px 32)) (- w (px 20)) plank-h
                  158 120 50 62 45 19 0.28 18 14 7)
    ;; Carved notice + buttons
    (fill-diamond surface cx (- mid-y (px 46)) (px 10) 245 196 76 230)
    (draw-text surface cx (- mid-y (px 24))
               "THE CATHEDRAL BOOKCASE" (fonts-title-xl fonts) *c-white* :align :center)
    (draw-text surface cx (+ mid-y (px 2))
               "Add a music folder from LOCAL or a mounted ext2/FAT32 USB drive"
               (fonts-body fonts) *c-white-mute* :align :center)
    (let* ((bw (px 156)) (bh (px 28)) (gap (px 14))
           (bx0 (- cx bw (truncate gap 2)))
           (bx1 (+ cx (truncate gap 2)))
           (by (+ mid-y (px 30))))
      (let ((h1 (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :folders)))
            (h2 (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :scan))))
        (fill-rect surface bx0 by bw bh (if h1 *c-btn-active* *c-btn-bg*))
        (stroke-rect surface bx0 by bw bh *c-gold* 1)
        (draw-text-centered surface bx0 by bw bh "+ ADD MUSIC FOLDERS" (fonts-small-bold fonts) *c-gold-bright*)
        (push-hit ui :top-btn :folders bx0 by bw bh)
        (fill-rect surface bx1 by bw bh (if h2 *c-btn-hover* *c-btn-bg*))
        (stroke-rect surface bx1 by bw bh *c-border-soft* 1)
        (draw-text-centered surface bx1 by bw bh "↻ RESCAN LIBRARY" (fonts-small-bold fonts) *c-white*)
        (push-hit ui :top-btn :scan bx1 by bw bh)))))

;;; =========================================================================
;;; Drawing: In-App Music Library Folders & Live Drives Manager
;;; =========================================================================

(defun draw-folders-manager (ui surface top-y w h)
  "Draw the two-column Cathedral Library Folders & Live Drives Browser."
  (let* ((fonts (ui-fonts ui))
         (pad (px 14))
         (gap (px 12))
         (left-w (max (px 220) (truncate (* (- w (* 2 pad) gap) 44) 100)))
         (right-w (max (px 240) (- w (* 2 pad) gap left-w)))
         (lx pad)
         (rx (+ lx left-w gap))
         (py (+ top-y (px 10)))
         (ph (max (px 120) (- h (px 20)))))
    ;; Cathedral deep emerald background
    (fill-vgrad surface 0 top-y w h 11 18 15 6 9 8)
    ;; --- LEFT PANEL: CONFIGURED LIBRARY FOLDERS ---
    (fill-rect surface lx py left-w ph (make-colour-octets 12 20 17 255))
    (stroke-rect surface lx py left-w ph *c-gold-dim* 1)
    (fill-rect surface lx py left-w (px 28) (make-colour-octets 18 30 25 255))
    (fill-rect surface lx (+ py (px 28)) left-w 1 *c-topbar-line*)
    (draw-text surface (+ lx (px 10)) (+ py (px 8))
               (format nil "LIBRARY FOLDERS (~D)" (length music:*library-folders*))
               (fonts-small-bold fonts) *c-gold-bright*)
    ;; Configured folder rows
    (let* ((list-y (+ py (px 36)))
           (list-h (max (px 40) (- ph (px 94))))
           (row-h (px 30))
           (max-vis (max 1 (truncate list-h row-h)))
           (folders music:*library-folders*)
           (nf (length folders))
           (max-scr (max 0 (- nf max-vis)))
           (scr (clamp (ui-folders-scroll ui) 0 max-scr)))
      (setf (ui-folders-scroll ui) scr)
      (if (zerop nf)
          (draw-text surface (+ lx (px 12)) (+ list-y (px 12))
                     "No folders configured yet — pick a drive →"
                     (fonts-small fonts) *c-white-mute*)
          (loop for idx from scr below (min nf (+ scr max-vis))
                for vis-i from 0
                for folder = (nth idx folders)
                for ry = (+ list-y (* vis-i row-h))
                for mounted = (let ((ht (ui-folder-mounted-map ui)))
                                (if ht
                                    (gethash (music:library-folder-key folder) ht t)
                                    t))
                for lbl = (namestring (music:directory-pathname folder))
                for rem-w = (px 24)
                for rem-x = (- (+ lx left-w) (px 8) rem-w)
                for hov-rem = (and (eql (ui-hover-kind ui) :folder-remove)
                                   (equal (ui-hover-data ui) folder))
                do (fill-rect surface (+ lx (px 6)) ry (- left-w (px 12)) (- row-h (px 3))
                              (if mounted
                                  (make-colour-octets 18 29 24 255)
                                  (make-colour-octets 32 16 18 255)))
                   (stroke-rect surface (+ lx (px 6)) ry (- left-w (px 12)) (- row-h (px 3))
                                *c-border-soft* 1)
                   ;; Status diamond: green when mounted, muted red when offline
                   (fill-diamond surface (+ lx (px 15)) (+ ry (truncate (- row-h (px 3)) 2)) (px 3)
                                 (if mounted 18 220) (if mounted 224 80) (if mounted 136 90) 255)
                   (draw-text-clipped surface (+ lx (px 24)) (+ ry (px 7))
                                      (fit-text lbl (fonts-mono fonts) (max (px 40) (- left-w (px 68))))
                                      (fonts-mono fonts)
                                      (if mounted *c-white* *c-white-mute*)
                                      (+ lx (px 22)) ry (- left-w (px 58)) row-h)
                   ;; Remove [✕] button
                   (fill-rect surface rem-x (+ ry (px 3)) rem-w (- row-h (px 9))
                              (if hov-rem (make-colour-octets 120 30 40 255) *c-btn-bg*))
                   (stroke-rect surface rem-x (+ ry (px 3)) rem-w (- row-h (px 9))
                                (if hov-rem *c-error* *c-border-soft*) 1)
                   (draw-text-centered surface rem-x (+ ry (px 3)) rem-w (- row-h (px 9))
                                       "✕" (fonts-small-bold fonts)
                                       (if hov-rem *c-white* *c-white-mute*))
                   (push-hit ui :folder-remove folder rem-x (+ ry (px 2)) rem-w (- row-h (px 7))))))
    ;; Left panel footer: RESCAN ALL + OPEN FILER + Lisp heap note
    (let* ((btn-y (- (+ py ph) (px 52)))
           (btn-h (px 26))
           (b1-w (truncate (- left-w (px 24)) 2))
           (b2-w (- left-w (px 24) b1-w))
           (h-res (eql (ui-hover-kind ui) :folders-rescan))
           (h-fil (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :open))))
      (fill-rect surface (+ lx (px 8)) btn-y b1-w btn-h (if h-res *c-btn-active* *c-btn-bg*))
      (stroke-rect surface (+ lx (px 8)) btn-y b1-w btn-h *c-gold* 1)
      (draw-text-centered surface (+ lx (px 8)) btn-y b1-w btn-h "↻ RESCAN ALL"
                          (fonts-small-bold fonts) *c-gold-bright*)
      (push-hit ui :folders-rescan nil (+ lx (px 8)) btn-y b1-w btn-h)
      (fill-rect surface (+ lx (px 16) b1-w) btn-y b2-w btn-h (if h-fil *c-btn-hover* *c-btn-bg*))
      (stroke-rect surface (+ lx (px 16) b1-w) btn-y b2-w btn-h *c-border-soft* 1)
      (draw-text-centered surface (+ lx (px 16) b1-w) btn-y b2-w btn-h "OPEN FILER"
                          (fonts-small-bold fonts) *c-white-soft*)
      (push-hit ui :top-btn :open (+ lx (px 16) b1-w) btn-y b2-w btn-h)
      (draw-text surface (+ lx (px 10)) (- (+ py ph) (px 18))
                 "Persists live in Lisp image heap (zero config files)"
                 (fonts-small fonts) *c-white-dim*))
    ;; --- RIGHT PANEL: MOUNTED DRIVES & FOLDER BROWSER ---
    (fill-rect surface rx py right-w ph (make-colour-octets 12 20 17 255))
    (stroke-rect surface rx py right-w ph *c-gold-dim* 1)
    ;; Drive tabs strip (LOCAL, EXT4-*, FAT-*, etc.)
    (fill-rect surface rx py right-w (px 28) (make-colour-octets 18 30 25 255))
    (fill-rect surface rx (+ py (px 28)) right-w 1 *c-topbar-line*)
    (let* ((tx (+ rx (px 8)))
           (ty (+ py (px 4)))
           (th (px 20))
           (cur-host (and (ui-browse-dir ui) (pathname-host (ui-browse-dir ui))))
           (ref-w (px 24))
           (ref-x (- (+ rx right-w) (px 6) ref-w)))
      (dolist (host (ui-browse-hosts ui))
        (let* ((hname (string-upcase
                       (princ-to-string
                        #+mezzano (mezzano.file-system:host-name host)
                        #-mezzano host)))
               (disp-name (fit-text hname (fonts-small-bold fonts) (px 96)))
               (tw (max (px 46) (+ (font:string-display-width disp-name (fonts-small-bold fonts)) (px 12))))
               (active (eq host cur-host))
               (hov (and (eql (ui-hover-kind ui) :browse-host) (eq (ui-hover-data ui) host))))
          (when (< (+ tx tw (px 4)) ref-x)
            (fill-rect surface tx ty tw th
                       (cond (active *c-btn-active*) (hov *c-btn-hover*) (t *c-btn-bg*)))
            (stroke-rect surface tx ty tw th
                         (if active *c-gold* *c-border-soft*) 1)
            (draw-text-centered surface tx ty tw th disp-name (fonts-small-bold fonts)
                                (if active *c-gold-bright* *c-white-soft*))
            (push-hit ui :browse-host host tx ty tw th)
            (incf tx (+ tw (px 5))))))
      ;; Refresh drives button [↻]
      (let ((hov (eql (ui-hover-kind ui) :drives-refresh)))
        (fill-rect surface ref-x ty ref-w th (if hov *c-btn-hover* *c-btn-bg*))
        (stroke-rect surface ref-x ty ref-w th *c-gold-dim* 1)
        (draw-text-centered surface ref-x ty ref-w th "↻" (fonts-small-bold fonts) *c-gold-bright*)
        (push-hit ui :drives-refresh nil ref-x ty ref-w th)))
    ;; Current path bar + [↑ UP] + [+ ADD THIS FOLDER]
    (let* ((dir (or (ui-browse-dir ui) #p"LOCAL:>"))
           (bar-y (+ py (px 36)))
           (up-w (px 42))
           (can-up (> (length (pathname-directory dir)) 1))
           (hov-up (and can-up (eql (ui-hover-kind ui) :browse-up)))
           (add-w (px 136))
           (add-x (- (+ rx right-w) (px 8) add-w))
           (already (music:library-folder-added-p dir))
           (hov-add (eql (ui-hover-kind ui) :browse-add-cur))
           (path-x (+ rx (px 8) up-w (px 6)))
           (path-w (max (px 40) (- add-x path-x (px 6)))))
      ;; [↑ UP]
      (fill-rect surface (+ rx (px 8)) bar-y up-w (px 24)
                 (if hov-up *c-btn-hover* *c-btn-bg*))
      (stroke-rect surface (+ rx (px 8)) bar-y up-w (px 24) *c-border-soft* 1)
      (draw-text-centered surface (+ rx (px 8)) bar-y up-w (px 24) "↑ UP"
                          (fonts-small-bold fonts) (if can-up *c-white* *c-white-dim*))
      (when can-up
        (push-hit ui :browse-up nil (+ rx (px 8)) bar-y up-w (px 24)))
      ;; Breadcrumb path
      (draw-text-clipped surface path-x (+ bar-y (px 6))
                         (fit-text (namestring dir) (fonts-mono-bold fonts) path-w)
                         (fonts-mono-bold fonts) *c-white*
                         path-x bar-y path-w (px 24))
      ;; [+ ADD THIS FOLDER] / [✓ IN LIBRARY]
      (fill-rect surface add-x bar-y add-w (px 24)
                 (cond (already (make-colour-octets 16 48 34 255))
                       (hov-add *c-btn-active*)
                       (t (make-colour-octets 40 31 12 255))))
      (stroke-rect surface add-x bar-y add-w (px 24)
                   (if already (make-colour-octets 18 224 136 200) *c-gold*) 1)
      (draw-text-centered surface add-x bar-y add-w (px 24)
                          (if already "✓ IN LIBRARY" "+ ADD THIS FOLDER")
                          (fonts-small-bold fonts)
                          (if already *c-white* *c-gold-bright*))
      (unless already
        (push-hit ui :browse-add-cur dir add-x bar-y add-w (px 24))))
    ;; Audio count preview strip
    (let ((info-y (+ py (px 66)))
          (cnt (ui-browse-audio-count ui))
          (nsub (length (ui-browse-subdirs ui))))
      (draw-text surface (+ rx (px 10)) info-y
                 (format nil "~D subfolder~:P  ·  ~D audio file~:P directly here" nsub cnt)
                 (fonts-small fonts) (if (plusp cnt) *c-gold-bright* *c-white-mute*)))
    ;; Scrollable subdirectories list
    (let* ((list-y (+ py (px 84)))
           (list-h (max (px 40) (- ph (px 94))))
           (row-h (px 26))
           (max-vis (max 1 (truncate list-h row-h)))
           (subdirs (ui-browse-subdirs ui))
           (ns (length subdirs))
           (max-scr (max 0 (- ns max-vis)))
           (scr (clamp (ui-browse-scroll ui) 0 max-scr)))
      (setf (ui-browse-scroll ui) scr)
      (if (zerop ns)
          (draw-text surface (+ rx (px 12)) (+ list-y (px 10))
                     "No subfolders here — click + ADD THIS FOLDER above!"
                     (fonts-small fonts) *c-white-mute*)
          (loop for idx from scr below (min ns (+ scr max-vis))
                for vis-i from 0
                for sub = (nth idx subdirs)
                for ry = (+ list-y (* vis-i row-h))
                for seg = (princ-to-string (or (car (last (pathname-directory sub))) sub))
                for already = (music:library-folder-added-p sub)
                for add-w = (px 42)
                for add-x = (- (+ rx right-w) (px 8) add-w)
                for row-w = (- add-x (+ rx (px 8)) (px 4))
                for hov-row = (and (eql (ui-hover-kind ui) :browse-enter)
                                   (equal (ui-hover-data ui) sub))
                for hov-add = (and (eql (ui-hover-kind ui) :browse-add-sub)
                                   (equal (ui-hover-data ui) sub))
                do (fill-rect surface (+ rx (px 8)) ry row-w (- row-h (px 2))
                              (if hov-row *c-btn-hover* (make-colour-octets 16 26 22 255)))
                   (stroke-rect surface (+ rx (px 8)) ry row-w (- row-h (px 2)) *c-border-soft* 1)
                   (draw-text-clipped surface (+ rx (px 16)) (+ ry (px 6))
                                      (fit-text (format nil "▸  ~A" seg) (fonts-body fonts)
                                                (max (px 40) (- row-w (px 14))))
                                      (fonts-body fonts) (if hov-row *c-gold-bright* *c-white-soft*)
                                      (+ rx (px 12)) ry (- row-w (px 8)) row-h)
                   (push-hit ui :browse-enter sub (+ rx (px 8)) ry row-w (- row-h (px 2)))
                   ;; Inline quick [+ ADD] or [✓]
                   (fill-rect surface add-x ry add-w (- row-h (px 2))
                              (cond (already (make-colour-octets 16 48 34 255))
                                    (hov-add *c-btn-active*)
                                    (t *c-btn-bg*)))
                   (stroke-rect surface add-x ry add-w (- row-h (px 2))
                                (if already (make-colour-octets 18 224 136 180) *c-gold-dim*) 1)
                   (draw-text-centered surface add-x ry add-w (- row-h (px 2))
                                       (if already "✓" "+ ADD")
                                       (fonts-small-bold fonts)
                                       (if already *c-white* *c-gold-bright*))
                   (unless already
                     (push-hit ui :browse-add-sub sub add-x ry add-w (- row-h (px 2)))))))))

(defun draw-bookcase-overview (ui surface top-y w h &key (record-hits t) (draw-seismograph t))
  "Draw Multi-Shelf Bookcase Overview supporting BOTH Spines (with cover art) and Square Covers."
  (let* ((shelves (ui-shelves ui))
         (n-s (length shelves))
         (fonts (ui-fonts ui)))
    (when (zerop n-s)
      (draw-empty-bookcase ui surface top-y w h)
      (return-from draw-bookcase-overview nil))
    ;; Deep warm library backdrop (#0b120f -> #060908) + subtle blurred art of playing album
    (fill-vgrad surface 0 top-y w h 11 18 15 6 9 8)
    (let* ((pbk (playing-book ui))
           (blurred (and pbk (book-blurred-cover-surface ui pbk))))
      (when blurred
        (blit-surface-cover-bilinear-tinted blurred surface 0 top-y w h 52 0 top-y w h)))
    (let* ((left-pad (px 30))
           (top-pad (px 24))
           (bot-pad (px 48))
           (eff-h (max (px 100) (- h top-pad bot-pad)))
           (visible-s (min n-s (max 1 (min 4 (truncate (max eff-h (px 120)) (px 130))))))
           (visible-s (if (<= n-s 3) n-s visible-s))
           (raw-shelf-h (truncate eff-h (max 1 visible-s)))
           ;; For 1 shelf keep luxurious balanced height rather than stretching 500px tall
           (shelf-h (if (= n-s 1)
                        (min (px 250) (max (px 150) raw-shelf-h))
                        (max (px 110) raw-shelf-h)))
           (top-offset (if (= n-s 1)
                           (+ top-y top-pad (max (px 8) (truncate (- eff-h shelf-h) 3)))
                           (+ top-y top-pad)))
           (total-h (* n-s shelf-h))
           (max-scroll (float (max 0 (- total-h eff-h)) 0.0f0))
           (scroll (clamp (ui-shelf-scroll ui) 0.0f0 max-scroll))
           (plank-h (px 9))
           (label-w (min (px 122) (max (px 66) (truncate w 6)))))
      (setf (ui-shelf-scroll-target ui) (clamp (ui-shelf-scroll-target ui) 0.0f0 max-scroll))
      ;; Draw each visible artist shelf
      (dotimes (si n-s)
        (let* ((sh (aref shelves si))
               (sy (round (- (+ top-offset (* si shelf-h)) scroll)))
               (inner-h (- shelf-h plank-h)))
          (when (and (< sy (+ top-y h)) (> (+ sy shelf-h) top-y))
            (let* ((bay-y0 (max top-y sy))
                   (bay-y1 (min (+ top-y h) (+ sy inner-h)))
                   (bay-h (- bay-y1 bay-y0)))
              (when (plusp bay-h)
                ;; Recessed shelf bay interior shadow
                (blend-vgrad surface left-pad bay-y0 (- w left-pad (px 16)) (max 1 (truncate bay-h 3))
                             0 0 0 122 12 22 18 56)
                (blend-vgrad surface left-pad (+ bay-y0 (truncate bay-h 3))
                             (- w left-pad (px 16)) (max 1 (- bay-h (truncate bay-h 3)))
                             12 22 18 56 0 0 0 72))
              ;; Left brass artist shelf plaque
              (let ((is-play-sh (= si (ui-play-shelf ui)))
                    (bar-y0 (max top-y (+ sy (px 14))))
                    (bar-y1 (min (+ top-y h) (- (+ sy inner-h) (px 14)))))
                (when (> bar-y1 bar-y0)
                  (fill-rect surface (+ left-pad (px 4)) bar-y0 (px 3) (- bar-y1 bar-y0)
                             (if is-play-sh *c-gold* *c-gold-dim*)))
                (let* ((artist (shelf-artist sh))
                       (amp-pos (search " & " artist))
                       (mid-y (+ sy (truncate inner-h 2)))
                       (lh (font:line-height (fonts-mono-bold fonts)))
                       (lbl-x (+ left-pad (px 14)))
                       (lbl-max (- label-w (px 22))))
                  (if (and amp-pos (> amp-pos 0))
                      (let ((p1 (fit-text (subseq artist 0 amp-pos) (fonts-mono-bold fonts) lbl-max))
                            (p2 (fit-text (subseq artist (1+ amp-pos)) (fonts-mono-bold fonts) lbl-max)))
                        (draw-text-clipped surface lbl-x (- mid-y lh) p1
                                           (fonts-mono-bold fonts)
                                           (if is-play-sh *c-white* *c-white-soft*)
                                           left-pad top-y label-w h)
                        (draw-text-clipped surface lbl-x (+ mid-y (px 1)) p2
                                           (fonts-mono-bold fonts) *c-white-mute*
                                           left-pad top-y label-w h))
                      (draw-text-clipped surface lbl-x (- mid-y (truncate lh 2))
                                         (fit-text artist (fonts-mono-bold fonts) lbl-max)
                                         (fonts-mono-bold fonts)
                                         (if is-play-sh *c-white* *c-white-soft*)
                                         left-pad top-y label-w h))))
              ;; Books on this shelf: Square Covers OR Standing Hardcover Spines
              (let* ((bx (+ left-pad label-w (px 6)))
                     (avail-w (max (px 80) (- w bx (px 36))))
                     (books (shelf-books sh))
                     (nb (length books)))
                (if (ui-square-mode ui)
                    ;; SQUARE COVERS MODE: books turned face-out on each walnut shelf (2.5% jelly squash/stretch)
                    (let* ((gap (if (< w (px 560)) (px 8) (px 12)))
                           (cov-sz (max (px 44)
                                        (min (- inner-h (px 18))
                                             (truncate (- avail-w (* (max 0 (1- nb)) gap))
                                                       (max 3 nb))))))
                      (dotimes (bi nb)
                        (let* ((bk (aref books bi))
                               (pal (book-palette bk))
                               (is-play (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
                               (is-hov (and (= si (ui-hover-shelf ui)) (= bi (ui-hover-book ui))))
                               (lval (book-hover-lift bk))
                               (lvel (book-hover-vel bk))
                               (stretch (clamp (+ (* lvel 0.0061f0) (* lval 0.00875f0)) -0.05f0 0.05f0))
                               (draw-w (max (px 24) (round (* cov-sz (- 1.0f0 (* 0.45f0 stretch))))))
                               (draw-h (max (px 24) (round (* cov-sz (+ 1.0f0 stretch)))))
                               (lift (round (* lval (px 7))))
                               (rest-x (+ bx (* bi (+ cov-sz gap))))
                               (rest-y (- (+ sy inner-h) cov-sz (px 4)))
                               (x (+ rest-x (truncate (- cov-sz draw-w) 2)))
                               (y (+ rest-y (- cov-sz draw-h) (- lift))))
                          (when (< rest-x (- w (px 18)))
                            ;; Cast drop shadow onto walnut shelf
                            (fill-rect-clipped surface (+ x (px 4)) (+ y (px 4) (max 0 (truncate lift 2)))
                                               draw-w draw-h *c-shadow*
                                               0 top-y w h)
                            ;; Real loaded square cover art (or Cathedral geometric fallback)
                            (draw-cover-art-tile ui surface bk x y draw-w draw-h 0 top-y w h)
                            ;; Subtle bottom dark scrim for legible album title
                            (let ((scrim-h (min draw-h (px 26))))
                              (blend-vgrad surface x (+ y draw-h (- scrim-h)) draw-w scrim-h
                                           4 8 6 0 4 8 6 225))
                            (let* ((cfont (if (or is-play is-hov) (fonts-body-bold fonts) (fonts-body fonts)))
                                   (nm (fit-text (book-name bk) cfont (max (px 20) (- draw-w (px 10))))))
                              (draw-text-clipped surface (+ x (px 5))
                                                 (- (+ y draw-h) (font:line-height cfont) (px 3))
                                                 nm cfont *c-white*
                                                 x top-y draw-w h))
                            ;; Playing jewel accent marker top-right
                            (when is-play
                              (fill-rect-clipped surface (- (+ x draw-w) (px 9)) (+ y (px 4))
                                                 (px 5) (px 5) (book-palette-accent-col pal)
                                                 0 top-y w h))
                            (stroke-rect surface x y draw-w draw-h
                                         (cond (is-play (book-palette-accent-col pal))
                                               (is-hov *c-gold*)
                                               (t *c-border-soft*))
                                         (if (or is-play is-hov) 2 1))
                            (when record-hits
                              (push-hit ui :book (cons si bi) rest-x (- rest-y (px 8)) cov-sz (+ cov-sz (px 12))))))))
                    ;; SPINES MODE: standing hardcover spines with adaptive widths & 2.5% jelly squash/stretch
                    (let* ((gap (if (< w (px 560)) (px 4) (px 5)))
                           (raw-widths (make-array nb :element-type 'fixnum))
                           (sum-w 0))
                      (dotimes (bi nb)
                        (let* ((bk (aref books bi))
                               (tc (length (book-items bk)))
                               (rw (+ (px 36) (min (px 26) (px (* tc 0.85))))))
                          (setf (aref raw-widths bi) rw)
                          (incf sum-w (+ rw gap))))
                      (let ((compress (if (and (plusp sum-w) (> sum-w avail-w))
                                          (/ (float avail-w) (float sum-w))
                                          1.0))
                            (cur-x bx))
                        (dotimes (bi nb)
                          (let* ((bk (aref books bi))
                                 (pal (book-palette bk))
                                 (is-play (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
                                 (is-hov (and (= si (ui-hover-shelf ui)) (= bi (ui-hover-book ui))))
                                 (base-w (max (px 24) (round (* (aref raw-widths bi) compress))))
                                 (base-h (max (px 64) (- inner-h (px 10) (* (mod bi 3) (px 4)))))
                                 (lval (book-hover-lift bk))
                                 (lvel (book-hover-vel bk))
                                 (stretch (clamp (+ (* lvel 0.0061f0) (* lval 0.00875f0)) -0.05f0 0.05f0))
                                 (sp-w (max (px 20) (round (* base-w (- 1.0f0 (* 0.45f0 stretch))))))
                                 (sp-h (max (px 48) (round (* base-h (+ 1.0f0 stretch)))))
                                 (lift (round (* lval (px 9))))
                                 (rest-x cur-x)
                                 (rest-y (- (+ sy inner-h) base-h))
                                 (x (+ rest-x (truncate (- base-w sp-w) 2)))
                                 (y (+ rest-y (- base-h sp-h) (- lift)))
                                 (cov (book-cover-surface ui bk)))
                            (when (< rest-x (- w (px 18)))
                              ;; Cast book shadow + velvet spine base
                              (fill-rect-clipped surface (+ x (px 3)) (+ y (px 2) (max 0 (truncate lift 3))) sp-w sp-h
                                                 *c-shadow* 0 top-y w h)
                              (fill-rect-clipped surface x y sp-w sp-h
                                                 (book-palette-sliver-col pal) 0 top-y w h)
                              ;; Subtle ambient cover art patina across spine body
                              (when cov
                                (blit-surface-cover-crop-tinted
                                 cov surface (+ x (px 2)) (+ y (px 1))
                                 (- sp-w (px 3)) (- sp-h (px 2))
                                 (if (book-palette-dark-txt pal) 18 28)
                                 0 top-y w h))
                              ;; Left glowing jewel accent spine band
                              (fill-rect-clipped surface x y
                                                 (if (or is-play is-hov) (px 4) (px 2)) sp-h
                                                 (book-palette-accent-col pal) 0 top-y w h)
                              ;; Top gold foil rib
                              (fill-rect-clipped surface (+ x (px 4)) (+ y (px 6))
                                                 (max 1 (- sp-w (px 8))) 1 *c-gold-rib*
                                                 0 top-y w h)
                              ;; Crisp square mounted Album Cover Art Inset on the spine!
                              (let* ((inset-pad (px 5))
                                     (inset-sz (min (max 0 (- sp-w (* 2 inset-pad)))
                                                    (px 28)
                                                    (max 0 (truncate sp-h 4))))
                                     (inset-x (+ x (truncate (- sp-w inset-sz) 2)))
                                     (inset-y (+ y (px 9)))
                                     (title-top (+ y (px 10))))
                                (when (>= inset-sz (px 14))
                                  (draw-cover-art-tile ui surface bk
                                                       inset-x inset-y inset-sz inset-sz
                                                       0 top-y w h)
                                  (stroke-rect surface inset-x inset-y inset-sz inset-sz
                                               *c-gold-rib* 1)
                                  ;; Second gold foil rib beneath mounted cover inset
                                  (fill-rect-clipped surface (+ x (px 4)) (+ inset-y inset-sz (px 3))
                                                     (max 1 (- sp-w (px 8))) 1 *c-gold-rib*
                                                     0 top-y w h)
                                  (setf title-top (+ inset-y inset-sz (px 6))))
                                ;; Bottom gold foil rib
                                (fill-rect-clipped surface (+ x (px 4)) (- (+ y sp-h) (px 9))
                                                   (max 1 (- sp-w (px 8))) 1 *c-gold-rib*
                                                   0 top-y w h)
                                ;; Rotated -90deg crisp bottom-to-top spine title
                                (let* ((t-avail-h (- (+ y sp-h (- (px 13))) title-top))
                                       (tfont (if (or is-play is-hov) (fonts-spine-bold fonts) (fonts-spine fonts)))
                                       (tcol (cond
                                               ((book-palette-dark-txt pal) *c-ivory-ink*)
                                               ((or is-play is-hov) *c-white*)
                                               (t *c-white-soft*))))
                                  (when (> t-avail-h (px 16))
                                    (let ((fit-nm (fit-text (book-name bk) tfont t-avail-h)))
                                      (draw-vertical-text-clipped
                                       surface
                                       (+ x (truncate sp-w 2) 1)
                                       (- (+ y sp-h) (px 12))
                                       fit-nm tfont tcol
                                       (+ x (px 3)) (max top-y title-top)
                                       (max 1 (- sp-w (px 6)))
                                       (max 1 (- (min (+ top-y h) (- (+ y sp-h) (px 11)))
                                                 (max top-y title-top))))))))
                              ;; Spine outer hairline border
                              (stroke-rect surface x y sp-w sp-h
                                           (cond (is-play (book-palette-accent-col pal))
                                                 (is-hov *c-gold*)
                                                 (t *c-border-soft*))
                                           (if (or is-play is-hov) 2 1))
                              (when record-hits
                                (push-hit ui :book (cons si bi) rest-x (- rest-y (px 10)) base-w (+ base-h (px 14))))
                              (incf cur-x (+ base-w gap)))))))))
              ;; Physical warm walnut & brass bookcase plank beneath every shelf!
              (let ((py0 (+ sy inner-h)))
                (when (and (< py0 (+ top-y h)) (> (+ py0 plank-h) top-y))
                  (fill-vgrad-3 surface (- left-pad (px 2)) py0 (- w left-pad (px 12)) plank-h
                                158 120 50 62 45 19 0.28 18 14 7)))))))
      ;; Vertical Mullion Seismograph quietly alive on far right (calibrated bottom->top!)
      (when draw-seismograph
        (let ((pal (active-or-playing-palette ui)))
          (draw-seismograph surface (- w (px 5)) (+ top-y (px 14)) (- (+ top-y h) (px 14))
                            (ui-levels ui) (ui-pulse ui)
                            (eq (music:playback-state) :playing)
                            nil
                            (book-palette-accent-rgb pal)
                            (book-palette-edge-rgb pal)
                            :bars 34 :max-amp (px 26) :bar-h (max 2 (px 2))))))))

;;; =========================================================================
;;; Drawing: State 2 — Opened Cathedral Book Chamber & Parting Sibling Spines
;;; =========================================================================

(defun draw-sibling-spine (ui surface x y w h si bi bk)
  (let* ((fonts (ui-fonts ui))
         (pal (book-palette bk))
         (hov (and (= si (ui-hover-shelf ui)) (= bi (ui-hover-book ui))))
         (is-play (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
         (cov (book-cover-surface ui bk))
         (ix (round x)) (iy (round y)) (iw (max 1 (round w))) (ih (max 1 (round h))))
    ;; Base velvet spine fill
    (fill-rect surface ix iy iw ih (book-palette-sliver-col pal))
    ;; Subtle ambient album cover patina on sibling spine too!
    (when (and cov (>= iw (px 14)))
      (blit-surface-cover-crop-tinted
       cov surface (+ ix 1) iy (max 1 (- iw 2)) ih
       (if (book-palette-dark-txt pal) 18 26)
       ix iy iw ih))
    ;; Hover jewel wash
    (when hov
      (let ((lrgb (book-palette-light-rgb pal)))
        (fill-rect surface ix iy iw ih
                   (make-colour-octets (first lrgb) (second lrgb) (third lrgb)
                                       (if (book-palette-dark-txt pal) 40 62)))))
    ;; Left accent stripe
    (fill-rect surface ix iy (if (or hov is-play) (px 3) (px 2)) ih
               (book-palette-accent-col pal))
    ;; Top & bottom gold foil ribs
    (when (> iw (px 8))
      (fill-rect surface (+ ix (px 3)) (+ iy (px 24)) (- iw (px 6)) 1 *c-gold-rib*)
      (fill-rect surface (+ ix (px 3)) (- (+ iy ih) (px 12)) (- iw (px 6)) 1 *c-gold-rib*))
    ;; Roman numeral top
    (when (>= iw (px 16))
      (draw-text-clipped surface (+ ix (truncate iw 2)) (+ iy (px 7))
                         (book-roman bk) (fonts-mono-bold fonts)
                         (cond (hov (book-palette-accent-col pal))
                               ((book-palette-dark-txt pal) *c-ivory-mute*)
                               (t *c-white-mute*))
                         ix iy iw ih :align :center))
    ;; Mounted square mini album cover inset right below top gold foil rib when wide enough!
    (let ((title-top (+ iy (px 28))))
      (when (>= iw (px 24))
        (let* ((ins-pad (px 4))
               (ins-sz (min (max (px 14) (- iw (* 2 ins-pad))) (px 34)))
               (ins-x (+ ix (truncate (- iw ins-sz) 2)))
               (ins-y (+ iy (px 29))))
          (draw-cover-art-tile ui surface bk ins-x ins-y ins-sz ins-sz ix iy iw ih)
          (stroke-rect surface ins-x ins-y ins-sz ins-sz *c-gold-rib* 1)
          (fill-rect surface (+ ix (px 3)) (+ ins-y ins-sz (px 4))
                     (max 1 (- iw (px 6))) 1 *c-gold-rib*)
          (setf title-top (+ ins-y ins-sz (px 8)))))
      ;; Rotated -90deg album name running bottom-to-top
      (when (>= iw (px 18))
        (let* ((t-avail (- (+ iy ih (- (px 18))) title-top))
               (tfont (if (or hov is-play) (fonts-spine-bold fonts) (fonts-spine fonts)))
               (tcol (cond
                       ((book-palette-dark-txt pal)
                        (if hov *c-ivory-ink* *c-ivory-mute*))
                       (t
                        (if (or hov is-play) *c-white* *c-white-soft*)))))
          (when (> t-avail (px 20))
            (draw-vertical-text-clipped
             surface
             (+ ix (truncate iw 2))
             (- (+ iy ih) (px 18))
             (fit-text (book-name bk) tfont t-avail)
             tfont tcol
             (+ ix (px 2)) title-top (max 1 (- iw (px 4))) t-avail)))))))

(defun draw-chamber-backdrop (ui surface ix iy iw ih bk)
  "Render the stained-glass cathedral gradient + softly blurred album cover backdrop."
  (let* ((pal (book-palette bk))
         (dark-txt (book-palette-dark-txt pal))
         (bg-top (book-palette-bg-top-rgb pal))
         (bg-bot (book-palette-bg-bot-rgb pal))
         (blurred (book-blurred-cover-surface ui bk)))
    (fill-vgrad surface ix iy iw ih
                (first bg-top) (second bg-top) (third bg-top)
                (first bg-bot) (second bg-bot) (third bg-bot))
    (when blurred
      (blit-surface-cover-bilinear-tinted
       blurred surface ix iy iw ih
       (if dark-txt 98 168)
       ix iy iw ih)
      ;; Gentle cathedral scrim keeps track titles crisp while letting blurred album art shine.
      (if dark-txt
          (blend-vgrad-3 surface ix iy iw ih 244 242 232 92 48 0.45 96)
          (blend-vgrad-3 surface ix iy iw ih
                         (first bg-top) (second bg-top) (third bg-top)
                         76 38 0.48 88)))))

(defun chamber-liquid-metrics (ui iy ih viewing-playing-book-p)
  (multiple-value-bind (real-frac total-sec pos-sec has-voice) (playback-fraction ui)
    (declare (ignore has-voice))
    (let* ((scrubbing (eql (ui-dragging ui) :liquid))
           (prog-frac (cond (scrubbing real-frac)
                            (viewing-playing-book-p (ui-smooth-frac ui))
                            (t 0.0f0)))
           (top-pad (px 52))
           (bot-pad (px 14))
           (liq-min-y (+ iy top-pad))
           (liq-max-y (max (+ liq-min-y (px 20)) (- (+ iy ih) bot-pad)))
           (level-yf (- (float liq-max-y 0.0f0)
                        (* (float prog-frac 0.0f0) (float (- liq-max-y liq-min-y) 0.0f0))))
           (bucket-y (clamp (* 16 (floor (round level-yf) 16)) liq-min-y liq-max-y))
           (liq-h (max 0 (- (+ iy ih) bucket-y))))
      (values prog-frac total-sec pos-sec liq-min-y liq-max-y level-yf liq-h bucket-y))))

(defun chamber-wave-band (iy ih liq-min-y level-yf bucket-y)
  "Return (values tc-y band-y0 band-y1) enclosing the live 1D liquid wave AND floating timecode.
BAND-Y0/BAND-Y1 depend ONLY on 16px-bucketed BUCKET-Y so TBUF rebuilds 16x less often!"
  (let* ((tc-y (clamp (round (- level-yf (px 19))) (+ liq-min-y (px 8)) (- (+ iy ih) (px 16))))
         (band-y0 (max (+ iy (px 46)) (- bucket-y (px 36))))
         (band-y1 (min (+ iy ih) (+ bucket-y (px 52)))))
    (values tc-y band-y0 band-y1)))

(defun draw-chamber-liquid-below (surface ix iw iy ih level-y liq-h start-y lr lg lb a0 a1 a2)
  "Fill static liquid gradient from START-Y down to IY+IH, matching LIQUID-GRADIENT-ALPHA seamlessly."
  (let ((bot (+ iy ih)))
    (when (and (< start-y bot) (plusp liq-h))
      (let* ((mid-h (max 1 (min liq-h (ash (* liq-h 72) -8))))
             (mid-y (+ level-y mid-h)))
        (cond
          ((< start-y mid-y)
           (let ((a-start (liquid-gradient-alpha start-y level-y liq-h a0 a1 a2))
                 (seg1-end (min bot mid-y)))
             (when (> seg1-end start-y)
               (blend-vgrad surface ix start-y iw (- seg1-end start-y)
                            lr lg lb a-start lr lg lb a1))
             (when (> bot mid-y)
               (blend-vgrad surface ix mid-y iw (- bot mid-y)
                            lr lg lb a1 lr lg lb a2))))
          (t
           (let ((a-start (liquid-gradient-alpha start-y level-y liq-h a0 a1 a2)))
             (blend-vgrad surface ix start-y iw (- bot start-y)
                          lr lg lb a-start lr lg lb a2))))))))

(defun draw-chamber-play-diamond (ui surface ix iy pal dark-txt playing-p viewing-playing-book-p)
  "Draw the beating play/pause diamond top-left of the chamber."
  (let* ((argb (book-palette-accent-rgb pal))
         (dx (+ ix (px 28)))
         (dy (+ iy (px 28)))
         (dr (+ (px 13) (px (* (ui-kick ui) 2.5f0))))
         (active-play (and playing-p viewing-playing-book-p))
         (glyph-col (if (and active-play (light-accent-p pal))
                        (make-colour-octets 11 13 12 255)
                        (if (and (not active-play) dark-txt) *c-ivory-ink* *c-white*))))
    (if active-play
        (fill-diamond surface dx dy dr (first argb) (second argb) (third argb) 255)
        (fill-diamond surface dx dy dr
                      (if dark-txt 13 255)
                      (if dark-txt 46 255)
                      (if dark-txt 34 255)
                      46))
    (if active-play
        (draw-pause-glyph surface dx dy (px 5) glyph-col)
        (draw-play-glyph surface dx dy (px 5) glyph-col))
    (values dx dy dr)))

(defun draw-chamber-rail-and-timecode (ui surface ix iy iw ih pal dark-txt hot-liq
                                       liq-min-y liq-max-y level-yf tc-y pos-sec total-sec
                                       &key (draw-timecode t) (clip-y0 iy) (clip-y1 (+ iy ih)))
  "Draw the clean dotless optical sight-rail with subpixel top antialiasing (and optional timecode)."
  (let* ((fonts (ui-fonts ui))
         ;; Leave generous 44px on the right for the roomy vertical seismograph!
         (rail-x (- (+ ix iw) (if (< iw (px 420)) (px 42) (px 52))))
         (rail-w (if hot-liq (max 3 (px 3)) (max 2 (px 2))))
         (rail-h (max 1 (- liq-max-y liq-min-y)))
         (ch (max 0 (- clip-y1 clip-y0)))
         (lf (float level-yf 0.0f0))
         (y-top (floor lf))
         (tip-a (max 0 (min 255 (round (* (- 1.0f0 (- lf (float y-top 0.0f0))) 255.0f0)))))
         (fill-col (if hot-liq *c-gold-bright* (book-palette-accent-col pal))))
    (when (and (> rail-x (+ ix (px 90))) (plusp ch))
      (fill-rect-clipped surface rail-x liq-min-y rail-w rail-h
                         (if dark-txt (make-colour-octets 13 46 34 (if hot-liq 64 38))
                             (make-colour-octets 255 255 255 (if hot-liq 68 38)))
                         ix clip-y0 iw ch)
      (when (and (> tip-a 2) (< y-top liq-max-y))
        (let ((r (if hot-liq 255 (first (book-palette-accent-rgb pal))))
              (g (if hot-liq 224 (second (book-palette-accent-rgb pal))))
              (b (if hot-liq 122 (third (book-palette-accent-rgb pal)))))
          (fill-rect-clipped surface rail-x y-top rail-w 1
                             (make-colour-octets r g b tip-a)
                             ix clip-y0 iw ch)))
      (fill-rect-clipped surface rail-x (1+ y-top) rail-w (max 0 (- liq-max-y (1+ y-top)))
                         fill-col
                         ix clip-y0 iw ch)
      (when draw-timecode
        (let ((tc-col (if dark-txt *c-ivory-ink* *c-gold-bright*)))
          (draw-timecode-clipped surface (- rail-x (px 12))
                                 (- tc-y (truncate (font:line-height (fonts-mono-bold fonts)) 2))
                                 pos-sec total-sec (fonts-mono-bold fonts) tc-col
                                 ix clip-y0 iw ch :align :right)))
      (values rail-x rail-h))))

(defun draw-chamber-tracks (ui surface ix iy iw ih bk pal dark-txt viewing-playing-book-p
                            slide-in record-hits &key (band-y0 nil) (band-y1 nil))
  "Draw bounded metro track stream + pinned 01/N bookends. When BAND-Y0/BAND-Y1 are given,
only draws rows intersecting [BAND-Y0, BAND-Y1) and clips strictly to that horizontal band."
  (let* ((fonts (ui-fonts ui))
         (argb (book-palette-accent-rgb pal))
         (items (book-items bk))
         (n (length items))
         (foc-idx (if (plusp n) (clamp (book-focused-idx bk) 0 (1- n)) 0))
         (tp (book-scroll-pos bk))
         (top-pin-y (+ iy (px 68)))
         (bot-pin-y (- (+ iy ih) (px 20)))
         (stream-top (+ iy (px 84)))
         (stream-bot (- (+ iy ih) (px 36)))
         (list-center-y (truncate (+ stream-top stream-bot) 2))
         (row-step (px 34))
         (row-x (+ ix (if (< iw (px 420)) (px 14) (px 22))))
         (row-max-w (max (px 60) (- iw (if (< iw (px 420)) (px 104) (px 136)))))
         (top-pin-alpha (if (> n 1) (clamp (* (- tp 2.3f0) #.(/ 1.0f0 1.4f0)) 0.0f0 1.0f0) 0.0f0))
         (bot-pin-alpha (if (> n 1) (clamp (* (- (float (1- n) 0.0f0) tp 2.3f0) #.(/ 1.0f0 1.4f0)) 0.0f0 1.0f0) 0.0f0))
         (base-clip-top (if (> top-pin-alpha 0.05f0) (- stream-top (px 6)) (+ iy (px 56))))
         (base-clip-bot (if (> bot-pin-alpha 0.05f0) (+ stream-bot (px 6)) (- (+ iy ih) (px 8))))
         (clip-top (if band-y0 (max base-clip-top band-y0) base-clip-top))
         (clip-bot (if band-y1 (min base-clip-bot band-y1) base-clip-bot))
         (clip-h (max 0 (- clip-bot clip-top)))
         (pin-clip-top (if band-y0 (max iy band-y0) iy))
         (pin-clip-bot (if band-y1 (min (+ iy ih) band-y1) (+ iy ih)))
         (pin-clip-h (max 0 (- pin-clip-bot pin-clip-top)))
         (scrolling-p (> (abs (- (float foc-idx 0.0f0) tp)) 0.005f0)))
    (when (plusp clip-h)
      (dotimes (i n)
        (let* ((d (- (float i 0.0f0) tp))
               (abs-d (abs d)))
          (when (<= abs-d 4.6f0)
            (let ((ry (round (+ list-center-y (* d row-step)))))
              (when (and (>= ry (+ iy (px 52)))
                         (<= ry (- (+ iy ih) (px 8)))
                         (or (null band-y0) (>= (+ ry (px 18)) clip-top))
                         (or (null band-y1) (<= (- ry (px 18)) clip-bot)))
                (let* ((item (aref items i))
                       (is-foc (= i foc-idx))
                       (is-play (and viewing-playing-book-p (= i (ui-play-tr ui))))
                       (is-hov (= i (ui-hover-row ui)))
                       (focus (float (exp (* (- abs-d) abs-d 0.72f0)) 0.0f0))
                       (ef-top (if (> top-pin-alpha 0.05f0)
                                   (clamp (/ (float (- ry (- stream-top (px 4))) 0.0f0) (float (px 24) 0.0f0)) 0.0f0 1.0f0)
                                   1.0f0))
                       (ef-bot (if (> bot-pin-alpha 0.05f0)
                                   (clamp (/ (float (- (+ stream-bot (px 4)) ry) 0.0f0) (float (px 24) 0.0f0)) 0.0f0 1.0f0)
                                   1.0f0))
                       (alpha (max 0.12f0 (* (- 1.0f0 (* abs-d 0.20f0)) (min ef-top ef-bot))))
                       ;; Quantize alpha to 8-step buckets when scrolling to keep text cache tiny!
                       (raw-oct (max 24 (min 255 (round (* alpha 255.0f0)))))
                       (a-oct (if scrolling-p (min 255 (logand (+ raw-oct 7) (lognot 15))) raw-oct))
                       (tfont (cond ((> focus 0.65f0) (fonts-track-hi fonts))
                                    ((> focus 0.22f0) (fonts-track-mid fonts))
                                    (t (fonts-track-lo fonts))))
                       (num-col (cond
                                  (is-play (if dark-txt
                                               (make-colour-octets (first argb) (second argb) (third argb) a-oct)
                                               (make-colour-octets 255 235 176 a-oct)))
                                  (is-foc (make-colour-octets (first argb) (second argb) (third argb) a-oct))
                                  (dark-txt (make-colour-octets 13 46 34 (round (* a-oct 0.62f0))))
                                  (t (make-colour-octets 255 255 255 (round (* a-oct 0.58f0))))))
                       (txt-col (cond
                                  ((or is-foc is-hov)
                                   (if dark-txt
                                       (make-colour-octets 13 46 34 a-oct)
                                       (make-colour-octets 255 255 255 a-oct)))
                                  (dark-txt
                                   (make-colour-octets 13 46 34 (round (* a-oct 0.64f0))))
                                  (t
                                   (make-colour-octets 255 255 255 (round (* a-oct 0.62f0))))))
                       (lbl-x (+ row-x (px 34) (round (* slide-in (+ 0.35f0 (* focus 0.65f0))))))
                       (lbl (fit-text (book-item-display-title item) tfont
                                      (max (px 40) (- row-max-w (px 40))))))
                  (when is-foc
                    (fill-rect-clipped surface row-x (- ry (px 10)) (px 3) (px 20)
                                       (make-colour-octets (first argb) (second argb) (third argb) a-oct)
                                       ix clip-top iw clip-h))
                  (draw-text-clipped surface (+ row-x (px 10))
                                     (- ry (truncate (font:line-height (fonts-mono-bold fonts)) 2))
                                     (book-item-num-str item) (fonts-mono-bold fonts) num-col
                                     ix clip-top iw clip-h)
                  (if scrolling-p
                      (draw-text-direct-clipped surface lbl-x
                                                (- ry (truncate (font:line-height tfont) 2))
                                                lbl tfont txt-col
                                                ix clip-top iw clip-h)
                      (draw-text-clipped surface lbl-x
                                         (- ry (truncate (font:line-height tfont) 2))
                                         lbl tfont txt-col
                                         ix clip-top iw clip-h))
                  (when (and record-hits (>= ry base-clip-top) (<= ry base-clip-bot))
                    (push-hit ui :row i row-x (- ry (px 16)) row-max-w (px 32))))))))))
    ;; Pinned / folding First Track (01) at top edge
    (when (and (> n 1) (> top-pin-alpha 0.02f0) (plusp pin-clip-h)
               (or (null band-y0) (>= (+ top-pin-y (px 14)) pin-clip-top))
               (or (null band-y1) (<= (- top-pin-y (px 14)) pin-clip-bot)))
      (let* ((first-item (aref items 0))
             (hov0 (= (ui-hover-row ui) 0))
             (a-oct (max 16 (min 255 (round (* top-pin-alpha (if hov0 245.0f0 164.0f0))))))
             (div-col (if dark-txt
                          (make-colour-octets 13 46 34 (round (* top-pin-alpha 42.0f0)))
                          (make-colour-octets 255 255 255 (round (* top-pin-alpha 36.0f0)))))
             (lbl (fit-text (book-item-display-title first-item)
                            (fonts-track-lo fonts) (max (px 40) (- row-max-w (px 40))))))
        (fill-rect-clipped surface (+ row-x (px 10)) (+ top-pin-y (px 11))
                           (min (max (px 40) (- row-max-w (px 20))) (px 210)) 1 div-col
                           ix pin-clip-top iw pin-clip-h)
        (draw-text-clipped surface (+ row-x (px 10))
                           (- top-pin-y (truncate (font:line-height (fonts-mono-bold fonts)) 2))
                           (book-item-num-str first-item) (fonts-mono-bold fonts)
                           (make-colour-octets (first argb) (second argb) (third argb) a-oct)
                           ix pin-clip-top iw pin-clip-h)
        (draw-text-clipped surface (+ row-x (px 34))
                           (- top-pin-y (truncate (font:line-height (fonts-track-lo fonts)) 2))
                           lbl (fonts-track-lo fonts)
                           (if dark-txt
                               (make-colour-octets 13 46 34 a-oct)
                               (make-colour-octets 255 255 255 a-oct))
                           ix pin-clip-top iw pin-clip-h)
        (when record-hits
          (push-hit ui :row 0 row-x (- top-pin-y (px 11)) row-max-w (px 22)))))
    ;; Pinned / folding Last Track (N) at bottom edge (indented clear of bottom-left corner wedge!)
    (when (and (> n 1) (> bot-pin-alpha 0.02f0) (plusp pin-clip-h)
               (or (null band-y0) (>= (+ bot-pin-y (px 14)) pin-clip-top))
               (or (null band-y1) (<= (- bot-pin-y (px 14)) pin-clip-bot)))
      (let* ((last-item (aref items (1- n)))
             (hovn (= (ui-hover-row ui) (1- n)))
             (a-oct (max 16 (min 255 (round (* bot-pin-alpha (if hovn 245.0f0 164.0f0))))))
             (div-col (if dark-txt
                          (make-colour-octets 13 46 34 (round (* bot-pin-alpha 42.0f0)))
                          (make-colour-octets 255 255 255 (round (* bot-pin-alpha 36.0f0)))))
             (bot-x (if (< ix (px 60))
                        (max (+ row-x (px 10)) (px 64))
                        (+ row-x (px 10))))
             (bot-max-w (max (px 48) (- (+ row-x row-max-w) bot-x)))
             (lbl (fit-text (book-item-display-title last-item)
                            (fonts-track-lo fonts) (max (px 32) (- bot-max-w (px 28))))))
        (fill-rect-clipped surface bot-x (- bot-pin-y (px 12))
                           (min (max (px 40) (- bot-max-w (px 10))) (px 210)) 1 div-col
                           ix pin-clip-top iw pin-clip-h)
        (draw-text-clipped surface bot-x
                           (- bot-pin-y (truncate (font:line-height (fonts-mono-bold fonts)) 2))
                           (book-item-num-str last-item) (fonts-mono-bold fonts)
                           (make-colour-octets (first argb) (second argb) (third argb) a-oct)
                           ix pin-clip-top iw pin-clip-h)
        (draw-text-clipped surface (+ bot-x (px 24))
                           (- bot-pin-y (truncate (font:line-height (fonts-track-lo fonts)) 2))
                           lbl (fonts-track-lo fonts)
                           (if dark-txt
                               (make-colour-octets 13 46 34 a-oct)
                               (make-colour-octets 255 255 255 a-oct))
                           ix pin-clip-top iw pin-clip-h)
        (when record-hits
          (push-hit ui :row (1- n) bot-x (- bot-pin-y (px 11)) bot-max-w (px 22)))))))

(defun draw-chamber-backdrop-numeral (ui surface ix iy iw ih bk pal dark-txt
                                      &key (slide-in 0) (clip-y0 iy) (clip-y1 (+ iy ih)))
  "Render giant architectural track numeral top-left with Cantarell ExtraBold + 2+4 Whisper
Accent-to-Glass vertical gradient and subtle track-switch parallax."
  (let* ((items (book-items bk))
         (n (length items))
         (clip-h (max 0 (- clip-y1 clip-y0))))
    (when (and (plusp n) (plusp clip-h))
      (let* ((foc-idx (clamp (book-focused-idx bk) 0 (1- n)))
             (tr-obj (aref items foc-idx))
             (tp (book-scroll-pos bk))
             (argb (book-palette-accent-rgb pal))
             (br (if dark-txt 13 245))
             (bg (if dark-txt 46 250))
             (bb (if dark-txt 34 255))
             (cr (+ (truncate (* br 70) 100) (truncate (* (first argb) 30) 100)))
             (cg (+ (truncate (* bg 70) 100) (truncate (* (second argb) 30) 100)))
             (cb (+ (truncate (* bb 70) 100) (truncate (* (third argb) 30) 100)))
             (crown-a (if dark-txt 24 30))
             (parallax-y (clamp (round (* (- (float foc-idx 0.0f0) tp) (float (px 14) 0.0f0)))
                                (- (px 18)) (px 18))))
        (draw-backdrop-display-text surface
                                    (+ ix (px 10) (truncate slide-in 2))
                                    (+ (- iy (px 18)) parallax-y)
                                    (book-item-num-str tr-obj)
                                    (fonts-numeral (ui-fonts ui))
                                    cr cg cb crown-a
                                    ix clip-y0 iw clip-h
                                    :track-px (- (px 5)))))))

(defun draw-chamber-song-rail (ui surface ix iy iw ih bk pal dark-txt record-hits
                               &key (clip-y0 iy) (clip-y1 (+ iy ih)))
  "Calm proportional left-margin song rail (power-law thumb sizing, continuous tp tracking,
direct click/drag scrubbing, zero harsh shine) when book has > 6 tracks."
  (let* ((n (length (book-items bk)))
         (clip-h (max 0 (- clip-y1 clip-y0))))
    (when (and (> n 6) (plusp clip-h))
      (let* ((rx (+ ix (px 9)))
             (ry0 (+ iy (px 84)))
             (ry1 (max (+ ry0 (px 40)) (- (+ iy ih) (px 66))))
             (rh (max 1 (- ry1 ry0)))
             (rw (max 2 (px 2)))
             (nf (float n 0.0f0))
             (tp (clamp (book-scroll-pos bk) 0.0f0 (float (1- n) 0.0f0)))
             (thumb-frac (clamp (* 1.05f0 (expt nf -0.58f0)) 0.10f0 0.45f0))
             (th (max (px 14) (round (* (float rh 0.0f0) thumb-frac))))
             (travel (max 0 (- rh th)))
             (ty (+ ry0 (round (* (/ tp (float (max 1 (1- n)) 0.0f0)) (float travel 0.0f0)))))
             (hot (or (eql (ui-hover-kind ui) :song-rail) (eql (ui-dragging ui) :song-rail)))
             (argb (book-palette-accent-rgb pal))
             (tr (+ (truncate (* (if dark-txt 13 220) 55) 100) (truncate (* (first argb) 45) 100)))
             (tg (+ (truncate (* (if dark-txt 46 232) 55) 100) (truncate (* (second argb) 45) 100)))
             (tb (+ (truncate (* (if dark-txt 34 248) 55) 100) (truncate (* (third argb) 45) 100))))
        (fill-rect-clipped surface rx ry0 rw rh
                           (if dark-txt
                               (make-colour-octets 13 46 34 26)
                               (make-colour-octets 215 232 252 28))
                           ix clip-y0 iw clip-h)
        (fill-rect-clipped surface rx ty (if hot (max 3 (px 3)) rw) th
                           (make-colour-octets tr tg tb (if hot 178 118))
                           ix clip-y0 iw clip-h)
        (when record-hits
          (push-hit ui :song-rail nil (- rx (px 7)) (- ry0 (px 4)) (px 16) (+ rh (px 8))
                    :min-y ry0 :max-y ry1))))))

(defun draw-open-book-chamber (ui surface x y w h sh si bk bi
                               &key (record-hits t) (skip-backdrop nil) (skip-liquid-fill nil)
                                    (skip-dynamic nil) (liquid-start-y nil))
  (let* ((fonts (ui-fonts ui))
         (pal (book-palette bk))
         (dark-txt (book-palette-dark-txt pal))
         (fg (if dark-txt *c-ivory-ink* *c-white*))
         (items (book-items bk))
         (n (length items))
         (foc-idx (if (plusp n) (clamp (book-focused-idx bk) 0 (1- n)) 0))
         (tr-obj (and (plusp n) (aref items foc-idx)))
         (ix (round x)) (iy (round y)) (iw (max 1 (round w))) (ih (max 1 (round h)))
         (lrgb (book-palette-light-rgb pal))
         (argb (book-palette-accent-rgb pal))
         (playing-p (eq (music:playback-state) :playing))
         (viewing-playing-book-p (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
         (pending-liq-rail nil)
         (pending-liq-line nil)
         (pending-play nil)
         (pending-pin nil))
    ;; 1. Stained-Glass Cathedral Chamber Backdrop + Blurred Album Art
    (unless skip-backdrop
      (draw-chamber-backdrop ui surface ix iy iw ih bk))
    ;; Silky directional stained-glass light wash on track/book change
    (when (and (not skip-dynamic) (> (ui-page-wash ui) 0.02f0))
      (let* ((pw (ui-page-wash ui))
             (wy (+ iy (round (* (if (plusp (ui-page-dir ui)) (- 1.0f0 pw) pw) ih))))
             (band (px 95))
             (peak-a (round (* pw 74.0f0))))
        (blend-vgrad-3 surface ix (- wy band) iw (* 2 band)
                       (first lrgb) (second lrgb) (third lrgb)
                       0 peak-a 0.5 0)))
    ;; 2. RISING ACOUSTIC LIQUID-LIGHT FILL (ZERO bottom slop bar!)
    (multiple-value-bind (prog-frac total-sec pos-sec liq-min-y liq-max-y level-yf liq-h bucket-y)
        (chamber-liquid-metrics ui iy ih viewing-playing-book-p)
      (declare (ignore prog-frac))
      (let* ((a0 (if dark-txt 56 78))
             (a1 (if dark-txt 26 34))
             (a2 10)
             (hot-liq (or (ui-hover-liquid ui) (eql (ui-dragging ui) :liquid))))
        (multiple-value-bind (tc-y band-y0 band-y1)
            (chamber-wave-band iy ih liq-min-y level-yf bucket-y)
          (when (and (not skip-liquid-fill) (plusp liq-h))
            (draw-chamber-liquid-below surface ix iw iy ih bucket-y liq-h
                                       (or liquid-start-y band-y1)
                                       (first lrgb) (second lrgb) (third lrgb) a0 a1 a2))
          ;; Live sound-rippling subpixel-antialiased meniscus wave across chamber!
          (unless skip-dynamic
            (let ((mr (cond ((and hot-liq dark-txt) (first argb))
                            (hot-liq 255)
                            (dark-txt (first argb))
                            (t 255)))
                  (mg (cond ((and hot-liq dark-txt) (second argb))
                            (hot-liq 235)
                            (dark-txt (second argb))
                            (t 255)))
                  (mb (cond ((and hot-liq dark-txt) (third argb))
                            (hot-liq 176)
                            (dark-txt (third argb))
                            (t 255)))
                  (ma (cond (hot-liq 248) (dark-txt 226) (t 218))))
              (draw-liquid-meniscus surface ix iw (+ iy ih) level-yf
                                    (first lrgb) (second lrgb) (third lrgb) a0
                                    mr mg mb ma hot-liq
                                    (and playing-p viewing-playing-book-p)
                                    (ui-liquid-sim ui)
                                    :a1 a1 :a2 a2 :liq-h liq-h
                                    :band-y0 band-y0 :band-y1 band-y1
                                    :grad-base-y bucket-y)))
          ;; Dedicated Vertical Optical Sight-Rail (clean luminous rail, NO dot/diamond!)
          (multiple-value-bind (rail-x rail-h)
              (draw-chamber-rail-and-timecode ui surface ix iy iw ih pal dark-txt hot-liq
                                              liq-min-y liq-max-y
                                              (if skip-dynamic (float bucket-y 0.0f0) level-yf)
                                              tc-y pos-sec total-sec
                                              :draw-timecode (not skip-dynamic))
            (when (and record-hits rail-x)
              (setf pending-liq-rail
                    (list (- rail-x (px 16)) (- liq-min-y (px 8))
                          (px 34) (+ rail-h (px 16)) liq-min-y liq-max-y)
                    pending-liq-line
                    (list (+ ix (px 22)) (- bucket-y (px 12))
                          (max 1 (- iw (px 80))) (px 38) liq-min-y liq-max-y)))))))
    ;; 3. Giant Architectural 2+4 Whisper Accent-to-Glass Track Numeral + Play Diamond + Header
    (let* ((slide-in (round (* (- 1.0f0 (ui-enter ui)) (px 24)))))
      (when tr-obj
        (draw-chamber-backdrop-numeral ui surface ix iy iw ih bk pal dark-txt :slide-in slide-in))
      ;; Play/Pause Diamond top-left of chamber
      (let* ((dx (+ ix (px 28)))
             (dy (+ iy (px 28)))
             (dr (+ (px 13) (px (* (ui-kick ui) 2.5f0)))))
        (unless skip-dynamic
          (draw-chamber-play-diamond ui surface ix iy pal dark-txt playing-p viewing-playing-book-p))
        (when record-hits
          (setf pending-play (list (- dx dr (px 8)) (- dy dr (px 8))
                                   (* 2 (+ dr (px 8))) (* 2 (+ dr (px 8)))))))
      ;; Artist // Year eyebrow + Album Name (STRICTLY NO '30 tracks' caption!)
      (let* ((hdr-x (+ ix (px 50) (round (* slide-in 0.6f0))))
             (hdr-max-w (max (px 40) (- iw (px 160))))
             (eyebrow (fit-text (format nil "~A  //  ~A" (shelf-artist sh) (book-year-or-fmt bk))
                                (fonts-mono-bold fonts) hdr-max-w))
             (alb-title (fit-text (book-name bk) (fonts-title-xl fonts) hdr-max-w)))
        (draw-text-clipped surface hdr-x (+ iy (px 11)) eyebrow
                           (fonts-mono-bold fonts) (book-palette-accent-col pal)
                           ix iy iw ih)
        (draw-text-clipped surface (+ ix (px 50) slide-in) (+ iy (px 25)) alb-title
                           (fonts-title-xl fonts) fg
                           ix iy iw ih))
      ;; Crisp Pin link top-right inside chamber (NO duplicate Back button — bottom-left wedge handles navigation!)
      (let* ((pinned-p (music:album-pinned-p (book-key bk)))
             (pin-lbl (if pinned-p "★ PINNED" "☆ PIN"))
             (pin-x (- (+ ix iw) (px 24)))
             (pin-y (+ iy (px 20))))
        (draw-text-clipped surface pin-x pin-y pin-lbl
                           (fonts-mono-bold fonts)
                           (if pinned-p (book-palette-accent-col pal) (if dark-txt *c-ivory-mute* *c-white-mute*))
                           ix iy iw ih :align :right)
        (when record-hits
          (setf pending-pin (list (- pin-x (px 68)) (+ iy (px 10)) (px 72) (px 28)))))
      ;; 4. BOUNDED METRO TRACK STREAM (0..N-1) WITH PINNED/FOLDING FIRST (01) & LAST (N) + CALM SONG RAIL
      (draw-chamber-tracks ui surface ix iy iw ih bk pal dark-txt viewing-playing-book-p
                           slide-in record-hits)
      (draw-chamber-song-rail ui surface ix iy iw ih bk pal dark-txt record-hits))
    ;; Push chamber priority hits AFTER rows so back > play > liquid-rail > liquid-line > rows
    (when record-hits
      (when pending-liq-line
        (destructuring-bind (lx ly lw lh mn mx) pending-liq-line
          (push-hit ui :liquid-line nil lx ly lw lh :min-y mn :max-y mx)))
      (when pending-liq-rail
        (destructuring-bind (lx ly lw lh mn mx) pending-liq-rail
          (setf (ui-liquid-rail-hit ui)
                (push-hit ui :liquid-rail nil lx ly lw lh :min-y mn :max-y mx))))
      (when pending-play
        (destructuring-bind (px0 py0 pw0 ph0) pending-play
          (push-hit ui :play nil px0 py0 pw0 ph0)))
      (when pending-pin
        (destructuring-bind (px0 py0 pw0 ph0) pending-pin
          (push-hit ui :pin-book nil px0 py0 pw0 ph0))))
    ;; 5. Roomy Calibrated Vertical Mullion Seismograph aligned cleanly below header!
    (unless skip-dynamic
      (draw-seismograph surface (- (+ ix iw) (px 4)) (+ iy (px 48)) (- (+ iy ih) (px 14))
                        (ui-levels ui) (ui-pulse ui)
                        (eq (music:playback-state) :playing)
                        dark-txt
                        (book-palette-accent-rgb pal)
                        (book-palette-edge-rgb pal)
                        :bars 34 :max-amp (px 36) :bar-h (max 2 (px 2))))))

(defun draw-opened-shelf-view (ui surface top-y w h &key (record-hits t))
  (let ((sh (current-shelf ui)))
    (unless sh
      (draw-bookcase-overview ui surface top-y w h :record-hits record-hits)
      (return-from draw-opened-shelf-view nil))
    (fill-rect surface 0 top-y w h *c-obsidian*)
    (let* ((si (ui-shelf-idx ui))
           (books (shelf-books sh))
           (nb (length books))
           (act-bi (clamp (ui-book-idx ui) 0 (max 0 (1- nb))))
           (total-w (loop for bk across books sum (book-weight bk)))
           (cur-x 0.0f0))
      (when (zerop total-w) (setf total-w 1.0f0))
      (dotimes (bi nb)
        (let* ((bk (aref books bi))
               (cw (* (/ (book-weight bk) total-w) w))
               (ix (round cur-x))
               (nx (if (= bi (1- nb)) w (round (+ cur-x cw))))
               (iw (max 1 (- nx ix))))
          (if (= bi act-bi)
              (draw-open-book-chamber ui surface ix top-y iw h sh si bk bi
                                      :record-hits record-hits)
              (progn
                (draw-sibling-spine ui surface ix top-y iw h si bi bk)
                (when record-hits
                  (push-hit ui :sibling-spine bi ix top-y iw h))))
          (when (plusp bi)
            (fill-rect surface ix top-y 1 h *c-gold-seam*))
          (incf cur-x cw))))))

;;; =========================================================================
;;; Drawing: State 3 — 100% Full-Bleed projectM Visualizer Mode
;;; =========================================================================

(defun draw-full-visualizer (ui surface w h)
  (let* ((fonts (ui-fonts ui))
         (pal (active-or-playing-palette ui))
         (argb (book-palette-accent-rgb pal))
         (p-item (or (playing-item ui)
                     (let ((bk (current-book ui)))
                       (and bk (plusp (length (book-items bk)))
                            (aref (book-items bk)
                                  (clamp (book-focused-idx bk) 0 (1- (length (book-items bk)))))))))
         (playing-p (eq (music:playback-state) :playing)))
    ;; Full edge-to-edge canvas (NO bookcase, NO spines, NO radial ring!)
    (cond
      ((vis:active-p)
       (fill-rect surface 0 0 w h *c-black*)
       (vis:blit-scaled surface 0 0 w h))
      ((vis:starting-p)
       (fill-vgrad surface 0 0 w h 8 14 12 4 6 6)
       (let* ((cx (truncate w 2))
              (cy (truncate h 2))
              (pulse-r (+ (px 12) (round (* (px 5) (abs (sin (* (ui-anim-t ui) 3.2f0))))))))
         (fill-diamond surface cx (- cy (px 28)) (+ pulse-r (px 5))
                       (first argb) (second argb) (third argb) 65)
         (fill-diamond surface cx (- cy (px 28)) pulse-r 245 196 76 235)
         (draw-text surface cx (+ cy (px 4))
                    "STARTING PROJECTM VISUALIZER..."
                    (fonts-mono-bold fonts) *c-gold-bright* :align :center)
         (draw-text surface cx (+ cy (px 26))
                    "Compiling shaders & loading .milk presets  ·  Press V to return"
                    (fonts-small fonts) *c-white-mute* :align :center)))
      (t
       ;; Clean bare-metal / unavailable VirGL notice (never crashes!)
       (fill-vgrad surface 0 0 w h 16 8 10 6 9 8)
       (let* ((cx (truncate w 2))
              (cy (truncate h 2))
              (reason (or (vis:error-message)
                          "VirGL 3D GPU or projectm-sys is unavailable on this display."))
              (bw (px 164)) (bh (px 28))
              (bx (- cx (truncate bw 2)))
              (by (+ cy (px 32)))
              (hov (and (eql (ui-hover-kind ui) :vis-btn) (eql (ui-hover-data ui) :exit))))
         (fill-diamond surface cx (- cy (px 40)) (px 10) 255 41 69 210)
         (draw-text surface cx (- cy (px 18))
                    "PROJECTM VISUALIZER UNAVAILABLE"
                    (fonts-mono-bold fonts) *c-gold-bright* :align :center)
         (draw-text surface cx (+ cy (px 4))
                    (fit-text reason (fonts-body fonts) (max (px 160) (- w (px 48))))
                    (fonts-body fonts) *c-white-soft* :align :center)
         (fill-rect surface bx by bw bh (if hov *c-btn-active* *c-btn-bg*))
         (stroke-rect surface bx by bw bh *c-gold* 1)
         (draw-text-centered surface bx by bw bh "RETURN TO BOOKCASE"
                             (fonts-small-bold fonts) *c-gold-bright*)
         (push-hit ui :vis-btn :exit bx by bw bh))))
    ;; Translucent bottom overlay (hide/show with H)
    (when (ui-vis-hud-visible ui)
      (let* ((hud-h (px 38))
             (by (- h hud-h)))
        (multiple-value-bind (frac total-sec pos-sec has-voice) (playback-fraction ui)
          (declare (ignore total-sec pos-sec has-voice))
          (fill-rect surface 0 by w hud-h *c-vis-hud*)
          ;; Progress hairline along top of bottom overlay (interactive scrub!)
          (fill-rect surface 0 by w (px 2) (make-colour-octets 255 255 255 42))
          (when (plusp frac)
            (fill-rect surface 0 by (max 1 (round (* w frac))) (px 2)
                       (book-palette-accent-col pal)))
          (push-hit ui :vis-seek nil 0 (- by (px 6)) w (px 14))
          ;; Left: Play/Pause diamond + Track number & Title
          (let* ((dx (px 20))
                 (dy (+ by (truncate hud-h 2)))
                 (dr (px 9)))
            (fill-diamond surface dx dy dr (first argb) (second argb) (third argb)
                          (if playing-p 245 120))
            (let ((gcol (if (and playing-p (light-accent-p pal)) *c-obsidian* *c-white*)))
              (if playing-p
                  (draw-pause-glyph surface dx dy (px 4) gcol)
                  (draw-play-glyph surface dx dy (px 4) gcol)))
            (push-hit ui :play nil (- dx dr (px 6)) by (* 2 (+ dr (px 6))) hud-h))
          ;; Right: Preset switcher [◂] Preset Name [▸] [R] [EXIT]
          (let* ((btn-h (px 22))
                 (btn-y (+ by (truncate (- hud-h btn-h) 2)))
                 (gap (px 5))
                 (exit-w (px 42))
                 (rnd-w (px 36))
                 (arr-w (px 22))
                 (rx (- w (px 10))))
            (flet ((hud-btn (id bx bw lbl)
                     (let ((hov (and (eql (ui-hover-kind ui) :vis-btn)
                                     (eql (ui-hover-data ui) id))))
                       (fill-rect surface bx btn-y bw btn-h (if hov *c-vis-pill-hi* *c-vis-pill*))
                       (stroke-rect surface bx btn-y bw btn-h
                                    (if hov *c-gold* *c-border-soft*) 1)
                       (draw-text-centered surface bx btn-y bw btn-h lbl
                                           (fonts-mono-bold fonts)
                                           (if hov *c-gold-bright* *c-white*))
                       (push-hit ui :vis-btn id bx btn-y bw btn-h))))
              (decf rx exit-w)
              (hud-btn :exit rx exit-w "BOOK")
              (decf rx (+ gap rnd-w))
              (hud-btn :rand rx rnd-w "RND")
              (decf rx (+ gap arr-w))
              (hud-btn :next rx arr-w "▸")
              (let* ((raw-preset (or (ui-vis-preset-name ui)
                                     (if (vis:active-p) "Default Preset" "No Preset")))
                     (preset-max (max (px 80) (min (px 240) (truncate w 3))))
                     (preset-lbl (fit-text raw-preset (fonts-mono fonts) preset-max))
                     (pw (+ (font:string-display-width preset-lbl (fonts-mono fonts)) (px 12))))
                (decf rx (+ gap pw))
                (draw-text surface (+ rx (truncate pw 2))
                           (+ by (truncate (- hud-h (font:line-height (fonts-mono fonts))) 2))
                           preset-lbl (fonts-mono fonts) *c-gold-bright* :align :center)
                (decf rx (+ gap arr-w))
                (hud-btn :prev rx arr-w "◂")
                ;; Left track title fits cleanly in remaining space
                (let* ((tx (px 38))
                       (t-avail (max (px 40) (- rx tx (px 12))))
                       (rst (and (music:radio-active-p) radio:*active-station*))
                       (t-lbl (cond
                                (rst (format nil "~A  ·  ~A"
                                             (radio:radio-station-name rst)
                                             (radio:radio-station-icy rst)))
                                (p-item (format nil "~A  ~A"
                                                (book-item-num-str p-item)
                                                (book-item-display-title p-item)))
                                (t "No track playing"))))
                  (draw-text surface tx
                             (+ by (truncate (- hud-h (font:line-height (fonts-body-bold fonts))) 2))
                             (fit-text t-lbl (fonts-body-bold fonts) t-avail)
                             (fonts-body-bold fonts) *c-white*))))))))))

;;; =========================================================================
;;; Drawing: State 4 — Compact Pocket Cathedral Widget Mode (MINI)
;;; =========================================================================

(defun draw-mini-widget (ui surface w h)
  "Modern chrome-free Pocket Widget Mode (MINI) — adapts seamlessly between Astrolabe Radio
Observatory style and Jewel Cathedral Local Album style with borderless micro-glyph controls."
  (let* ((fonts (ui-fonts ui))
         (radio-view-p (or (ui-radio-mode ui) (music:radio-active-p)))
         (rst (when radio-view-p
                (or radio:*active-station*
                    (and (plusp (length radio:*radio-stations*))
                         (aref radio:*radio-stations* 0)))))
         (bk (unless rst (or (playing-book ui) (current-book ui))))
         (pal (if bk (book-palette bk) (palette-for-index 0)))
         (dark-txt (if rst nil (book-palette-dark-txt pal)))
         (fg (if dark-txt *c-ivory-ink* *c-white*))
         (fg-mute (if dark-txt *c-ivory-mute* *c-white-mute*))
         (bg-top (if rst (radio:radio-station-bg0 rst) (book-palette-bg-top-rgb pal)))
         (bg-bot (if rst (radio:radio-station-bg1 rst) (book-palette-bg-bot-rgb pal)))
         (argb (if rst (radio:radio-station-tint rst) (book-palette-accent-rgb pal)))
         (ergb (if rst '(224 234 250) (book-palette-edge-rgb pal)))
         (accent-col (make-colour-octets (first argb) (second argb) (third argb) 255))
         (p-item (unless rst
                   (or (playing-item ui)
                       (and bk (plusp (length (book-items bk)))
                            (aref (book-items bk)
                                  (clamp (book-focused-idx bk) 0 (1- (length (book-items bk)))))))))
         (playing-p (eq (music:playback-state) :playing))
         (pulse (clamp (ui-pulse ui) 0.0f0 1.0f0)))
    ;; 1. Backdrop gradient + faded blurred artwork wash (Observatory Sky for Radio, Cathedral for Local)
    (fill-vgrad surface 0 0 w h
                (first bg-top) (second bg-top) (third bg-top)
                (first bg-bot) (second bg-bot) (third bg-bot))
    (cond
      (rst
       (let ((blurred (and (fboundp 'ensure-station-blurred-art)
                           (funcall 'ensure-station-blurred-art ui rst))))
         (when blurred
           (blit-surface-cover-bilinear-tinted blurred surface 0 0 w h 52)
           (blend-vgrad-3 surface 0 0 w h
                          (first bg-top) (second bg-top) (third bg-top)
                          125 85 0.5f0 140)))
       ;; Soft Moonstone Silver hairline top & bottom
       (fill-rect surface 0 0 w 1 (make-colour-octets 214 226 248 68))
       (fill-rect surface 0 (1- h) w 1 (make-colour-octets 214 226 248 56)))
      (t
       (let ((blurred (and bk (book-blurred-cover-surface ui bk))))
         (when blurred
           (blit-surface-cover-bilinear-tinted
            blurred surface 0 0 w h (if dark-txt 62 110))
           (if dark-txt
               (blend-vgrad-3 surface 0 0 w h 244 242 232 100 68 0.5f0 110)
               (blend-vgrad-3 surface 0 0 w h
                              (first bg-top) (second bg-top) (third bg-top)
                              115 78 0.5f0 130))))
       (fill-rect surface 0 0 w 1 *c-gold-seam*)
       (fill-rect surface 0 (1- h) w 1 *c-gold-seam*)))
    ;; 2. Left 84x84 Square Artwork / Astrolabe Observatory Lens Tile
    (let* ((pad (px 10))
           (cov-sz (max (px 48) (min (px 84) (- h (* 2 pad)))))
           (cov-x pad)
           (cov-y (truncate (- h cov-sz) 2)))
      (cond
        (rst
         (let* ((lcx (+ cov-x (truncate cov-sz 2)))
                (lcy (+ cov-y (truncate cov-sz 2)))
                (tr (first argb)) (tg (second argb)) (tb (third argb))
                (hov-p (eql (ui-hover-kind ui) :play)))
           ;; Nocturnal glass Observatory tile with concentric orbital rings & station code
           (fill-rect surface cov-x cov-y cov-sz cov-sz (make-colour-octets 6 10 20 185))
           (fill-circle surface lcx lcy (* (float cov-sz 0.0f0) 0.44f0)
                        tr tg tb (if playing-p (+ 34 (round (* pulse 42.0f0))) 22))
           (stroke-circle surface lcx lcy (* (float cov-sz 0.0f0) 0.40f0)
                          tr tg tb (if playing-p 170 95) 1.25f0)
           (stroke-circle surface lcx lcy (* (float cov-sz 0.0f0) 0.27f0)
                          224 234 250 (if hov-p 145 76) 1.0f0)
           (draw-text-centered surface cov-x (- cov-y (px 2)) cov-sz cov-sz
                               (radio:radio-station-code rst) (fonts-title-xl fonts)
                               (if hov-p *c-white* (make-colour-octets 238 245 255 245)))
           ;; Small pulsing live dot at bottom of lens tile
           (let ((dr (if playing-p 255 170)))
             (fill-circle surface lcx (+ cov-y cov-sz (- (px 11))) 3.0f0
                          (if playing-p tr 185) (if playing-p tg 198) (if playing-p tb 220) dr))
           (stroke-rect surface cov-x cov-y cov-sz cov-sz
                        (if hov-p (make-colour-octets tr tg tb 210)
                            (make-colour-octets 214 226 248 92))
                        1)
           (push-hit ui :play nil cov-x cov-y cov-sz cov-sz)))
        (bk
         (draw-cover-art-tile ui surface bk cov-x cov-y cov-sz cov-sz)
         (stroke-rect surface cov-x cov-y cov-sz cov-sz *c-gold-rib* 1)
         (push-hit ui :play nil cov-x cov-y cov-sz cov-sz)))
      ;; 3. Center Content Column (Zero Legacy Boxed Buttons!)
      (let* ((cx (+ cov-x cov-sz (px 12)))
             (right-edge (- w (px 24)))
             (cw (max (px 100) (- right-edge cx))))
        ;; Top row: Station / Album header + sleek borderless micro-glyphs (expanding-box FULL + bold V [+ album chevrons for local])
        (let* ((gy (px 10))
               (box-sz (px 12))
               (in-sz (px 6))
               (rx right-edge)
               (hov-f (and (eql (ui-hover-kind ui) :mini-btn) (eql (ui-hover-data ui) :full)))
               (hov-v (and (eql (ui-hover-kind ui) :mini-btn) (eql (ui-hover-data ui) :vis)))
               (glyph-base (if dark-txt (make-colour-octets 13 46 34 155)
                               (make-colour-octets 235 242 255 150)))
               (f-col (cond (hov-f (if dark-txt *c-ivory-ink* *c-white*))
                            (rst (make-colour-octets 224 234 250 185))
                            (t glyph-base)))
               (v-col (cond ((ui-vis-mode ui) *c-gold-bright*)
                            (hov-v (if dark-txt *c-ivory-ink* *c-white*))
                            (t glyph-base))))
          ;; Expanding-box icon (:full -> restore full window; inverse of shrinking-box MINI glyph!)
          (decf rx box-sz)
          (stroke-rect surface rx gy box-sz box-sz f-col 1)
          (fill-rect surface (+ rx 1) (+ gy 1) in-sz in-sz f-col)
          (let ((lr (if dark-txt 13 235))
                (lg (if dark-txt 46 242))
                (lb (if dark-txt 34 255))
                (la (if hov-f 250 165)))
            (draw-line-aa surface (+ rx (px 7)) (+ gy (px 7))
                          (+ rx (- box-sz (px 2))) (+ gy (- box-sz (px 2)))
                          lr lg lb la 1.15f0))
          (push-hit ui :mini-btn :full (- rx (px 4)) (- gy (px 4)) (+ box-sz (px 8)) (+ box-sz (px 8)))
          ;; Crisp bold V (:vis -> visualizer toggle)
          (decf rx (px 20))
          (draw-text surface rx (- gy (px 1)) "V" (fonts-mono-bold fonts) v-col)
          (push-hit ui :mini-btn :vis (- rx (px 4)) (- gy (px 4)) (px 16) (+ box-sz (px 8)))
          ;; Local mode only: subtle borderless album-cycle chevrons ‹ › (Radio uses bottom ◂ ▸ directly!)
          (unless rst
            (let ((hov-an (and (eql (ui-hover-kind ui) :mini-btn) (eql (ui-hover-data ui) :alb-next)))
                  (hov-ap (and (eql (ui-hover-kind ui) :mini-btn) (eql (ui-hover-data ui) :alb-prev))))
              (decf rx (px 16))
              (draw-text surface rx (- gy (px 1)) "›" (fonts-mono-bold fonts)
                         (if hov-an (if dark-txt *c-ivory-ink* *c-white*) glyph-base))
              (push-hit ui :mini-btn :alb-next (- rx (px 3)) (- gy (px 4)) (px 14) (+ box-sz (px 8)))
              (decf rx (px 14))
              (draw-text surface rx (- gy (px 1)) "‹" (fonts-mono-bold fonts)
                         (if hov-ap (if dark-txt *c-ivory-ink* *c-white*) glyph-base))
              (push-hit ui :mini-btn :alb-prev (- rx (px 3)) (- gy (px 4)) (px 14) (+ box-sz (px 8)))))
          ;; Left meta header
          (let* ((meta (cond
                         (rst
                          (if (and (radio:radio-station-genre rst)
                                   (plusp (length (radio:radio-station-genre rst))))
                              (format nil "~A  ·  ~A"
                                      (string-upcase (radio:radio-station-name rst))
                                      (string-upcase (radio:radio-station-genre rst)))
                              (format nil "ASTROLABE  ·  ~A"
                                      (string-upcase (radio:radio-station-name rst)))))
                         (bk (format nil "~A · ~A" (book-artist bk) (book-name bk)))
                         (t "CATHEDRAL BOOKCASE")))
                 (m-avail (max (px 30) (- rx cx (px 8)))))
            (draw-text surface cx gy
                       (fit-text meta (fonts-mono-bold fonts) m-avail)
                       (fonts-mono-bold fonts) accent-col)))
        ;; Middle row: Track Title (with subtle favorite replay underscore in Radio!) + LIVE/Timecode
        (multiple-value-bind (frac total-sec pos-sec has-voice) (playback-fraction ui)
          (declare (ignore has-voice))
          (let* ((mid-y (px 36))
                 (status-str (cond
                               ((not rst) (format nil "~A / ~A" (clock-text pos-sec) (clock-text total-sec)))
                               ((eq radio:*radio-status* :connecting) "TUNING")
                               ((eq radio:*radio-status* :buffering) "BUFFER")
                               ((eq radio:*radio-status* :reconnecting) "RECONN")
                               ((eq radio:*radio-status* :error) "OFFLINE")
                               (playing-p "● LIVE")
                               ((eq (music:playback-state) :paused) "PAUSED")
                               (t "READY")))
                 (status-col (cond
                               ((not rst) fg-mute)
                               ((eq radio:*radio-status* :error) *c-error*)
                               ((member radio:*radio-status* '(:connecting :buffering :reconnecting))
                                *c-gold-bright*)
                               (playing-p accent-col)
                               (t (make-colour-octets 186 200 226 175))))
                 (tc-w (font:string-display-width status-str (fonts-mono-bold fonts)))
                 (title-avail (max (px 40) (- cw tc-w (px 10))))
                 (raw-title (cond
                              (rst (radio:radio-station-icy rst))
                              (p-item (book-item-display-title p-item))
                              (t "No tracks loaded")))
                 (fitted-title (fit-text raw-title (fonts-body-bold fonts) title-avail)))
            (draw-text surface cx mid-y fitted-title (fonts-body-bold fonts) fg)
            ;; Subtle favorite replay underscore in Radio Mini
            (when (and rst (radio:track-favorited-p raw-title))
              (let ((tw (min title-avail (font:string-display-width fitted-title (fonts-body-bold fonts)))))
                (fill-rect surface cx (+ mid-y (px 15)) tw 1
                           (make-colour-octets (first argb) (second argb) (third argb) 115))))
            (draw-text-direct-clipped surface right-edge (+ mid-y (px 1)) status-str
                                      (fonts-mono-bold fonts) status-col
                                      cx mid-y cw (px 22) :align :right)
            ;; Bottom row: Borderless ◂ · Play/Pause Diamond · ▸ + Live Signal Strip (Radio) OR Scrub Hairline (Local)
            (let* ((ctrl-y (- h (px 22)))
                   (prev-x cx)
                   (play-cx (+ cx (px 32)))
                   (next-x (+ cx (px 50)))
                   (dr (px 10))
                   (hov-pr (and (eql (ui-hover-kind ui) :mini-btn) (eql (ui-hover-data ui) :prev)))
                   (hov-nx (and (eql (ui-hover-kind ui) :mini-btn) (eql (ui-hover-data ui) :next)))
                   (hov-pl (eql (ui-hover-kind ui) :play))
                   (gcol (if (and playing-p (or rst (light-accent-p pal))) *c-obsidian*
                             (if (and (not playing-p) dark-txt) *c-ivory-ink* *c-white*))))
              ;; Prev (Local track OR Radio station!)
              (draw-text-centered surface prev-x (- ctrl-y (px 10)) (px 18) (px 20)
                                  "◂" (fonts-mono-bold fonts)
                                  (if hov-pr (if dark-txt *c-ivory-ink* *c-white*) fg-mute))
              (push-hit ui :mini-btn :prev prev-x (- ctrl-y (px 10)) (px 18) (px 20))
              ;; Play/Pause Diamond
              (fill-diamond surface play-cx ctrl-y dr (first argb) (second argb) (third argb)
                            (cond (playing-p 255) (hov-pl 215) (t 150)))
              (if playing-p
                  (draw-pause-glyph surface play-cx ctrl-y (px 4) gcol)
                  (draw-play-glyph surface play-cx ctrl-y (px 4) gcol))
              (push-hit ui :play nil (- play-cx dr (px 4)) (- ctrl-y dr (px 4))
                        (* 2 (+ dr (px 4))) (* 2 (+ dr (px 4))))
              ;; Next (Local track OR Radio station!)
              (draw-text-centered surface next-x (- ctrl-y (px 10)) (px 18) (px 20)
                                  "▸" (fonts-mono-bold fonts)
                                  (if hov-nx (if dark-txt *c-ivory-ink* *c-white*) fg-mute))
              (push-hit ui :mini-btn :next next-x (- ctrl-y (px 10)) (px 18) (px 20))
              ;; Right strip: Live telemetry line in Radio (NO broken scrub bar!), interactive scrub hairline in Local
              (let* ((sx (+ next-x (px 24)))
                     (sw (max (px 40) (- right-edge sx))))
                (cond
                  (rst
                   (let* ((br (radio:radio-station-bitrate rst))
                          (lis (radio:radio-station-listeners rst))
                          (info (cond
                                  ((and (plusp lis) (plusp br))
                                   (format nil "~Dk · ~:D listening" br lis))
                                  ((plusp br) (format nil "~Dk MP3" br))
                                  (t "ICECAST LIVE")))
                          (iw (font:string-display-width info (fonts-small fonts)))
                          (bar-w (max (px 18) (- sw iw (px 10))))
                          (bar-y (- ctrl-y 1)))
                     ;; Subtle reactive live signal ribbon
                     (fill-rect surface sx bar-y bar-w 2
                                (make-colour-octets 214 226 248 36))
                     (when playing-p
                       (let ((lit (max 4 (min bar-w (round (* bar-w (+ 0.22f0 (* pulse 0.78f0))))))))
                         (fill-rect surface sx bar-y lit 2
                                    (make-colour-octets (first argb) (second argb) (third argb) 195))))
                     (draw-text-direct-clipped surface right-edge (- ctrl-y (px 6)) info
                                               (fonts-small fonts) (make-colour-octets 188 202 228 165)
                                               sx (- ctrl-y (px 10)) sw (px 20) :align :right)))
                  (t
                   (let* ((sy (- ctrl-y (px 2)))
                          (sh (px 3)))
                     (fill-rect surface sx sy sw sh
                                (if dark-txt (make-colour-octets 13 46 34 44)
                                    (make-colour-octets 255 255 255 44)))
                     (when (plusp frac)
                       (fill-rect surface sx sy (max 1 (round (* sw frac))) sh accent-col))
                     (push-hit ui :mini-seek nil sx (- sy (px 10)) sw (+ sh (px 20))))))))))))
    ;; 4. Far right mini vertical mullion seismograph (calibrated bottom->top, ZERO white dots!)
    (draw-seismograph surface (- w (px 4)) (px 10) (- h (px 10))
                      (ui-levels ui) (ui-pulse ui)
                      playing-p dark-txt
                      argb ergb
                      :bars 18 :max-amp (px 16) :bar-h 2)))

;;; =========================================================================
;;; Master Offscreen Frame Composition & Atomic Blit
;;; =========================================================================

(defun compute-overview-static-key (ui cw ch)
  (list :overview cw ch
        (ui-square-mode ui)
        (round (* (ui-morph-anim ui) 100.0f0))
        (round (* (ui-crest-hover ui) 100.0f0))
        (round (ui-shelf-scroll ui))
        (ui-hover-kind ui)
        (ui-hover-data ui)
        (ui-hover-shelf ui)
        (ui-hover-book ui)
        (ui-play-shelf ui)
        (ui-play-book ui)
        (music:playback-state)
        (and music::*playlist* (music:playlist-repeat music::*playlist*))
        (and music::*playlist* (music:playlist-shuffle music::*playlist*))
        radio:*radio-generation*
        (ui-message ui)
        (hash-table-count (ui-cover-map ui))
        (ui-library-gen ui)
        (ui-shell-springs-active ui)))

(defun compute-chamber-static-key (ui cw ch)
  (let* ((sh (current-shelf ui))
         (books (and sh (shelf-books sh))))
    (list :chamber cw ch
          (ui-shelf-idx ui)
          (ui-book-idx ui)
          (when books (map 'list (lambda (b) (round (* (book-weight b) 100.0f0))) books))
          (when (member (ui-hover-kind ui) '(:top-btn :wedge))
            (cons (ui-hover-kind ui) (ui-hover-data ui)))
          (ui-hover-shelf ui)
          (ui-hover-book ui)
          (ui-play-shelf ui)
          (ui-play-book ui)
          (music:playback-state)
          (ui-message ui)
          (hash-table-count (ui-cover-map ui))
          (ui-library-gen ui))))

(defun render-chamber-static-shell (ui surface top-y w h)
  "Render static sibling spines + active chamber blurred backdrop into SURFACE (100% full-bleed!).
Returns (values sh si bk bi ix iy iw ih) for the active chamber."
  (let ((sh (current-shelf ui)))
    (unless sh
      (return-from render-chamber-static-shell nil))
    (fill-rect surface 0 top-y w h *c-obsidian*)
    (let* ((si (ui-shelf-idx ui))
           (books (shelf-books sh))
           (nb (length books))
           (act-bi (clamp (ui-book-idx ui) 0 (max 0 (1- nb))))
           (total-w (loop for bk across books sum (book-weight bk)))
           (cur-x 0.0f0)
           (act-bk nil) (act-ix 0) (act-iw 1))
      (when (zerop total-w) (setf total-w 1.0f0))
      (dotimes (bi nb)
        (let* ((bk (aref books bi))
               (cw (* (/ (book-weight bk) total-w) w))
               (ix (round cur-x))
               (nx (if (= bi (1- nb)) w (round (+ cur-x cw))))
               (iw (max 1 (- nx ix))))
          (if (= bi act-bi)
              (progn
                (setf act-bk bk act-ix ix act-iw iw)
                (draw-chamber-backdrop ui surface ix top-y iw h bk))
              (progn
                (draw-sibling-spine ui surface ix top-y iw h si bi bk)
                (push-hit ui :sibling-spine bi ix top-y iw h)))
          (when (plusp bi)
            (fill-rect surface ix top-y 1 h *c-gold-seam*))
          (incf cur-x cw)))
      (values sh si act-bk act-bi act-ix top-y act-iw h))))

(defun draw-ui (ui)
  (when (ui-dirty ui)
    (let ((fb (comp:window-buffer (ui-window ui))))
      ;; Guard against compositor swapping window-buffer just before resize-event arrives
      (when (or (/= (gui:surface-width fb) (layout-fw (ui-layout ui)))
                (/= (gui:surface-height fb) (layout-fh (ui-layout ui))))
        (setf (ui-layout ui) (compute-layout (ui-frame ui) fb)
              (ui-static-key ui) nil
              (ui-trans-key ui) nil
              (ui-chamber-base-key ui) nil))
      (let* ((layout (ui-layout ui))
             (cw (layout-cw layout))
             (ch (layout-ch layout))
             (cx (layout-cx layout))
             (cy (layout-cy layout))
             (top-h (layout-top-h layout))
             (body-h (max 1 (- ch top-h)))
             (buf (ensure-backbuffer ui))
             (dmg-x 0) (dmg-y 0) (dmg-w cw) (dmg-h ch)
             (blitted-p nil))
        (cond
          ((ui-vis-mode ui)
           (setf (ui-static-key ui) nil
                 (ui-chamber-base-key ui) nil
                 (ui-trans-key ui) nil
                 (ui-hits ui) nil
                 (ui-liquid-rail-hit ui) nil)
           (draw-full-visualizer ui buf cw ch)
           (draw-floating-toast ui buf cw ch
                                :offset-bot (if (ui-vis-hud-visible ui) (px 40) 0)))
          ((ui-mini-mode ui)
           (setf (ui-static-key ui) nil
                 (ui-chamber-base-key ui) nil
                 (ui-trans-key ui) nil
                 (ui-hits ui) nil
                 (ui-liquid-rail-hit ui) nil)
           (draw-mini-widget ui buf cw ch)
           (draw-floating-toast ui buf cw ch))
          ((ui-folders-mode ui)
           (setf (ui-static-key ui) nil
                 (ui-chamber-base-key ui) nil
                 (ui-trans-key ui) nil
                 (ui-hits ui) nil
                 (ui-liquid-rail-hit ui) nil)
           (draw-folders-manager ui buf top-h cw body-h)
           (draw-mini-vis-glyphs ui buf cw ch)
           (draw-mode-wedge ui buf cw ch)
           (draw-floating-toast ui buf cw ch))
          ;; Smooth 60 FPS Astrolabe Iris Aperture Wipe between Library and Radio!
          ((and (> (ui-radio-anim ui) 0.01f0) (< (ui-radio-anim ui) 0.99f0))
           (let* ((ra (ui-radio-anim ui))
                  (e (* ra ra (- 3.0f0 (* 2.0f0 ra))))
                  (sbuf (ensure-static-buffer ui))
                  (tbuf (ensure-trans-buffer ui))
                  (tkey (list :radio-iris cw ch (ui-book-open ui) (ui-shelf-idx ui)
                              (ui-book-idx ui) (ui-square-mode ui)))
                  (icx (truncate cw 2))
                  (icy (px 12))
                  (max-r (+ (sqrt (+ (* (float icx 0.0f0) (float icx 0.0f0))
                                     (* (float ch 0.0f0) (float ch 0.0f0))))
                            (float (px 48) 0.0f0))))
             (unless (equal tkey (ui-trans-key ui))
               (setf (ui-static-key ui) nil
                     (ui-chamber-base-key ui) nil
                     (ui-hits ui) nil
                     (ui-liquid-rail-hit ui) nil)
               (when (fboundp 'invalidate-astrolabe-bg-cache)
                 (funcall 'invalidate-astrolabe-bg-cache ui))
               (if (and (ui-book-open ui) (current-shelf ui))
                   (progn
                     (draw-opened-shelf-view ui sbuf top-h cw body-h :record-hits nil)
                     (let* ((bk (current-book ui))
                            (dt (and bk (book-palette-dark-txt (book-palette bk)))))
                       (draw-mini-vis-glyphs ui sbuf cw ch :dark-txt dt)
                       (draw-mode-wedge ui sbuf cw ch)))
                   (progn
                     (draw-bookcase-overview ui sbuf top-h cw body-h
                                             :record-hits nil :draw-seismograph t)
                     (draw-bookcase-chrome ui sbuf cw ch)))
               (setf (ui-trans-key ui) tkey))
             (setf (ui-hits ui) nil
                   (ui-liquid-rail-hit ui) nil)
             (when (fboundp 'draw-astrolabe-radio)
               (funcall 'draw-astrolabe-radio ui tbuf cw ch :use-sbuf nil))
             (draw-mini-vis-glyphs ui tbuf cw ch)
             (draw-mode-wedge ui tbuf cw ch)
             (blend-iris-wipe sbuf tbuf buf icx icy (* max-r e) (float (px 20) 0.0f0))
             (draw-floating-toast ui buf cw ch)))
          ((ui-radio-mode ui)
           (setf (ui-static-key ui) nil
                 (ui-chamber-base-key ui) nil
                 (ui-trans-key ui) nil
                 (ui-hits ui) nil
                 (ui-liquid-rail-hit ui) nil)
           (when (fboundp 'draw-astrolabe-radio)
             (funcall 'draw-astrolabe-radio ui buf cw ch :use-sbuf t))
           (draw-mini-vis-glyphs ui buf cw ch)
           (draw-mode-wedge ui buf cw ch)
           (draw-floating-toast ui buf cw ch))
          (t
           (let ((oa (ui-open-anim ui)))
             (cond
               ;; Fast cached Bookcase Overview: only repaint narrow left marquee + right seismograph!
               ((and (< oa 0.02f0) (plusp (length (ui-shelves ui))))
                (setf (ui-trans-key ui) nil
                      (ui-chamber-base-key ui) nil)
                (let* ((sbuf (ensure-static-buffer ui))
                       (key (compute-overview-static-key ui cw ch))
                       (strip-w (min cw (px 36)))
                       (strip-x (- cw strip-w))
                       (rail-w (min cw (px 24)))
                       (rail-h (max 1 (- ch (px 66)))))
                  (cond
                    ((and (not (ui-shell-springs-active ui))
                          (equal key (ui-static-key ui)))
                     (setf (ui-hits ui) (copy-list (ui-static-hits ui)))
                     ;; Restore & redraw ONLY the narrow left vertical marquee + right seismograph!
                     (gui:bitblt :set rail-w rail-h sbuf 0 0 buf 0 0)
                     (draw-left-marquee ui buf ch)
                     (gui:bitblt :set strip-w body-h sbuf strip-x top-h buf strip-x top-h)
                     (let ((pal (active-or-playing-palette ui)))
                       (draw-seismograph buf (- cw (px 5)) (+ top-h (px 14)) (- ch (px 14))
                                         (ui-levels ui) (ui-pulse ui)
                                         (eq (music:playback-state) :playing)
                                         nil
                                         (book-palette-accent-rgb pal)
                                         (book-palette-edge-rgb pal)
                                         :bars 34 :max-amp (px 26) :bar-h (max 2 (px 2))))
                     ;; Commit strictly the two narrow vertical strips!
                     (gui:bitblt :set rail-w rail-h buf 0 0 fb cx cy)
                     (comp:damage-window (ui-window ui) cx cy rail-w rail-h)
                     (gui:bitblt :set strip-w body-h buf strip-x top-h fb (+ cx strip-x) (+ cy top-h))
                     (comp:damage-window (ui-window ui) (+ cx strip-x) (+ cy top-h) strip-w body-h)
                     (setf blitted-p t))
                    (t
                     (setf (ui-hits ui) nil
                           (ui-liquid-rail-hit ui) nil)
                     (draw-bookcase-overview ui sbuf top-h cw body-h
                                             :record-hits t :draw-seismograph nil)
                     (draw-bookcase-chrome ui sbuf cw ch :draw-marquee nil)
                     (setf (ui-static-hits ui) (copy-list (ui-hits ui))
                           (ui-static-key ui) (unless (ui-shell-springs-active ui) key))
                     (gui:bitblt :set cw ch sbuf 0 0 buf 0 0)
                     (draw-left-marquee ui buf ch)
                     (let ((pal (active-or-playing-palette ui)))
                       (draw-seismograph buf (- cw (px 5)) (+ top-h (px 14)) (- ch (px 14))
                                         (ui-levels ui) (ui-pulse ui)
                                         (eq (music:playback-state) :playing)
                                         nil
                                         (book-palette-accent-rgb pal)
                                         (book-palette-edge-rgb pal)
                                         :bars 34 :max-amp (px 26) :bar-h (max 2 (px 2))))))))
               ;; Opened Chamber: decoupled shell cache (blurred art) + tight 3-rect 50 FPS animation!
               ((and (> oa 0.98f0) (current-shelf ui))
                (setf (ui-trans-key ui) nil)
                (let* ((sbuf (ensure-static-buffer ui))
                       (key (compute-chamber-static-key ui cw ch))
                       (sh (current-shelf ui))
                       (si (ui-shelf-idx ui))
                       (books (shelf-books sh))
                       (bi (clamp (ui-book-idx ui) 0 (max 0 (1- (length books)))))
                       (bk (aref books bi))
                       (pal (book-palette bk))
                       (dark-txt (book-palette-dark-txt pal))
                       (lrgb (book-palette-light-rgb pal))
                       (argb (book-palette-accent-rgb pal))
                       (playing-p (eq (music:playback-state) :playing))
                       (viewing-playing-p (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
                       (shell-hit-p (and (not (ui-shell-springs-active ui))
                                         (equal key (ui-static-key ui))
                                         (ui-chamber-rect ui)))
                       (book-scroll-settled-p
                         (and (<= (abs (- (float (book-focused-idx bk) 0.0f0) (book-scroll-pos bk))) 0.005f0)
                              (<= (abs (book-scroll-vel bk)) 0.005f0)))
                       (settled-p (and (not (ui-shell-springs-active ui))
                                       book-scroll-settled-p
                                       (<= (ui-page-wash ui) 0.02f0)
                                       (>= (ui-enter ui) 0.998f0))))
                  ;; Step A: Ensure static shell (blurred backdrop + sibling spines + topbar) in SBUF
                  (unless shell-hit-p
                    (setf (ui-hits ui) nil
                          (ui-liquid-rail-hit ui) nil
                          (ui-chamber-base-key ui) nil)
                    (multiple-value-bind (rsh rsi rbk rbi ix iy iw ih)
                        (render-chamber-static-shell ui sbuf top-h cw body-h)
                      (declare (ignore rsh rsi rbk rbi))
                      (setf (ui-static-hits ui) (copy-list (ui-hits ui))
                            (ui-chamber-rect ui) (list ix iy iw ih)
                            (ui-static-key ui) (unless (ui-shell-springs-active ui) key))
                      (gui:bitblt :set cw ch sbuf 0 0 buf 0 0)))
                  (destructuring-bind (ix iy iw ih) (ui-chamber-rect ui)
                    (cond
                      ;; Step B: Settled Chamber -> tight 3-rect dirty-band 50 FPS path!
                      (settled-p
                       (multiple-value-bind (pf total-sec pos-sec liq-min-y liq-max-y level-yf liq-h bucket-y)
                           (chamber-liquid-metrics ui iy ih viewing-playing-p)
                         (declare (ignore pf))
                         (multiple-value-bind (tc-y band-y0 band-y1)
                             (chamber-wave-band iy ih liq-min-y level-yf bucket-y)
                           (let* ((tbuf (ensure-trans-buffer ui))
                                  (items (book-items bk))
                                  (foc-idx (if (plusp (length items))
                                               (clamp (book-focused-idx bk) 0 (1- (length items)))
                                               0))
                                  (hot-liq (or (ui-hover-liquid ui) (eql (ui-dragging ui) :liquid)))
                                  (pinned-p (music:album-pinned-p (book-key bk)))
                                  (a0 (if dark-txt 56 78))
                                  (a1 (if dark-txt 26 34))
                                  (a2 10)
                                  ;; Key on 16px BUCKET-Y so TBUF rebuilds 16x less often!
                                  (bkey (list key bucket-y band-y0 band-y1 foc-idx
                                              (ui-play-tr ui) (ui-hover-row ui)
                                              (or (eql (ui-hover-kind ui) :song-rail)
                                                  (eql (ui-dragging ui) :song-rail))
                                              (and music::*playlist* (music:playlist-repeat music::*playlist*))
                                              (and music::*playlist* (music:playlist-shuffle music::*playlist*))
                                              hot-liq playing-p pinned-p))
                                  (base-hit-p (and shell-hit-p (equal bkey (ui-chamber-base-key ui))))
                                  (band-h (max 0 (- band-y1 band-y0)))
                                  (seismo-w (min iw (px 44)))
                                  (seismo-x (- (+ ix iw) seismo-w))
                                  (seismo-y (+ iy (px 46)))
                                  (seismo-h (max 0 (- ih (px 58))))
                                  (mr (cond ((and hot-liq dark-txt) (first argb))
                                            (hot-liq 255)
                                            (dark-txt (first argb))
                                            (t 255)))
                                  (mg (cond ((and hot-liq dark-txt) (second argb))
                                            (hot-liq 235)
                                            (dark-txt (second argb))
                                            (t 255)))
                                  (mb (cond ((and hot-liq dark-txt) (third argb))
                                            (hot-liq 176)
                                            (dark-txt (third argb))
                                            (t 255)))
                                  (ma (cond (hot-liq 248) (dark-txt 226) (t 218))))
                             (unless base-hit-p
                               ;; Rebuild cached full static chamber in TBUF (liquid below band-y1 + header + tracks + chrome)
                               (gui:bitblt :set cw ch sbuf 0 0 tbuf 0 0)
                               (setf (ui-hits ui) (copy-list (ui-static-hits ui))
                                     (ui-liquid-rail-hit ui) nil)
                               (draw-open-book-chamber ui tbuf ix iy iw ih sh si bk bi
                                                       :record-hits t
                                                       :skip-backdrop t
                                                       :skip-dynamic t
                                                       :liquid-start-y band-y1)
                               (draw-mini-vis-glyphs ui tbuf cw ch :dark-txt dark-txt)
                               (draw-mode-wedge ui tbuf cw ch)
                               (draw-floating-toast ui tbuf cw ch)
                               (setf (ui-chamber-hits ui) (ui-hits ui)
                                     (ui-chamber-liq-rail-hit ui) (ui-liquid-rail-hit ui)
                                     (ui-chamber-base-key ui) bkey
                                     (ui-last-diamond-kick ui) -1.0f0)
                               ;; Copy full chamber base to backbuffer
                               (gui:bitblt :set cw ch tbuf 0 0 buf 0 0))
                             (when base-hit-p
                               (setf (ui-hits ui) (ui-chamber-hits ui)
                                     (ui-liquid-rail-hit ui) (ui-chamber-liq-rail-hit ui)))
                             ;; Dynamic Overlay 1: Smooth subpixel-AA 1D liquid wave + overlapping 0-2 tracks + timecode!
                             (when (plusp band-h)
                               (gui:bitblt :set iw band-h sbuf ix band-y0 buf ix band-y0)
                               (draw-liquid-meniscus buf ix iw (+ iy ih) level-yf
                                                     (first lrgb) (second lrgb) (third lrgb) a0
                                                     mr mg mb ma hot-liq
                                                     (and playing-p viewing-playing-p)
                                                     (ui-liquid-sim ui)
                                                     :a1 a1 :a2 a2 :liq-h liq-h
                                                     :band-y0 band-y0 :band-y1 band-y1
                                                     :grad-base-y bucket-y)
                               (draw-chamber-rail-and-timecode ui buf ix iy iw ih pal dark-txt hot-liq
                                                               liq-min-y liq-max-y level-yf tc-y pos-sec total-sec
                                                               :draw-timecode t
                                                               :clip-y0 band-y0 :clip-y1 band-y1)
                               ;; Preserve giant 2+4 Whisper backdrop numeral if wave rises into upper chamber
                               (when (and (< band-y0 (+ iy (px 190))) (plusp (length items)))
                                 (draw-chamber-backdrop-numeral ui buf ix iy iw ih bk pal dark-txt
                                                                :clip-y0 band-y0 :clip-y1 band-y1))
                               (draw-chamber-tracks ui buf ix iy iw ih bk pal dark-txt viewing-playing-p
                                                    0 nil :band-y0 band-y0 :band-y1 band-y1)
                               (draw-chamber-song-rail ui buf ix iy iw ih bk pal dark-txt nil
                                                       :clip-y0 band-y0 :clip-y1 band-y1)
                               ;; Keep chrome-free bottom overlays razor-crisp when wave overlaps bottom strip,
                               ;; restoring exterior strip rects from single-blended TBUF so translucent chrome
                               ;; NEVER double-blends 60x/sec outside [ix..ix+iw, band-y0..band-y1]!
                               (when (> band-y1 (- ch (px 64)))
                                 (let* ((saved-hits (ui-hits ui))
                                        (strip-y (max 0 (- ch (px 64))))
                                        (strip-h (- ch strip-y)))
                                   (draw-mini-vis-glyphs ui buf cw ch :dark-txt dark-txt)
                                   (draw-mode-wedge ui buf cw ch)
                                   (draw-floating-toast ui buf cw ch)
                                   (when (plusp ix)
                                     (gui:bitblt :set ix strip-h tbuf 0 strip-y buf 0 strip-y))
                                   (when (> band-y0 strip-y)
                                     (gui:bitblt :set iw (min strip-h (- band-y0 strip-y)) tbuf ix strip-y buf ix strip-y))
                                   (when (< band-y1 ch)
                                     (let ((ry (max strip-y band-y1)))
                                       (when (< ry ch)
                                         (gui:bitblt :set iw (- ch ry) tbuf ix ry buf ix ry))))
                                   (when (< (+ ix iw) cw)
                                     (gui:bitblt :set (- cw (+ ix iw)) strip-h tbuf (+ ix iw) strip-y buf (+ ix iw) strip-y))
                                   (setf (ui-hits ui) saved-hits))))
                             ;; Dynamic Overlay 2: Roomy Right Mullion Seismograph (restore only outside wave band!)
                             (when (plusp seismo-h)
                               (when base-hit-p
                                 (let ((top-h-s (max 0 (- (min (+ seismo-y seismo-h) band-y0) seismo-y)))
                                       (bot-y-s (max seismo-y band-y1)))
                                   (when (plusp top-h-s)
                                     (gui:bitblt :set seismo-w top-h-s tbuf seismo-x seismo-y buf seismo-x seismo-y))
                                   (let ((bot-h-s (max 0 (- (+ seismo-y seismo-h) bot-y-s))))
                                     (when (plusp bot-h-s)
                                       (gui:bitblt :set seismo-w bot-h-s tbuf seismo-x bot-y-s buf seismo-x bot-y-s)))))
                               (draw-seismograph buf (- (+ ix iw) (px 4)) (+ iy (px 48)) (- (+ iy ih) (px 14))
                                                 (ui-levels ui) (ui-pulse ui) playing-p dark-txt
                                                 argb (book-palette-edge-rgb pal)
                                                 :bars 34 :max-amp (px 36) :bar-h (max 2 (px 2))))
                             ;; Dynamic Overlay 3: Beating Play/Pause Diamond (only when kick changed!)
                             (let* ((k (ui-kick ui))
                                    (pd-dirty (or (not base-hit-p)
                                                  (> (abs (- k (ui-last-diamond-kick ui))) 0.008f0)))
                                    (pdx (max ix (+ ix (px 8))))
                                    (pdy (max iy (+ iy (px 8))))
                                    (pdw (min (px 40) (- (+ ix iw) pdx)))
                                    (pdh (min (px 40) (- (+ iy ih) pdy))))
                               (when (and pd-dirty (plusp pdw) (plusp pdh))
                                 (when base-hit-p
                                   (gui:bitblt :set pdw pdh tbuf pdx pdy buf pdx pdy))
                                 (draw-chamber-play-diamond ui buf ix iy pal dark-txt playing-p viewing-playing-p)
                                 (setf (ui-last-diamond-kick ui) k))
                               ;; Commit exact dirty rectangles to live framebuffer!
                               (cond
                                 ((not shell-hit-p)
                                  (setf dmg-x 0 dmg-y 0 dmg-w cw dmg-h ch))
                                 ((not base-hit-p)
                                  (setf dmg-x 0 dmg-y 0 dmg-w cw dmg-h ch))
                                 (t
                                  (when (plusp band-h)
                                    (gui:bitblt :set iw band-h buf ix band-y0 fb (+ cx ix) (+ cy band-y0))
                                    (comp:damage-window (ui-window ui) (+ cx ix) (+ cy band-y0) iw band-h))
                                  (when (plusp seismo-h)
                                    (gui:bitblt :set seismo-w seismo-h buf seismo-x seismo-y
                                                fb (+ cx seismo-x) (+ cy seismo-y))
                                    (comp:damage-window (ui-window ui) (+ cx seismo-x) (+ cy seismo-y) seismo-w seismo-h))
                                  (when (and pd-dirty (plusp pdw) (plusp pdh))
                                    (gui:bitblt :set pdw pdh buf pdx pdy fb (+ cx pdx) (+ cy pdy))
                                    (comp:damage-window (ui-window ui) (+ cx pdx) (+ cy pdy) pdw pdh))
                                  (setf blitted-p t))))))))
                      ;; Step C: Track-scrolling / page-wash in Opened Chamber -> reuse SBUF blurred art!
                      (t
                       (setf (ui-chamber-base-key ui) nil
                             (ui-hits ui) (copy-list (ui-static-hits ui))
                             (ui-liquid-rail-hit ui) nil)
                       (gui:bitblt :set iw ih sbuf ix iy buf ix iy)
                       ;; Also restore any exterior bottom-left strip from SBUF so translucent wedge never double-blends!
                       (when (plusp ix)
                         (let* ((strip-y (max 0 (- ch (px 64))))
                                (strip-h (- ch strip-y)))
                           (gui:bitblt :set ix strip-h sbuf 0 strip-y buf 0 strip-y)))
                       (draw-open-book-chamber ui buf ix iy iw ih sh si bk bi
                                               :record-hits t :skip-backdrop t)
                       (draw-mini-vis-glyphs ui buf cw ch :dark-txt dark-txt)
                       (draw-mode-wedge ui buf cw ch)
                       (draw-floating-toast ui buf cw ch)
                       (when shell-hit-p
                         (setf dmg-x 0 dmg-y 0 dmg-w cw dmg-h ch)))))))
               ;; Empty bookcase or silky 60 FPS cached-endpoint zoom-crossfade transition
               (t
                (setf (ui-static-key ui) nil
                      (ui-chamber-base-key ui) nil)
                (cond
                  ((< oa 0.02f0)
                   (setf (ui-trans-key ui) nil
                         (ui-hits ui) nil
                         (ui-liquid-rail-hit ui) nil)
                   (draw-bookcase-overview ui buf top-h cw body-h :record-hits t)
                   (draw-bookcase-chrome ui buf cw ch))
                  ((> oa 0.98f0)
                   (setf (ui-trans-key ui) nil
                         (ui-hits ui) nil
                         (ui-liquid-rail-hit ui) nil)
                   (draw-opened-shelf-view ui buf top-h cw body-h :record-hits t)
                   (let* ((bk (current-book ui))
                          (dt (and bk (book-palette-dark-txt (book-palette bk)))))
                     (draw-mini-vis-glyphs ui buf cw ch :dark-txt dt)
                     (draw-mode-wedge ui buf cw ch)
                     (draw-floating-toast ui buf cw ch)))
                  (t
                   (let* ((sbuf (ensure-static-buffer ui))
                          (tbuf (ensure-trans-buffer ui))
                          (tkey (list cw ch (ui-shelf-idx ui) (ui-book-idx ui)
                                      (ui-square-mode ui) (round (ui-shelf-scroll ui))
                                      (ui-library-gen ui) (hash-table-count (ui-cover-map ui)))))
                     (unless (equal tkey (ui-trans-key ui))
                       (setf (ui-hits ui) nil
                             (ui-liquid-rail-hit ui) nil)
                       (draw-bookcase-overview ui sbuf top-h cw body-h :record-hits (not (ui-book-open ui)))
                       (draw-opened-shelf-view ui tbuf top-h cw body-h :record-hits (ui-book-open ui))
                       (setf (ui-trans-key ui) tkey))
                     (gui:bitblt :set cw body-h sbuf 0 top-h buf 0 top-h)
                     (blend-surface-zoom tbuf buf top-h oa 1.0f0))
                   (draw-mini-vis-glyphs ui buf cw ch)
                   (draw-mode-wedge ui buf cw ch)
                   (draw-floating-toast ui buf cw ch))))))))
        ;; Atomic blit of only the changed region to live window framebuffer!
        (unless blitted-p
          (gui:bitblt :set dmg-w dmg-h buf dmg-x dmg-y fb (+ cx dmg-x) (+ cy dmg-y))
          (comp:damage-window (ui-window ui) (+ cx dmg-x) (+ cy dmg-y) dmg-w dmg-h))
        (setf (ui-dirty ui) nil)))))

;;; =========================================================================
;;; Input Handling (Mouse, Wheel, Drag Scrubbing, Keyboard, Filer Commands)
;;; =========================================================================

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
         (:repeat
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
         (:shuffle
          (let ((playlist (music:ensure-playlist)))
            (setf (music:playlist-shuffle playlist)
                  (not (music:playlist-shuffle playlist)))
            (when (music:playlist-shuffle playlist)
              (music:playlist-rebuild-order playlist :keep-current t))
            (set-toast ui (if (music:playlist-shuffle playlist) "Shuffle: On" "Shuffle: Off"))))))
      (:pin-book (action-toggle-pin-book ui))
      (:folders-rescan (action-rescan-library ui))
      (:folder-remove (action-remove-library-folder ui (hit-rect-data hit)))
      (:drives-refresh (refresh-folder-browser ui))
      (:browse-host
       (refresh-folder-browser ui (music:host-root-pathname (hit-rect-data hit))))
      (:browse-up
       (let* ((dir (ui-browse-dir ui))
              (segs (and dir (pathname-directory dir))))
         (when (and segs (> (length segs) 1))
           (refresh-folder-browser
            ui (make-pathname :directory (butlast segs) :name nil :type nil :defaults dir)))))
      (:browse-enter (refresh-folder-browser ui (hit-rect-data hit)))
      (:browse-add-cur (action-add-library-folder ui (hit-rect-data hit)))
      (:browse-add-sub (action-add-library-folder ui (hit-rect-data hit)))
      (:jump-playing
       (cond
         ((music:radio-active-p)
          (open-radio-mode ui)
          (when (fboundp 'radio-open-focus-on-active)
            (funcall 'radio-open-focus-on-active ui)))
         ((and (>= (ui-play-shelf ui) 0) (>= (ui-play-book ui) 0))
          (open-book-from-shelf ui (ui-play-shelf ui) (ui-play-book ui)))
         ((plusp (length (ui-shelves ui)))
          (open-book-from-shelf ui (ui-shelf-idx ui) (ui-book-idx ui)))))
      (:open-radio
       (open-radio-mode ui))
      (:wedge
       (cond
         ((ui-radio-mode ui)
          (if (fboundp 'radio-wedge-action)
              (funcall 'radio-wedge-action ui)
              (close-radio-mode ui)))
         ((ui-folders-mode ui)
          (close-folders-panel ui))
         ((ui-book-open ui)
          (close-to-bookcase ui))
         ((music:radio-active-p)
          (open-radio-mode ui)
          (when (fboundp 'radio-open-focus-on-active)
            (funcall 'radio-open-focus-on-active ui)))
         ((and (>= (ui-play-shelf ui) 0) (>= (ui-play-book ui) 0))
          (open-book-from-shelf ui (ui-play-shelf ui) (ui-play-book ui)))
         ((plusp (length (ui-shelves ui)))
          (open-book-from-shelf ui (ui-shelf-idx ui) (ui-book-idx ui)))))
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
       (when (and (ui-radio-mode ui) (fboundp 'activate-radio-hit))
         (funcall 'activate-radio-hit ui hit))))))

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
               (not (ui-vis-mode ui))
               (fboundp 'handle-radio-mouse))
      (when (funcall 'handle-radio-mouse ui lx ly in-content down up wheel-up wheel-down)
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
                (setf (ui-fx-v2-anchor-pos (ensure-ui-fx ui)) -1)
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
         (when (fboundp 'handle-radio-key)
           (funcall 'handle-radio-key ui key)))
        ;; Folders Manager keys
        ((ui-folders-mode ui)
         (case key
           ((#\Esc #\l #\L) (close-folders-panel ui))
           ((#\r #\R) (action-rescan-library ui))
           ((#\- #\_) (action-adjust-volume ui -0.05f0))
           ((#\= #\+) (action-adjust-volume ui 0.05f0))
           (#\0 (action-toggle-mute ui))
           (#\Backspace
            (let* ((dir (ui-browse-dir ui))
                   (segs (and dir (pathname-directory dir))))
              (when (and segs (> (length segs) 1))
                (refresh-folder-browser
                 ui (make-pathname :directory (butlast segs) :name nil :type nil :defaults dir)))))))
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
           ((#\r #\R)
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
           ((#\x #\X)
            (let ((playlist (music:ensure-playlist)))
              (setf (music:playlist-shuffle playlist)
                    (not (music:playlist-shuffle playlist)))
              (when (music:playlist-shuffle playlist)
                (music:playlist-rebuild-order playlist :keep-current t))
              (set-toast ui (if (music:playlist-shuffle playlist) "Shuffle: On" "Shuffle: Off"))))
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
           ((#\Up-Arrow #\k #\K)
            (when (plusp (length (ui-shelves ui)))
              (setf (ui-shelf-idx ui) (max 0 (1- (ui-shelf-idx ui)))
                    (ui-book-idx ui) (clamp (ui-book-idx ui) 0
                                            (max 0 (1- (length (shelf-books (current-shelf ui))))))
                    (ui-hover-shelf ui) (ui-shelf-idx ui)
                    (ui-hover-book ui) (ui-book-idx ui)
                    (ui-dirty ui) t)))
           ((#\Down-Arrow #\j #\J)
            (when (plusp (length (ui-shelves ui)))
              (setf (ui-shelf-idx ui) (min (1- (length (ui-shelves ui))) (1+ (ui-shelf-idx ui)))
                    (ui-book-idx ui) (clamp (ui-book-idx ui) 0
                                            (max 0 (1- (length (shelf-books (current-shelf ui))))))
                    (ui-hover-shelf ui) (ui-shelf-idx ui)
                    (ui-hover-book ui) (ui-book-idx ui)
                    (ui-dirty ui) t)))
           (#\Left-Arrow
            (let ((sh (current-shelf ui)))
              (when sh
                (setf (ui-book-idx ui) (max 0 (1- (ui-book-idx ui)))
                      (ui-hover-shelf ui) (ui-shelf-idx ui)
                      (ui-hover-book ui) (ui-book-idx ui)
                      (ui-dirty ui) t))))
           (#\Right-Arrow
            (let ((sh (current-shelf ui)))
              (when sh
                (setf (ui-book-idx ui) (min (max 0 (1- (length (shelf-books sh))))
                                            (1+ (ui-book-idx ui)))
                      (ui-hover-shelf ui) (ui-shelf-idx ui)
                      (ui-hover-book ui) (ui-book-idx ui)
                      (ui-dirty ui) t))))
           ((#\r #\R)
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
           ((#\x #\X)
            (let ((playlist (music:ensure-playlist)))
              (setf (music:playlist-shuffle playlist)
                    (not (music:playlist-shuffle playlist)))
              (when (music:playlist-shuffle playlist)
                (music:playlist-rebuild-order playlist :keep-current t))
              (set-toast ui (if (music:playlist-shuffle playlist) "Shuffle: On" "Shuffle: Off"))))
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

;;; =========================================================================
;;; Window Lifecycle & Entry Points
;;; =========================================================================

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
              :liquid-cache-key (make-ui-fx-v4)
              :cover-map (make-hash-table :test 'equal)
              :blurred-cover-map (make-hash-table :test 'equal)
              :cover-pending (make-hash-table :test 'equal)
              :cover-lock (sup:make-mutex "Music cover")
              :cover-cvar (sup:make-condition-variable "Music cover")
              :async-lock (sup:make-mutex "Music async")
              :folder-mounted-map (make-hash-table :test 'equal)
              :last-tick-time (now-ticks)
              :dirty t)))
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
           (not (ui-vis-mode ui))
           (or (not (fboundp 'radio-needs-timer-p))
               (funcall 'radio-needs-timer-p ui)))
      (and (not (ui-radio-mode ui))
           (< (ui-radio-anim ui) 0.05f0)
           (not (ui-folders-mode ui))
           (not (ui-mini-mode ui))
           (not (ui-vis-mode ui))
           (< (ui-open-anim ui) 0.05f0)
           (not (eql (ui-hover-kind ui) :jump-playing))
           (or (music:radio-active-p) (playing-item ui)))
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
         (and (not (ui-radio-mode ui))
              (< (ui-radio-anim ui) 0.05f0)
              (< (ui-open-anim ui) 0.05f0)
              (not (eql (ui-hover-kind ui) :jump-playing))
              (or (music:radio-active-p) (playing-item ui))))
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
                           (let* ((init-w (clamp (min (px 660) (round (* sw 0.58f0)))
                                                 (px 460) (max (px 460) (- sw (px 80)))))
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

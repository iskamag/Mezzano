(in-package #:mezzano.gui.music-player)

;;; Track Path Classification & Library Bookcase Grouping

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
                                       (wt (if prev (book-weight prev) (if (zerop bi) +open-weight+ +spine-weight+))))
                                  (setf (aref books bi)
                                        (make-book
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

;;; Async Cover Art Worker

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
  "Return cached softly-blurred 80x80 cover surface for BK, building it lazily once."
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

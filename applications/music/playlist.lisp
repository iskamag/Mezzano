;;;; Playlist model for the Music player.
(in-package #:mezzano.music)

(export '(*audio-extensions*
          supported-audio-path-p
          directory-pathname
          directory-pathname-p
          scan-audio-directory
          track
          track-from-path
          track-path
          track-title
          track-format
          track-frames
          track-samplerate
          track-duration
          playlist
          make-playlist
          playlist-tracks
          playlist-count
          playlist-generation
          *library-generation*
          playlist-entry
          playlist-track
          playlist-current
          playlist-current-track
          playlist-empty-p
          playlist-find-path
          playlist-add-track
          playlist-add-path
          playlist-add-files
          playlist-remove-at
          playlist-clear
          playlist-select
          playlist-step
          playlist-next
          playlist-prev
          playlist-shuffle
          playlist-repeat
          playlist-cycle-repeat
          playlist-auto-advance
          playlist-rebuild-order
          playlist-sync-order
          playlist-export-m3u
          playlist-import-m3u
          save-playlist
          load-playlist
          *default-playlist-file*
          *library-folders*
          *library-group-by*
          *library-sort-by*
          *library-pinned*
          list-mounted-storage-hosts
          host-root-pathname
          library-folder-key
          library-folder-added-p
          library-folder-mounted-p
          add-library-folder
          remove-library-folder
          rescan-library
          cycle-library-group-by
          cycle-library-sort-by
          album-pinned-p
          toggle-pin-album
          list-subdirectories
          count-audio-files-in-dir
          seek-target-frame
          time-fraction)
        "MEZZANO.MUSIC")

(defvar *playlist* nil
  "The default Music player playlist.")

(defparameter *audio-extensions* '("flac" "wav" "mp3" "mod" "xm" "s3m" "it")
  "Audio file types the Music player can play.")

(defun supported-audio-path-p (path)
  (member (string-downcase (or (pathname-type path) ""))
          *audio-extensions* :test #'string=))

(defun directory-pathname (path)
  (make-pathname :name nil :type nil :version nil :defaults (pathname path)))

(defstruct (track (:constructor %make-track))
  path
  (title "" :type string)
  (format nil)
  (frames nil)
  (samplerate nil)
  (duration nil))

(defun track-from-path (path)
  (let* ((path (pathname path))
         (name (or (pathname-name path) (file-namestring path) "")))
    (%make-track :path path
                 :title name
                 :format (intern (string-upcase (or (pathname-type path) "")) :keyword))))

(defstruct (playlist (:constructor make-playlist))
  ;; Adjustable vector of TRACKs.
  (tracks (make-array 0 :adjustable t :fill-pointer 0))
  ;; O(1) normalized-path -> index lookup table.
  (path-index (make-hash-table :test 'equal))
  ;; Monotonic mutation counter for zero-cons UI change detection.
  (generation 0 :type fixnum)
  ;; Selected/focused track index.
  (current nil)
  (shuffle nil)
  ;; :none, :all or :one.
  (repeat :none)
  ;; Shuffle permutation and cursor. NIL when shuffle is off.
  (order nil)
  (order-pos 0))

(defvar *library-generation* 0
  "Monotonic counter bumped when library organization settings change.")

(defun playlist-count (playlist)
  (length (playlist-tracks playlist)))

(defun playlist-entry (playlist index)
  (when (and index (<= 0 index) (< index (playlist-count playlist)))
    (aref (playlist-tracks playlist) index)))

(defun playlist-track (playlist index)
  (playlist-entry playlist index))

(defun playlist-current-track (playlist)
  (playlist-entry playlist (playlist-current playlist)))

(defun playlist-empty-p (playlist)
  (zerop (playlist-count playlist)))

(defun playlist-path-key (path)
  "Fast normalized path key without disk I/O (no probe-file storm)."
  (let* ((pathname (pathname path))
         (normalized (if (pathname-version pathname)
                         (make-pathname :version nil :defaults pathname)
                         pathname)))
    (string-downcase (namestring normalized))))

(defun playlist-rebuild-index (playlist)
  (let ((ht (playlist-path-index playlist))
        (tracks (playlist-tracks playlist)))
    (clrhash ht)
    (dotimes (i (length tracks))
      (setf (gethash (playlist-path-key (track-path (aref tracks i))) ht) i))
    ht))

(defun playlist-find-path (playlist path)
  (let* ((key (playlist-path-key path))
         (ht (playlist-path-index playlist))
         (tracks (playlist-tracks playlist)))
    (when (and (zerop (hash-table-count ht)) (plusp (length tracks)))
      (playlist-rebuild-index playlist))
    (gethash key ht)))

(defun playlist-rebuild-order (playlist &key (keep-current t))
  "Shuffle the track order; with KEEP-CURRENT put the current track first."
  (let* ((n (playlist-count playlist))
         (order (make-array n)))
    (dotimes (i n order)
      (setf (aref order i) i))
    ;; Fisher-Yates.
    (loop for i from (1- n) downto 1
          do (let ((j (random (1+ i))))
               (rotatef (aref order i) (aref order j))))
    (when (and keep-current (playlist-current playlist) (plusp n))
      (let* ((current (playlist-current playlist))
             (pos (position current order)))
        (when pos
          (rotatef (aref order 0) (aref order pos)))))
    (setf (playlist-order playlist) order
          (playlist-order-pos playlist) 0)))

(defun playlist-sync-order (playlist)
  "Keep the shuffle cursor pointing at the current track."
  (when (playlist-shuffle playlist)
    (let ((order (playlist-order playlist)))
      (unless (and order (= (length order) (playlist-count playlist)))
        (playlist-rebuild-order playlist)
        (setf order (playlist-order playlist)))
      (let ((pos (and (playlist-current playlist)
                      (position (playlist-current playlist) order))))
        (when pos (setf (playlist-order-pos playlist) pos))))))

(defun playlist-add-track (playlist path &key (rebuild-order t))
  "Add PATH to PLAYLIST. Returns the track, its index and whether it was added."
  (let* ((key (playlist-path-key path))
         (ht (playlist-path-index playlist))
         (tracks (playlist-tracks playlist)))
    (when (and (zerop (hash-table-count ht)) (plusp (length tracks)))
      (playlist-rebuild-index playlist))
    (let ((existing (gethash key ht)))
      (if existing
          (values (playlist-entry playlist existing) existing nil)
          (let ((track (track-from-path path)))
            (vector-push-extend track tracks)
            (let ((index (1- (length tracks))))
              (setf (gethash key ht) index)
              (incf (playlist-generation playlist))
              (when (null (playlist-current playlist))
                (setf (playlist-current playlist) index))
              (when (and rebuild-order (playlist-shuffle playlist))
                (playlist-rebuild-order playlist))
              (values track index t)))))))

(defun playlist-add-path (playlist path)
  (playlist-add-track playlist path))

(defun scan-audio-directory (directory &optional (depth 4))
  "Collect supported audio files under DIRECTORY, recursively to DEPTH."
  (let* ((directory (directory-pathname directory))
         (pattern (make-pathname :name :wild :type :wild :defaults directory))
         (entries (ignore-errors (directory pattern)))
         (dirs (remove-if #'pathname-name entries))
         (files (remove-if-not #'pathname-name entries)))
    (append (sort (remove-if-not #'supported-audio-path-p files)
                  #'string-lessp :key #'namestring)
            (when (plusp depth)
              (loop for sub in (sort dirs #'string-lessp :key #'namestring)
                    append (scan-audio-directory sub (1- depth)))))))

(defun directory-pathname-p (path)
  (and (null (pathname-name path))
       (null (pathname-type path))))

(defun playlist-add-files (playlist paths)
  "Add files and/or directories to PLAYLIST. Returns the number of new tracks."
  (let ((added 0))
    (dolist (path paths)
      (let* ((pathname (pathname path))
             (files (if (directory-pathname-p pathname)
                        (scan-audio-directory pathname)
                        (list pathname))))
        (dolist (file files)
          (when (supported-audio-path-p file)
            (multiple-value-bind (track index added-p)
                (playlist-add-track playlist file :rebuild-order nil)
              (declare (ignore track index))
              (when added-p (incf added)))))))
    (when (and (plusp added) (playlist-shuffle playlist))
      (playlist-rebuild-order playlist))
    added))

(defun playlist-remove-at (playlist index)
  "Remove the track at INDEX; returns the removed track."
  (let* ((tracks (playlist-tracks playlist))
         (n (length tracks)))
    (when (and (<= 0 index) (< index n))
      (let ((removed (aref tracks index)))
        (replace tracks tracks :start1 index :start2 (1+ index))
        (decf (fill-pointer tracks))
        (playlist-rebuild-index playlist)
        (incf (playlist-generation playlist))
        (let ((current (playlist-current playlist)))
          (cond ((null current))
                ((zerop (length tracks)) (setf (playlist-current playlist) nil))
                ((< index current) (decf (playlist-current playlist)))
                ((= index current)
                 (setf (playlist-current playlist) (min index (1- (length tracks)))))))
        (when (playlist-shuffle playlist)
          (if (plusp (length tracks))
              (playlist-rebuild-order playlist)
              (setf (playlist-order playlist) nil
                    (playlist-order-pos playlist) 0)))
        removed))))

(defun playlist-clear (playlist)
  (let ((tracks (playlist-tracks playlist)))
    (setf (fill-pointer tracks) 0
          (playlist-current playlist) nil
          (playlist-order playlist) nil
          (playlist-order-pos playlist) 0)
    (clrhash (playlist-path-index playlist))
    (incf (playlist-generation playlist)))
  playlist)

(defun playlist-select (playlist index)
  "Clamp and select INDEX; returns the selected index or NIL."
  (let ((n (playlist-count playlist)))
    (if (zerop n)
        (progn (setf (playlist-current playlist) nil) nil)
        (let ((clamped (max 0 (min (1- n) index))))
          (setf (playlist-current playlist) clamped)
          (playlist-sync-order playlist)
          clamped))))

(defun playlist-step (playlist delta)
  "Move the selection by DELTA, wrapping around the playlist."
  (let ((n (playlist-count playlist)))
    (if (zerop n)
        (progn (setf (playlist-current playlist) nil) nil)
        (let ((next (mod (+ (or (playlist-current playlist) 0) delta) n)))
          (setf (playlist-current playlist) next)
          (playlist-sync-order playlist)
          next))))

(defun playlist-guard-shuffle (playlist)
  (when (playlist-shuffle playlist)
    (let ((order (playlist-order playlist)))
      (unless (and order (= (length order) (playlist-count playlist)))
        (playlist-rebuild-order playlist)))))

(defun playlist-next (playlist &key (wrap t))
  "Advance playback order. Returns the new index or NIL at the end."
  (let ((n (playlist-count playlist)))
    (when (plusp n)
      (if (playlist-shuffle playlist)
          (progn
            (playlist-guard-shuffle playlist)
            (let* ((order (playlist-order playlist))
                   (pos (1+ (playlist-order-pos playlist))))
              (when (>= pos n)
                (if wrap
                    (setf pos 0)
                    (return-from playlist-next nil)))
              (setf (playlist-order-pos playlist) pos
                    (playlist-current playlist) (aref order pos))
              (aref order pos)))
          (let ((next (1+ (or (playlist-current playlist) -1))))
            (when (>= next n)
              (if wrap
                  (setf next 0)
                  (return-from playlist-next nil)))
            (setf (playlist-current playlist) next)
            next)))))

(defun playlist-prev (playlist &key (wrap t))
  (let ((n (playlist-count playlist)))
    (when (plusp n)
      (if (playlist-shuffle playlist)
          (progn
            (playlist-guard-shuffle playlist)
            (let* ((order (playlist-order playlist))
                   (pos (1- (playlist-order-pos playlist))))
              (when (< pos 0)
                (if wrap
                    (setf pos (1- n))
                    (return-from playlist-prev nil)))
              (setf (playlist-order-pos playlist) pos
                    (playlist-current playlist) (aref order pos))
              (aref order pos)))
          (let ((prev (1- (or (playlist-current playlist) 1))))
            (when (< prev 0)
              (if wrap
                  (setf prev (1- n))
                  (return-from playlist-prev nil)))
            (setf (playlist-current playlist) prev)
            prev)))))

(defun playlist-cycle-repeat (playlist)
  (setf (playlist-repeat playlist)
        (case (playlist-repeat playlist)
          (:none :all)
          (:all :one)
          (t :none))))

(defun playlist-auto-advance (playlist)
  "Pick the track to play when the current one ends. NIL stops playback."
  (let ((n (playlist-count playlist)))
    (when (plusp n)
      (cond
        ((eql (playlist-repeat playlist) :one)
         (let ((current (or (playlist-current playlist) 0)))
           (setf (playlist-current playlist) current)
           current))
        ((eql (playlist-repeat playlist) :all)
         (or (playlist-next playlist :wrap t)
             ;; Single track repeats in all mode.
             (let ((only (or (playlist-current playlist) 0)))
               (setf (playlist-current playlist) only)
               only)))
        (t (playlist-next playlist :wrap nil))))))

;;; M3U import/export.

(defun string-trim-space (string)
  (string-trim '(#\Space #\Tab #\Return #\Newline) string))

(defun playlist-export-m3u (playlist path)
  (let ((path (pathname path)))
    (ensure-directories-exist path)
    (with-open-file (stream path :direction :output :if-exists :supersede
                                  :if-does-not-exist :create)
      (write-line "#EXTM3U" stream)
      (let ((tracks (playlist-tracks playlist)))
        (dotimes (i (length tracks))
          (let* ((track (aref tracks i))
                 (duration (or (track-duration track) -1)))
            (format stream "#EXTINF:~D,~A~%"
                    (if duration (round duration) -1)
                    (track-title track))
            (write-line (namestring (track-path track)) stream)))))
    path))

(defun playlist-import-m3u (playlist path)
  "Add tracks listed in the M3U file PATH. Returns the number added."
  (let* ((path (pathname path))
         (dir (directory-pathname path))
         (added 0))
    (with-open-file (stream path :direction :input :if-does-not-exist nil)
      (when stream
        (loop for line = (read-line stream nil nil)
              while line
              do (let ((trimmed (string-trim-space line)))
                   (unless (or (zerop (length trimmed))
                               (char= (char trimmed 0) #\#))
                     (let* ((parsed (ignore-errors (parse-namestring trimmed)))
                            (file (cond
                                    ((null parsed) nil)
                                    ((or (pathname-host parsed)) parsed)
                                    (t (merge-pathnames parsed dir))))
                            (probed (and file (ignore-errors (probe-file file)))))
                       (when (and probed (supported-audio-path-p probed))
                         (multiple-value-bind (track index added-p)
                             (playlist-add-track playlist probed)
                           (declare (ignore track index))
                           (when added-p (incf added))))))))))
    added))

(defparameter *default-playlist-file* "LOCAL:>Games>Music>playlist.m3u")

(defun seek-target-frame (fraction total)
  "Clamp FRACTION to 0..1 and return the target frame inside TOTAL."
  (when (and (numberp total) (plusp total))
    (let ((f (max 0.0 (min 1.0 (float fraction)))))
      (max 0 (min (1- total) (round (* f total)))))))

(defun time-fraction (position total)
  "Return POSITION/TOTAL clamped to 0..1, or 0 when TOTAL is not positive."
  (if (and (numberp position) (numberp total) (plusp total))
      (max 0.0 (min 1.0 (/ (float position) total)))
      0.0))

(defun save-playlist (&optional (playlist *playlist*) (path *default-playlist-file*))
  (when playlist
    (handler-case
        (progn
          (playlist-export-m3u playlist path)
          t)
      (error () nil))))

(defun load-playlist (&optional (playlist *playlist*) (path *default-playlist-file*))
  (when playlist
    (handler-case
        (let ((pathname (pathname path)))
          (if (probe-file pathname)
              (playlist-import-m3u playlist pathname)
              0))
      (error () 0))))

;;; =========================================================================
;;; Persistent In-Memory Library Folders & Organization State (Zero Config Files)
;;; =========================================================================

(defvar *library-folders* (list #p"LOCAL:>Games>Music>")
  "Ordered list of music library folder pathnames stored persistently in the Lisp image.")

(defvar *library-group-by* :artist
  "How shelves are organized in the Cathedral Bookcase: :artist, :folder, or :album.")

(defvar *library-sort-by* :name
  "How albums are sorted on shelves: :name, :year, or :tracks.")

(defvar *library-pinned* '()
  "List of pinned album book-key strings displayed on the top ★ PINNED shelf.")

(defun library-folder-key (path)
  (let* ((dir (directory-pathname path))
         (host (pathname-host dir))
         (hname (if host
                    (string-upcase (princ-to-string
                                    #+mezzano (mezzano.file-system:host-name host)
                                    #-mezzano host))
                    "")))
    (format nil "~A|~{~A~^/~}"
            hname
            (mapcar (lambda (c) (string-downcase (princ-to-string c)))
                    (remove-if-not #'stringp (pathname-directory dir))))))

(defun list-mounted-storage-hosts ()
  "Return live mounted storage hosts (LOCAL, EXT4-*, FAT-*, etc.), excluding HTTP and logical hosts."
  #+mezzano
  (sort
   (remove-if (lambda (host)
                (or (string-equal (mezzano.file-system:host-name host) :http)
                    (typep host 'mezzano.file-system:logical-host)))
              (copy-list (mezzano.file-system:list-all-hosts)))
   (lambda (a b)
     (let* ((na (string-upcase (princ-to-string (mezzano.file-system:host-name a))))
            (nb (string-upcase (princ-to-string (mezzano.file-system:host-name b))))
            (rank (lambda (s)
                    (cond ((string= s "LOCAL") 0)
                          ((or (and (>= (length s) 5) (string= s "EXT4-" :end1 5))
                               (and (>= (length s) 4) (string= s "FAT-" :end1 4))) 2)
                          (t 1))))
            (ra (funcall rank na))
            (rb (funcall rank nb)))
       (if (/= ra rb) (< ra rb) (string< na nb)))))
  #-mezzano
  nil)

(defun host-root-pathname (host)
  #+mezzano
  (make-pathname :host host
                 :directory '(:absolute)
                 :name nil
                 :type nil
                 :version :newest)
  #-mezzano
  (declare (ignore host))
  #-mezzano
  #p"/")

(defun library-folder-mounted-p (path)
  "True if PATH's host is currently mounted and the directory is readable."
  (let ((dir (directory-pathname path)))
    (and #+mezzano
         (let ((h (pathname-host dir)))
           (or (null h)
               (member h (mezzano.file-system:list-all-hosts) :test #'eq)
               (mezzano.file-system:find-host
                (mezzano.file-system:host-name h) nil)))
         (handler-case
             (progn
               (directory (make-pathname :name :wild :type :wild :defaults dir))
               t)
           (error () nil)))))

(defun library-folder-added-p (path)
  (let ((key (library-folder-key path)))
    (member key *library-folders* :key #'library-folder-key :test #'string=)))

(defun add-library-folder (path)
  "Add directory PATH to *LIBRARY-FOLDERS* if not already present. Returns T if added."
  (let ((dir (directory-pathname path)))
    (unless (library-folder-added-p dir)
      (setf *library-folders* (append *library-folders* (list dir)))
      t)))

(defun remove-library-folder (path)
  "Remove directory PATH from *LIBRARY-FOLDERS*. Returns T if removed."
  (let* ((key (library-folder-key path))
         (before (length *library-folders*)))
    (setf *library-folders*
          (remove key *library-folders* :key #'library-folder-key :test #'string=))
    (< (length *library-folders*) before)))

(defun list-subdirectories (dir-path)
  "Return sorted list of immediate subdirectory pathnames under DIR-PATH."
  (let* ((dir (directory-pathname dir-path))
         (pattern (make-pathname :name :wild :type :wild :defaults dir))
         (entries (handler-case (directory pattern) (error () nil)))
         (dirs (remove-if (lambda (p)
                            (or (pathname-name p)
                                (pathname-type p)
                                (let ((last-seg (car (last (pathname-directory p)))))
                                  (and (stringp last-seg)
                                       (plusp (length last-seg))
                                       (char= (char last-seg 0) #\.)))))
                          entries)))
    (sort dirs #'string-lessp
          :key (lambda (p) (princ-to-string (or (car (last (pathname-directory p))) p))))))

(defun count-audio-files-in-dir (dir-path)
  "Return number of supported audio files directly inside DIR-PATH (non-recursive, fast)."
  (let* ((dir (directory-pathname dir-path))
         (pattern (make-pathname :name :wild :type :wild :defaults dir))
         (entries (handler-case (directory pattern) (error () nil))))
    (count-if (lambda (p) (and (pathname-name p) (supported-audio-path-p p)))
              entries)))

(defun rescan-library (&optional (playlist (or *playlist* (setf *playlist* (make-playlist)))))
  "Rebuild PLAYLIST cleanly from all currently mounted folders in *LIBRARY-FOLDERS*.
Scans into a temporary playlist first so concurrent UI reads never see an empty
or half-populated library during background ext2 scans. Preserves current
selection if that track is still present. Returns total track count."
  (let* ((folders (copy-list *library-folders*))
         (cur-track (playlist-current-track playlist))
         (cur-path (and cur-track (track-path cur-track)))
         (staging (make-playlist)))
    (dolist (folder folders)
      (when (library-folder-mounted-p folder)
        (ignore-errors (playlist-add-files staging (list folder)))))
    ;; Compute new selection and shuffle order against STAGING before publishing!
    (let ((new-count (playlist-count staging)))
      (setf (playlist-shuffle staging) (playlist-shuffle playlist))
      (cond
        (cur-path
         (let ((idx (playlist-find-path staging cur-path)))
           (if idx
               (playlist-select staging idx)
               (when (plusp new-count)
                 (playlist-select staging 0)))))
        ((plusp new-count)
         (playlist-select staging 0)))
      (if (playlist-shuffle staging)
          (playlist-rebuild-order staging :keep-current t)
          (setf (playlist-order staging) nil))
      ;; Publish coherent state first, then bump generation LAST.
      (setf (playlist-tracks playlist) (playlist-tracks staging)
            (playlist-path-index playlist) (playlist-path-index staging)
            (playlist-current playlist) (playlist-current staging)
            (playlist-order playlist) (playlist-order staging))
      (incf (playlist-generation playlist))
      new-count)))

(defun cycle-library-group-by ()
  (incf *library-generation*)
  (setf *library-group-by*
        (case *library-group-by*
          (:artist :folder)
          (:folder :album)
          (t :artist))))

(defun cycle-library-sort-by ()
  (incf *library-generation*)
  (setf *library-sort-by*
        (case *library-sort-by*
          (:name :year)
          (:year :tracks)
          (t :name))))

(defun album-pinned-p (book-key)
  (and book-key (member book-key *library-pinned* :test #'string=)))

(defun toggle-pin-album (book-key)
  (when book-key
    (incf *library-generation*)
    (if (album-pinned-p book-key)
        (progn
          (setf *library-pinned* (remove book-key *library-pinned* :test #'string=))
          nil)
        (progn
          (push book-key *library-pinned*)
          t))))

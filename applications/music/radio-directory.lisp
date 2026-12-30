(in-package #:mezzano.music.radio)

;;; Live SomaFM Directory Refresher (Async Plain HTTP /channels.json)

(defun octets-to-latin1 (vec &optional (start 0) (end (length vec)))
  (let* ((n (max 0 (- end start)))
         (s (make-string n)))
    (dotimes (i n s)
      (setf (char s i) (code-char (aref vec (+ start i)))))))

(defun octets-to-utf8 (vec &optional (start 0) (end (length vec)))
  "Decode UTF-8 bytes from VEC[START..END), falling back cleanly to Latin-1 on malformed sequences."
  (let ((out (make-array (max 16 (- end start)) :element-type 'character :adjustable t :fill-pointer 0))
        (i start))
    (loop while (< i end) do
      (let ((b0 (aref vec i)))
        (cond
          ((< b0 #x80)
           (vector-push-extend (code-char b0) out)
           (incf i))
          ((and (= (logand b0 #xE0) #xC0) (< (1+ i) end)
                (= (logand (aref vec (1+ i)) #xC0) #x80))
           (let ((cp (logior (ash (logand b0 #x1F) 6)
                             (logand (aref vec (1+ i)) #x3F))))
             (vector-push-extend (code-char cp) out)
             (incf i 2)))
          ((and (= (logand b0 #xF0) #xE0) (< (+ i 2) end)
                (= (logand (aref vec (1+ i)) #xC0) #x80)
                (= (logand (aref vec (+ i 2)) #xC0) #x80))
           (let ((cp (logior (ash (logand b0 #x0F) 12)
                             (ash (logand (aref vec (1+ i)) #x3F) 6)
                             (logand (aref vec (+ i 2)) #x3F))))
             (vector-push-extend (code-char cp) out)
             (incf i 3)))
          ((and (= (logand b0 #xF8) #xF0) (< (+ i 3) end)
                (= (logand (aref vec (1+ i)) #xC0) #x80)
                (= (logand (aref vec (+ i 2)) #xC0) #x80)
                (= (logand (aref vec (+ i 3)) #xC0) #x80))
           (let ((cp (logior (ash (logand b0 #x07) 18)
                             (ash (logand (aref vec (1+ i)) #x3F) 12)
                             (ash (logand (aref vec (+ i 2)) #x3F) 6)
                             (logand (aref vec (+ i 3)) #x3F))))
             (vector-push-extend (code-char (if (<= cp #x10FFFF) cp #x3F)) out)
             (incf i 4)))
          (t
           (vector-push-extend (code-char b0) out)
           (incf i)))))
    (copy-seq out)))

(defun string-to-ascii-octets (str)
  (let* ((n (length str))
         (v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v)
      (setf (aref v i) (logand (char-code (char str i)) #xFF)))))

(defun read-http-line-octets (stream &optional (max-len 4096))
  "Read one CRLF/LF-terminated ASCII header line from a binary TCP octet stream."
  (let ((buf (make-array 128 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop repeat max-len do
      (let ((b (read-byte stream nil nil)))
        (unless b
          (return (if (plusp (length buf)) (octets-to-latin1 buf) nil)))
        (cond
          ((= b 10) ; LF
           (when (and (plusp (length buf)) (= (aref buf (1- (length buf))) 13))
             (decf (fill-pointer buf)))
           (return (octets-to-latin1 buf)))
          (t (vector-push-extend b buf))))
      finally (return (octets-to-latin1 buf)))))

(defun image-url-p (url)
  (and url (stringp url)
       (>= (length url) 11)
       (string-equal url "http://" :end1 7)
       (let ((lo (string-downcase url)))
         (or (search ".png" lo) (search ".jpg" lo) (search ".jpeg" lo)))))

(defun fetch-http-octets (url &key (max-bytes 524288) (timeout 5) (max-redirects 3))
  "Fetch plain-HTTP resource bytes (e.g. station artwork PNG/JPG or Icecast /status-json.xsl).
Returns (simple-array (unsigned-byte 8) (*)) or NIL on failure/HTTPS."
  (ignore-errors
    (let ((cur-url url))
      (dotimes (hop (1+ max-redirects))
        (multiple-value-bind (host port path https-p) (parse-http-url cur-url)
          (when (or (null host) https-p)
            (return-from fetch-http-octets nil))
          (let ((stream (mezzano.network.tcp:tcp-stream-connect
                         host port :element-type '(unsigned-byte 8) :timeout timeout)))
            (unwind-protect
                 (progn
                   (write-sequence
                    (string-to-ascii-octets
                     (format nil "GET ~A HTTP/1.0~C~CHost: ~A~C~CUser-Agent: MezzanoMusic/1.0~C~CConnection: close~C~C~C~C"
                             path #\Return #\Linefeed host #\Return #\Linefeed
                             #\Return #\Linefeed #\Return #\Linefeed #\Return #\Linefeed))
                    stream)
                   (finish-output stream)
                   (let ((status (read-http-line-octets stream))
                         (location nil)
                         (content-len nil))
                     (unless status (return-from fetch-http-octets nil))
                     (loop for ln = (read-http-line-octets stream)
                           while (and ln (plusp (length ln))) do
                             (let ((col (position #\: ln)))
                               (when col
                                 (let ((k (string-downcase (string-trim '(#\Space #\Tab) (subseq ln 0 col))))
                                       (v (string-trim '(#\Space #\Tab) (subseq ln (1+ col)))))
                                   (cond
                                     ((string= k "location") (setf location v))
                                     ((string= k "content-length")
                                      (setf content-len (parse-integer v :junk-allowed t))))))))
                     (cond
                       ((and location (or (search " 301" status) (search " 302" status)
                                          (search " 307" status) (search " 308" status)))
                        (setf cur-url
                              (if (and (plusp (length location)) (char= (char location 0) #\/))
                                  (format nil "http://~A:~D~A" host port location)
                                  location)))
                       ((search " 200" status)
                        (let ((limit (if (and content-len (plusp content-len))
                                         (min max-bytes content-len)
                                         max-bytes))
                              (body (make-array 8192 :element-type '(unsigned-byte 8)
                                                :adjustable t :fill-pointer 0))
                              (chunk (make-array 4096 :element-type '(unsigned-byte 8))))
                          (loop while (< (length body) limit) do
                            (let ((got (read-sequence chunk stream
                                                      :end (min (length chunk) (- limit (length body))))))
                              (when (zerop got) (return))
                              (dotimes (k got)
                                (vector-push-extend (aref chunk k) body))))
                          (let ((out (make-array (length body) :element-type '(unsigned-byte 8))))
                            (replace out body)
                            (return-from fetch-http-octets out))))
                       (t (return-from fetch-http-octets nil)))))
              (ignore-errors (close stream :abort t))))))))
  nil)

(defparameter *observatory-palettes*
  #(((10 28 42) (5 11 17) (92 230 200))
    ((16 19 34) (6 7 14) (108 232 255))
    ((37 17 42) (11 4 14) (255 107 148))
    ((12 31 37) (5 12 15) (125 211 252))
    ((40 27 15) (15 9 4) (245 196 76))
    ((20 20 35) (7 7 14) (168 150 255))
    ((37 18 29) (13 5 10) (255 130 120))
    ((15 34 33) (5 14 14) (108 240 200))
    ((25 16 37) (9 5 15) (192 132 252))
    ((35 25 20) (13 9 7) (255 173 107))))

(defun palette-for-station-key (key)
  (let ((h 5381))
    (loop for ch across (or key "") do
      (setf h (logand (+ (* h 33) (char-code ch)) #x7FFFFFFF)))
    (aref *observatory-palettes* (mod h (length *observatory-palettes*)))))

(defun clean-meta-string (raw &optional (max-len 120))
  (let ((s (string-trim '(#\Space #\Tab #\Return #\Newline) (or raw ""))))
    (let ((out (make-array (min max-len (length s)) :element-type 'character :adjustable t :fill-pointer 0))
          (prev-sp nil))
      (loop for ch across s
            while (< (length out) max-len) do
              (let ((c (if (or (char= ch #\Return) (char= ch #\Newline) (char= ch #\Tab))
                           #\Space ch)))
                (cond
                  ((char= c #\Space)
                   (unless prev-sp
                     (vector-push-extend #\Space out)
                     (setf prev-sp t)))
                  ((>= (char-code c) 32)
                   (vector-push-extend c out)
                   (setf prev-sp nil)))))
      (string-trim '(#\Space) (copy-seq out)))))

(defun format-genre-string (raw)
  "Normalize pipe- or comma-delimited SomaFM/Icecast/Radio-Browser tags into a clean typographic strip."
  (let ((parts nil)
        (cur (make-array 32 :element-type 'character :adjustable t :fill-pointer 0)))
    (flet ((flush ()
             (let ((tok (string-trim '(#\Space #\Tab #\Return #\Newline) (copy-seq cur))))
               (setf (fill-pointer cur) 0)
               (when (and (plusp (length tok))
                          (not (member tok parts :test #'string-equal)))
                 (push tok parts)))))
      (loop for ch across (or raw "") do
        (if (or (char= ch #\|) (char= ch #\,) (char= ch #\;))
            (flush)
            (vector-push-extend ch cur)))
      (flush))
    (let ((picked (subseq (nreverse parts) 0 (min 4 (length parts)))))
      (if picked
          (format nil "~{~A~^ · ~}" picked)
          ""))))

(defun classify-station-moods (genre desc name)
  "Assign Astrolabe moods (:ambient :night :breaks :jazz) from real tags/genres."
  (let ((hay (string-downcase (format nil "~A ~A ~A" (or genre "") (or desc "") (or name ""))))
        (moods nil))
    (flet ((has-any (&rest needles)
             (some (lambda (n) (search n hay)) needles)))
      (when (has-any "ambient" "chill" "downtempo" "drone" "space" "lounge" "mellow" "sleep" "relax" "calm" "acoustic" "folk" "classical")
        (push :ambient moods))
      (when (has-any "night" "vapor" "synth" "dark" "cyber" "noir" "lo-fi" "lofi" "late" "dream" "chillwave" "retrowave" "electronic" "techno" "trance" "dub")
        (push :night moods))
      (when (has-any "dnb" "drum" "jungle" "break" "idm" "glitch" "hip-hop" "hiphop" "beats" "funk" "house" "electro" "club" "dance" "garage")
        (push :breaks moods))
      (when (has-any "jazz" "soul" "blues" "bossa" "swing" "lounge" "groove" "r&b" "funk")
        (push :jazz moods)))
    (or (nreverse moods) (list :all))))

(defun parse-json-text (text)
  "Parse JSON TEXT using YASON (objects as EQUAL hash-tables, arrays as vectors)."
  (handler-case
      (let ((*read-eval* nil))
        (yason:parse text :object-as :hash-table :json-arrays-as-vectors t))
    (error () nil)))

(defun jget (obj key &optional default)
  (if (hash-table-p obj)
      (multiple-value-bind (val found) (gethash key obj)
        (if found val default))
      default))

(defun json-int (val &optional (default 0))
  (let ((n (cond
             ((integerp val) val)
             ((numberp val) (ignore-errors (truncate val)))
             ((stringp val) (parse-integer val :junk-allowed t))
             (t nil))))
    (if (integerp n)
        (max -1000000000 (min 1000000000 n))
        default)))

(defun json-str (val)
  (if (stringp val) val ""))

(defun playable-http-mp3-url-p (url)
  "True when URL is a direct plain-HTTP audio stream (not HTTPS and not a playlist wrapper)."
  (and (stringp url)
       (>= (length url) 10)
       (string-equal url "http://" :end1 7)
       (let ((lo (string-downcase url)))
         (not (or (search ".m3u8" lo)
                  (search ".pls" lo)
                  (search ".m3u" lo)
                  (search ".asx" lo)
                  (search ".xspf" lo))))))

(defun parse-and-apply-somafm-json (json-text)
  "Parse live SomaFM /channels.json with YASON: update existing SomaFM channels
AND dynamically discover all remaining live SomaFM channels!"
  (let ((doc (parse-json-text json-text)))
    (unless (hash-table-p doc)
      (return-from parse-and-apply-somafm-json 0))
    (let ((channels (jget doc "channels"))
          (stations (ensure-radio-directory))
          (updated 0)
          (added 0))
      (unless (vectorp channels)
        (return-from parse-and-apply-somafm-json 0))
      (sup:with-mutex (*radio-lock*)
        (let ((by-soma (make-hash-table :test 'equal))
              (by-url (make-hash-table :test 'equal)))
          (dotimes (i (length stations))
            (let ((st (aref stations i)))
              (when (radio-station-soma-id st)
                (setf (gethash (string-downcase (radio-station-soma-id st)) by-soma) st))
              (setf (gethash (string-downcase (radio-station-url st)) by-url) st)))
          (loop for ch across channels
                when (hash-table-p ch) do
                  (let* ((sid (clean-meta-string (json-str (jget ch "id")) 48))
                         (sid-lo (string-downcase sid))
                         (title (clean-meta-string (json-str (jget ch "title")) 64))
                         (lis (json-int (jget ch "listeners") 0))
                         (lp (clean-meta-string (json-str (jget ch "lastPlaying")) 120))
                         (genre (format-genre-string (json-str (jget ch "genre"))))
                         (desc (clean-meta-string (json-str (jget ch "description")) 220))
                         (dj (clean-meta-string (json-str (jget ch "dj")) 64))
                         (img (let ((u1 (json-str (jget ch "image")))
                                    (u2 (json-str (jget ch "largeimage"))))
                                (cond ((image-url-p u1) u1)
                                      ((image-url-p u2) u2)
                                      (t nil))))
                         (st (and (plusp (length sid-lo)) (gethash sid-lo by-soma))))
                    (when (plusp (length sid-lo))
                      (unless st
                        ;; Discover new live SomaFM channel over plain HTTP MP3!
                        (let ((url (format nil "http://ice1.somafm.com/~A-128-mp3" sid-lo)))
                          (unless (gethash (string-downcase url) by-url)
                            (let ((pal (palette-for-station-key sid-lo)))
                              (setf st (make-radio-station
                                        :code "SFO"
                                        :name (if (plusp (length title))
                                                  (format nil "SomaFM · ~A" title)
                                                  (format nil "SomaFM · ~A" sid))
                                        :city "SAN FRANCISCO"
                                        :tz -8
                                        :listeners (max 1 lis)
                                        :fmt "128k MP3"
                                        :moods (classify-station-moods genre desc title)
                                        :url url
                                        :soma-id sid-lo
                                        :icy (if (plusp (length lp)) lp (if (plusp (length desc)) desc "Live SomaFM Stream"))
                                        :bg0 (first pal)
                                        :bg1 (second pal)
                                        :tint (third pal)
                                        :genre genre
                                        :description desc
                                        :dj dj
                                        :homepage (format nil "https://somafm.com/~A/" sid-lo)
                                        :image-url img))
                              (vector-push-extend st stations)
                              (setf (gethash sid-lo by-soma) st
                                    (gethash (string-downcase url) by-url) st)
                              (incf added)
                              (incf updated)))))
                      (when st
                        (when (plusp lis)
                          (setf (radio-station-listeners st) lis)
                          (when (> lis (radio-station-listener-peak st))
                            (setf (radio-station-listener-peak st) lis))
                          (incf updated))
                        (when (plusp (length genre))
                          (setf (radio-station-genre st) genre))
                        (when (plusp (length desc))
                          (setf (radio-station-description st) desc))
                        (when (plusp (length dj))
                          (setf (radio-station-dj st) dj))
                        (when (and img (null (radio-station-image-url st)))
                          (setf (radio-station-image-url st) img))
                        (when (zerop (length (radio-station-homepage st)))
                          (setf (radio-station-homepage st) (format nil "https://somafm.com/~A/" sid-lo)))
                        (when (and (plusp (length lp))
                                   (not (and (eq st *active-station*) (eq *radio-status* :live))))
                          (setf (radio-station-icy st) lp)
                          (incf updated)))))))
        (when (plusp updated)
          (bump-radio-gen)))
      (values updated added))))

(defun guess-country-tz (cc)
  (let ((u (string-upcase (or cc ""))))
    (cond
      ((member u '("US" "CA" "MX") :test #'string=) -5)
      ((member u '("BR" "AR" "CL") :test #'string=) -3)
      ((member u '("GB" "UK" "IE" "PT") :test #'string=) 0)
      ((member u '("DE" "FR" "NL" "BE" "CH" "AT" "IT" "ES" "PL" "SE" "NO" "DK" "CZ" "HU") :test #'string=) 1)
      ((member u '("FI" "GR" "RO" "UA" "EE" "LV" "LT" "ZA") :test #'string=) 2)
      ((member u '("RU" "TR") :test #'string=) 3)
      ((member u '("IN") :test #'string=) 5)
      ((member u '("CN" "SG" "HK" "TW" "PH" "MY") :test #'string=) 8)
      ((member u '("JP" "KR") :test #'string=) 9)
      ((member u '("AU") :test #'string=) 10)
      ((member u '("NZ") :test #'string=) 12)
      (t 0))))

(defun parse-and-merge-radiobrowser-json (json-text &key (max-add 65))
  "Parse a Radio-Browser JSON station array with YASON and merge verified plain-HTTP MP3 Icecast stations
into *RADIO-STATIONS* (deduplicating URLs, names, and SomaFM mirrors)."
  (let ((arr (parse-json-text json-text)))
    (unless (vectorp arr)
      (return-from parse-and-merge-radiobrowser-json 0))
    (let ((stations (ensure-radio-directory))
          (added 0))
      (sup:with-mutex (*radio-lock*)
        (let ((seen-url (make-hash-table :test 'equal))
              (seen-name (make-hash-table :test 'equal)))
          (dotimes (i (length stations))
            (let ((st (aref stations i)))
              (setf (gethash (string-downcase (radio-station-url st)) seen-url) t
                    (gethash (string-downcase (radio-station-name st)) seen-name) t)))
          (loop for obj across arr
                while (< added max-add)
                when (hash-table-p obj) do
                  (let* ((u-res (clean-meta-string (json-str (jget obj "url_resolved")) 240))
                         (u-raw (clean-meta-string (json-str (jget obj "url")) 240))
                         (url (if (plusp (length u-res)) u-res u-raw))
                         (url-lo (string-downcase url))
                         (codec (string-upcase (json-str (jget obj "codec"))))
                         (ok-flag (let ((raw-ok (jget obj "lastcheckok" 1)))
                                    (if (null raw-ok) 0 (json-int raw-ok 1))))
                         (name (clean-meta-string (json-str (jget obj "name")) 56))
                         (name-lo (string-downcase name)))
                    (when (and (plusp (length name))
                               (plusp ok-flag)
                               (playable-http-mp3-url-p url)
                               (or (zerop (length codec)) (search "MP3" codec))
                               (not (search "somafm.com" url-lo))
                               (not (gethash url-lo seen-url))
                               (not (gethash name-lo seen-name)))
                      (let* ((cc-raw (string-upcase (clean-meta-string (json-str (jget obj "countrycode")) 3)))
                             (code (if (>= (length cc-raw) 2) cc-raw "NET"))
                             (state (clean-meta-string (json-str (jget obj "state")) 22))
                             (country (clean-meta-string (json-str (jget obj "country")) 22))
                             (city (string-upcase (cond ((plusp (length state)) state)
                                                        ((plusp (length country)) country)
                                                        (t "INTERNET"))))
                             (br (let ((b (json-int (jget obj "bitrate") 128)))
                                   (if (<= 32 b 512) b 128)))
                             (tags-raw (json-str (jget obj "tags")))
                             (genre (format-genre-string tags-raw))
                             (home (clean-meta-string (json-str (jget obj "homepage")) 160))
                             (fav (clean-meta-string (json-str (jget obj "favicon")) 200))
                             (img (when (image-url-p fav) fav))
                             (clicks (json-int (jget obj "clickcount") 0))
                             (votes (json-int (jget obj "votes") 0))
                             (lis (max 14 (min 4800 (+ (truncate clicks 6) (truncate votes 15)))))
                             (pal (palette-for-station-key (concatenate 'string name-lo url-lo)))
                             (st (make-radio-station
                                  :code code
                                  :name name
                                  :city city
                                  :tz (guess-country-tz code)
                                  :listeners lis
                                  :fmt (format nil "~Dk MP3" br)
                                  :bitrate br
                                  :moods (classify-station-moods genre tags-raw name)
                                  :url url
                                  :soma-id nil
                                  :icy (if (plusp (length genre)) genre "Live Icecast Stream")
                                  :bg0 (first pal)
                                  :bg1 (second pal)
                                  :tint (third pal)
                                  :genre genre
                                  :description (if (plusp (length genre))
                                                   (format nil "Live public Icecast stream (~A) · ~A" city genre)
                                                   (format nil "Live public Icecast stream (~A)" city))
                                  :homepage home
                                  :image-url img)))
                        (vector-push-extend st stations)
                        (setf (gethash url-lo seen-url) t
                              (gethash name-lo seen-name) t)
                        (incf added))))))
        (when (plusp added)
          (bump-radio-gen)))
      added)))

(defun url-encode-query (str)
  (with-output-to-string (out)
    (loop for ch across (or str "") do
      (let ((c (char-code ch)))
        (cond
          ((or (<= #x30 c #x39) (<= #x41 c #x5A) (<= #x61 c #x7A)
               (member ch '(#\- #\_ #\. #\~)))
           (write-char ch out))
          ((char= ch #\Space)
           (write-string "%20" out))
          ((< c #x80)
           (format out "%~2,'0X" c))
          ((< c #x800)
           (format out "%~2,'0X%~2,'0X"
                   (logior #xC0 (ash c -6))
                   (logior #x80 (logand c #x3F))))
          ((< c #x10000)
           (format out "%~2,'0X%~2,'0X%~2,'0X"
                   (logior #xE0 (ash c -12))
                   (logior #x80 (logand (ash c -6) #x3F))
                   (logior #x80 (logand c #x3F))))
          (t
           (format out "%~2,'0X%~2,'0X%~2,'0X%~2,'0X"
                   (logior #xF0 (ash c -18))
                   (logior #x80 (logand (ash c -12) #x3F))
                   (logior #x80 (logand (ash c -6) #x3F))
                   (logior #x80 (logand c #x3F)))))))))

(defun fetch-radiobrowser-path (path &key (max-bytes 262144) (timeout 5))
  "Fetch plain-HTTP Radio-Browser API path from de1 mirror with automatic fi1 fallback."
  (dolist (host '("de1.api.radio-browser.info" "fi1.api.radio-browser.info"))
    (let ((octs (fetch-http-octets (format nil "http://~A~A" host path)
                                   :max-bytes max-bytes :timeout timeout :max-redirects 2)))
      (when (and octs (> (length octs) 2))
        (return-from fetch-radiobrowser-path (octets-to-utf8 octs)))))
  nil)

(defun pick-icecast-source-object (sources path)
  "Select the Icecast mountpoint object matching PATH from /status-json.xsl icestats.source."
  (cond
    ((hash-table-p sources) sources)
    ((and (vectorp sources) (plusp (length sources)))
     (or (when (and path (> (length path) 1))
           (loop for s across sources
                 when (and (hash-table-p s)
                           (search path (json-str (jget s "listenurl"))))
                   return s))
         (aref sources 0)))
    (t nil)))

(defun probe-icecast-status-async (station)
  "Query standard Icecast 2.4+ /status-json.xsl using YASON for live listeners, peak, genre & description."
  (when (and station (null (radio-station-soma-id station)))
    (let ((url (radio-station-url station)))
      (multiple-value-bind (host port path https-p) (parse-http-url url)
        (when (and host (not https-p))
          (sup:make-thread
           (lambda ()
             (let* ((status-url (format nil "http://~A:~D/status-json.xsl" host port))
                    (octs (fetch-http-octets status-url :max-bytes 131072 :timeout 4)))
               (when (and octs (plusp (length octs)))
                 (let* ((doc (parse-json-text (octets-to-utf8 octs)))
                        (icestats (and doc (jget doc "icestats")))
                        (src (and icestats (pick-icecast-source-object (jget icestats "source") path))))
                   (when (hash-table-p src)
                     (let ((lis (json-int (jget src "listeners") -1))
                           (peak (json-int (jget src "listener_peak") 0))
                           (genre (format-genre-string (json-str (jget src "genre"))))
                           (desc (clean-meta-string (json-str (jget src "server_description")) 200))
                           (sname (clean-meta-string (json-str (jget src "server_name")) 64)))
                       (sup:with-mutex (*radio-lock*)
                         (when (>= lis 0) (setf (radio-station-listeners station) lis))
                         (when (plusp peak) (setf (radio-station-listener-peak station) peak))
                         (when (and (plusp (length genre)) (zerop (length (radio-station-genre station))))
                           (setf (radio-station-genre station) genre))
                         (when (and (plusp (length desc)) (zerop (length (radio-station-description station))))
                           (setf (radio-station-description station) desc))
                         (when (and (plusp (length sname)) (string= (radio-station-code station) "NET"))
                           (setf (radio-station-name station) sname))
                         (bump-radio-gen))))))))
           :name "Icecast status probe"))))))

(defun refresh-directory-async ()
  "Silently discover all ~36 live SomaFM channels + ~65 verified plain-HTTP MP3 Icecast stations
from Radio-Browser over plain HTTP in a single background thread."
  (let ((now (get-internal-run-time)))
    (sup:with-mutex (*radio-lock*)
      (when (or *directory-refreshing*
                (and (plusp *directory-last-refresh*)
                     (< (- now *directory-last-refresh*)
                        (* 45 internal-time-units-per-second))))
        (return-from refresh-directory-async nil))
      (setf *directory-refreshing* t
            *directory-last-refresh* now)))
  (sup:make-thread
   (lambda ()
     (unwind-protect
          (progn
            ;; 1. Live SomaFM API: refresh listeners/now-playing AND add all ~36 channels!
            (ignore-errors
              (let ((octs (fetch-http-octets "http://api.somafm.com/channels.json"
                                             :max-bytes 262144 :timeout 6)))
                (when (and octs (plusp (length octs)))
                  (parse-and-apply-somafm-json (octets-to-utf8 octs)))))
            ;; 2. Live Radio-Browser global plain-HTTP MP3 Icecast directory discovery!
            (unless *radiobrowser-loaded*
              (ignore-errors
                (let ((txt (fetch-radiobrowser-path
                            "/json/stations/search?limit=120&order=clickcount&reverse=true&codec=MP3&hidebroken=true"
                            :max-bytes 327680 :timeout 6)))
                  (when (and txt (plusp (length txt)))
                    (let ((added (parse-and-merge-radiobrowser-json txt :max-add 65)))
                      (when (plusp added)
                        (setf *radiobrowser-loaded* t))))))))
       (sup:with-mutex (*radio-lock*)
         (setf *directory-refreshing* nil))))
   :name "Radio directory discovery"))

(defun search-directory-async (raw-query)
  "On-demand non-blocking Radio-Browser live search with latest-query coalescing
so fast typing never drops the final query."
  (let ((q (string-downcase (clean-meta-string raw-query 48))))
    (when (< (length q) 3)
      (return-from search-directory-async nil))
    (sup:with-mutex (*remote-search-lock*)
      (when (and (not *remote-search-pending*)
                 (string= q *last-remote-search-query*))
        (return-from search-directory-async nil))
      (when *remote-search-pending*
        (setf *queued-remote-search-query* q)
        (return-from search-directory-async nil))
      (setf *remote-search-pending* t
            *queued-remote-search-query* q))
    (let ((spawned nil))
      (unwind-protect
           (progn
             (sup:make-thread
              (lambda ()
                (unwind-protect
                     (loop
                       (let ((cur-q (sup:with-mutex (*remote-search-lock*)
                                      (let ((next *queued-remote-search-query*))
                                        (setf *queued-remote-search-query* nil)
                                        (unless (and next (>= (length next) 3))
                                          ;; Clear pending under the SAME lock so a concurrent keystroke can NEVER be lost!
                                          (setf *remote-search-pending* nil))
                                        next))))
                         (unless (and cur-q (>= (length cur-q) 3))
                           (return))
                         (unless (string= cur-q *last-remote-search-query*)
                           (let ((ok nil))
                             (ignore-errors
                               (let* ((enc (url-encode-query cur-q))
                                      (txt (fetch-radiobrowser-path
                                            (format nil "/json/stations/search?name=~A&limit=28&order=clickcount&reverse=true&codec=MP3&hidebroken=true"
                                                    enc)
                                            :max-bytes 196608 :timeout 5))
                                      (added (if txt
                                                 (progn (setf ok t)
                                                        (parse-and-merge-radiobrowser-json txt :max-add 20))
                                                 0)))
                                 (when (< added 4)
                                   (let ((txt2 (fetch-radiobrowser-path
                                                (format nil "/json/stations/search?tag=~A&limit=20&order=clickcount&reverse=true&codec=MP3&hidebroken=true"
                                                        enc)
                                                :max-bytes 163840 :timeout 5)))
                                     (when txt2
                                       (setf ok t)
                                       (parse-and-merge-radiobrowser-json txt2 :max-add 12))))))
                             (when ok
                               (sup:with-mutex (*remote-search-lock*)
                                 (setf *last-remote-search-query* cur-q)))
                             (bump-radio-gen)))))
                  (sup:with-mutex (*remote-search-lock*)
                    (setf *remote-search-pending* nil))
                  (bump-radio-gen)))
              :name "Radio live search")
             (setf spawned t))
        (unless spawned
          (sup:with-mutex (*remote-search-lock*)
            (setf *remote-search-pending* nil
                  *queued-remote-search-query* nil)))))))

;;;; Native Icecast / SHOUTcast HTTP/ICY streaming client, curated station directory,
;;;; live SomaFM directory metadata updater, and glitchless overlap-warmed MP3
;;;; Harmony source (radio-source) for Mezzano Music Astrolabe Radio.
(defpackage #:mezzano.music.radio
  (:use #:cl)
  (:local-nicknames (#:sup #:mezzano.supervisor)
                    (#:mixed #:org.shirakumo.fraf.mixed)
                    (#:harmony #:org.shirakumo.fraf.harmony))
  (:export #:radio-station
           #:radio-station-code
           #:radio-station-name
           #:radio-station-city
           #:radio-station-tz
           #:radio-station-listeners
           #:radio-station-fmt
           #:radio-station-moods
           #:radio-station-url
           #:radio-station-soma-id
           #:radio-station-icy
           #:radio-station-hist
           #:radio-station-bg0
           #:radio-station-bg1
           #:radio-station-tint
           #:radio-station-genre
           #:radio-station-description
           #:radio-station-dj
           #:radio-station-homepage
           #:radio-station-image-url
           #:radio-station-server-info
           #:radio-station-listener-peak
           #:radio-station-sample-rate
           #:radio-station-bitrate
           #:radio-station-channels
           #:*radio-lock*
           #:*radio-stations*
           #:*saved-station-urls*
           #:*favorited-tracks*
           #:*recent-direct-urls*
           #:*radio-generation*
           #:*active-station*
           #:*radio-status*
           #:*radio-error*
           #:*radio-wake-fn*
           #:ensure-radio-directory
           #:station-saved-p
           #:toggle-station-saved
           #:track-favorited-p
           #:toggle-track-favorited
           #:add-or-find-direct-station
           #:parse-http-url
           #:refresh-directory-async
           #:search-directory-async
           #:*remote-search-pending*
           #:fetch-http-octets
           #:radio-buffer-ms
           #:radio-stream-stats
           #:radio-session
           #:start-radio-session
           #:stop-radio-session
           #:stop-active-radio-session
           #:flush-active-radio-ring
           #:radio-stream-target
           #:make-radio-stream-target
           #:radio-source
           #:bump-radio-gen))

(in-package #:mezzano.music.radio)

;;; =========================================================================
;;; Station Model & Persistent Heap State
;;; =========================================================================

(defstruct radio-station
  (code "NET" :type string)
  (name "" :type string)
  (city "INTERNET" :type string)
  (tz 0 :type fixnum)
  (listeners 0 :type fixnum)
  (fmt "128k MP3" :type string)
  (moods '(:all))
  (url "" :type string)
  (soma-id nil)
  (icy "Ready to tune..." :type string)
  (hist nil)
  (bg0 '(16 19 34))
  (bg1 '(6 7 14))
  (tint '(108 232 255))
  ;; Rich live Icecast / directory metadata
  (genre "" :type string)
  (description "" :type string)
  (dj "" :type string)
  (homepage "" :type string)
  (image-url nil)
  (server-info "" :type string)
  (listener-peak 0 :type fixnum)
  (sample-rate 44100 :type fixnum)
  (bitrate 128 :type fixnum)
  (channels 2 :type fixnum))

(defvar *active-radio-session* nil)
(defvar *radio-batches-decoded* 0)
(defvar *radio-dropped-bytes* 0)
(defvar *radio-underrun-count* 0)
(defvar *radio-decode-ms-total* 0)
(defvar *radio-skipped-bytes* 0)

(defvar *radio-lock* (sup:make-mutex "Music radio"))
(defvar *radio-stations* nil)
(defvar *saved-station-urls* (make-hash-table :test 'equal))
(defvar *favorited-tracks* (make-hash-table :test 'equal))
(defvar *recent-direct-urls*
  (list "http://ice1.somafm.com/groovesalad-128-mp3"
        "http://radio.plaza.one/mp3"
        "http://jungletrain.net:8000/"
        "http://stream.radioparadise.com/mp3-192"))
(defvar *radio-generation* 0)
(defvar *active-station* nil)
(defvar *radio-status* :idle) ; :idle :connecting :buffering :reconnecting :live :error
(defvar *radio-error* nil)
(defvar *radio-wake-fn* nil)
(defvar *directory-refreshing* nil)
(defvar *directory-last-refresh* 0)
(defvar *radiobrowser-loaded* nil)
(defvar *remote-search-pending* nil)
(defvar *last-remote-search-query* "")
(defvar *queued-remote-search-query* nil)
(defvar *remote-search-lock* (sup:make-mutex "Radio remote search"))

(defun bump-radio-gen ()
  (setf *radio-generation* (logand (1+ *radio-generation*) #x3FFFFFFF))
  (let ((fn *radio-wake-fn*))
    (when fn
      (ignore-errors (funcall fn)))))

(defun make-default-stations ()
  "Verified live plain-HTTP Icecast / SHOUTcast MP3 stations across all moods."
  (let ((v (make-array 18 :adjustable t :fill-pointer 0)))
    (flet ((add (code name city tz listeners fmt moods url soma-id icy bg0 bg1 tint
                      &key saved genre desc homepage)
             (let ((st (make-radio-station
                        :code code :name name :city city :tz tz
                        :listeners listeners :fmt fmt :moods moods
                        :url url :soma-id soma-id :icy icy
                        :bg0 bg0 :bg1 bg1 :tint tint
                        :genre (or genre "")
                        :description (or desc "")
                        :homepage (or homepage ""))))
               (vector-push-extend st v)
               (when saved
                 (setf (gethash url *saved-station-urls*) t)))))
      (add "SFO" "SomaFM · Groove Salad" "SAN FRANCISCO" -8 1420 "128k MP3"
           '(:ambient) "http://ice1.somafm.com/groovesalad-128-mp3" "groovesalad"
           "Ambient & Downtempo Beats" '(10 28 42) '(5 11 17) '(92 230 200)
           :saved t :genre "ambient · downtempo"
           :desc "A nicely chilled plate of ambient/downtempo beats and grooves."
           :homepage "https://somafm.com/groovesalad/")
      (add "TYO" "Nightwave Plaza" "TOKYO" 9 380 "128k MP3"
           '(:night :ambient) "http://radio.plaza.one/mp3" nil
           "24/7 Vaporwave & Future Funk" '(16 19 34) '(6 7 14) '(108 232 255)
           :saved t :genre "vaporwave · future funk"
           :desc "24/7 commercial-free vaporwave, future funk & nocturnal synth radio."
           :homepage "https://plaza.one/")
      (add "LDN" "Jungletrain · 24/7 DnB" "LONDON" 0 245 "256k MP3"
           '(:breaks :night) "http://jungletrain.net:8000/" nil
           "Drum & Bass / Jungle Live" '(37 17 42) '(11 4 14) '(255 107 148)
           :saved t :genre "drum & bass · jungle"
           :desc "24/7 underground drum & bass and jungle live DJ sets since 2001."
           :homepage "https://jungletrain.net/")
      (add "SFO" "SomaFM · Drone Zone" "SAN FRANCISCO" -8 860 "128k MP3"
           '(:ambient :night) "http://ice1.somafm.com/dronezone-128-mp3" "dronezone"
           "Atmospheric Ambient Space" '(12 31 37) '(5 12 15) '(125 211 252)
           :saved t :genre "ambient · space"
           :desc "Served best chilled, safe with most medications. Atmospheric textures with minimal beats."
           :homepage "https://somafm.com/dronezone/")
      (add "LAS" "SomaFM · DEF CON Radio" "LAS VEGAS" -8 410 "128k MP3"
           '(:breaks :night) "http://ice1.somafm.com/defcon-128-mp3" "defcon"
           "Music for Hacking & Cyber" '(14 20 33) '(6 8 14) '(108 232 255)
           :genre "electronic · cyber" :homepage "https://somafm.com/defcon/")
      (add "ZRH" "Radio Swiss Jazz" "BASEL" 1 620 "128k MP3"
           '(:jazz) "http://stream.srg-ssr.ch/m/rsj/mp3_128" nil
           "24/7 Classic & Modern Jazz" '(40 27 15) '(15 9 4) '(245 196 76)
           :genre "jazz · soul · blues"
           :desc "24/7 Swiss public broadcaster channel dedicated to classic & contemporary jazz."
           :homepage "https://www.radioswissjazz.ch/")
      (add "SFO" "SomaFM · Cliqhop IDM" "SAN FRANCISCO" -8 190 "128k MP3"
           '(:breaks :night) "http://ice1.somafm.com/cliqhop-128-mp3" "cliqhop"
           "Blips'n'Beeps & Glitch IDM" '(22 23 45) '(7 7 18) '(168 150 255)
           :genre "idm · glitch" :homepage "https://somafm.com/cliqhop/")
      (add "LAX" "Radio Paradise · Main" "PARADISE" -8 3200 "192k MP3"
           '(:all) "http://stream.radioparadise.com/mp3-192" nil
           "Eclectic Listener-Supported Mix" '(37 18 29) '(13 5 10) '(255 130 120)
           :genre "eclectic · indie · rock"
           :desc "Listener-supported eclectic blend of indie, classic rock, world & electronica."
           :homepage "https://radioparadise.com/")
      (add "LAX" "Radio Paradise · Mellow" "PARADISE" -8 980 "192k MP3"
           '(:ambient :jazz) "http://stream.radioparadise.com/mellow-192" nil
           "Mellow Acoustic & Indie Mix" '(15 38 37) '(5 16 16) '(108 240 200)
           :genre "mellow · acoustic · indie"
           :desc "Radio Paradise's gentler, mellower, acoustic and ambient curated stream."
           :homepage "https://radioparadise.com/")
      (add "SFO" "SomaFM · Deep Space One" "SAN FRANCISCO" -8 340 "128k MP3"
           '(:ambient :night) "http://ice1.somafm.com/deepspaceone-128-mp3" "deepspaceone"
           "Deep Ambient Electronic Space" '(13 28 35) '(5 10 14) '(140 224 255)
           :genre "ambient · space" :homepage "https://somafm.com/deepspaceone/")
      (add "SFO" "SomaFM · Lush" "SAN FRANCISCO" -8 310 "128k MP3"
           '(:ambient) "http://ice1.somafm.com/lush-128-mp3" "lush"
           "Sensuous & Mellow Electronica" '(36 16 26) '(12 5 9) '(255 130 156)
           :genre "electronica · vocal" :homepage "https://somafm.com/lush/")
      (add "SFO" "SomaFM · Secret Agent" "SAN FRANCISCO" -8 290 "128k MP3"
           '(:jazz) "http://ice1.somafm.com/secretagent-128-mp3" "secretagent"
           "Downtempo Lounge & Spy Jazz" '(36 25 14) '(14 9 5) '(245 196 76)
           :genre "lounge · downtempo" :homepage "https://somafm.com/secretagent/")
      (add "SFO" "SomaFM · Sonic Universe" "SAN FRANCISCO" -8 72 "128k MP3"
           '(:jazz :small) "http://ice1.somafm.com/sonicuniverse-128-mp3" "sonicuniverse"
           "Nu-Jazz & Avant-Garde Groove" '(35 25 20) '(13 9 7) '(255 173 107)
           :genre "nu-jazz · avant-garde" :homepage "https://somafm.com/sonicuniverse/")
      (add "SFO" "SomaFM · Fluid" "SAN FRANCISCO" -8 68 "128k MP3"
           '(:jazz :breaks :small) "http://ice1.somafm.com/fluid-128-mp3" "fluid"
           "Instrumental Hip-Hop & Soul" '(15 36 36) '(5 15 16) '(108 240 200)
           :genre "hip-hop · future soul" :homepage "https://somafm.com/fluid/")
      (add "SFO" "SomaFM · Vaporwaves" "SAN FRANCISCO" -8 185 "128k MP3"
           '(:night :ambient) "http://ice1.somafm.com/vaporwaves-128-mp3" "vaporwaves"
           "All Vaporwave, All Night" '(26 16 44) '(9 5 18) '(192 132 252)
           :genre "vaporwave · chillwave" :homepage "https://somafm.com/vaporwaves/")
      (add "SFO" "SomaFM · n5MD Radio" "SAN FRANCISCO" -8 42 "128k MP3"
           '(:ambient :small :night) "http://ice1.somafm.com/n5md-128-mp3" "n5md"
           "Emotional Experimental & IDM" '(18 23 34) '(7 9 14) '(156 196 255)
           :genre "experimental · idm" :homepage "https://somafm.com/n5md/")
      (add "SFO" "SomaFM · Dark Zone" "SAN FRANCISCO" -8 54 "128k MP3"
           '(:night :ambient :small) "http://ice1.somafm.com/darkzone-128-mp3" "darkzone"
           "Dark Ambient & Industrial" '(21 19 33) '(7 6 14) '(168 150 255)
           :genre "dark ambient · industrial" :homepage "https://somafm.com/darkzone/")
      (add "SFO" "SomaFM · Space Station" "SAN FRANCISCO" -8 430 "128k MP3"
           '(:ambient :night) "http://ice1.somafm.com/spacestation-128-mp3" "spacestation"
           "Spaced-Out Mid-Tempo Ambient" '(12 25 36) '(5 9 15) '(125 211 252)
           :genre "ambient · space" :homepage "https://somafm.com/spacestation/"))
    v))

(defun ensure-radio-directory ()
  (sup:with-mutex (*radio-lock*)
    (unless (and *radio-stations* (plusp (length *radio-stations*)))
      (setf *radio-stations* (make-default-stations)))
    *radio-stations*))

(defun station-saved-p (station)
  (and station (gethash (radio-station-url station) *saved-station-urls*) t))

(defun toggle-station-saved (station)
  (when station
    (sup:with-mutex (*radio-lock*)
      (let ((url (radio-station-url station)))
        (if (gethash url *saved-station-urls*)
            (progn (remhash url *saved-station-urls*) (bump-radio-gen) nil)
            (progn (setf (gethash url *saved-station-urls*) t) (bump-radio-gen) t))))))

(defun track-favorited-p (title)
  (and title (plusp (length title)) (gethash title *favorited-tracks*) t))

(defun toggle-track-favorited (title)
  (when (and title (plusp (length title)))
    (sup:with-mutex (*radio-lock*)
      (if (gethash title *favorited-tracks*)
          (progn (remhash title *favorited-tracks*) (bump-radio-gen) nil)
          (progn (setf (gethash title *favorited-tracks*) t) (bump-radio-gen) t)))))

;;; =========================================================================
;;; URL Parsing & Direct Stream Registration
;;; =========================================================================

(defun parse-http-url (raw-url)
  "Parse http://host[:port][/path] into (values host port path https-p), or NIL on invalid."
  (let* ((s (string-trim '(#\Space #\Tab #\Return #\Newline) (or raw-url "")))
         (len (length s))
         (https-p nil)
         (rest nil))
    (cond
      ((and (>= len 7) (string-equal s "http://" :end1 7))
       (setf rest (subseq s 7)))
      ((and (>= len 8) (string-equal s "https://" :end1 8))
       (setf https-p t
             rest (subseq s 8)))
      (t (return-from parse-http-url nil)))
    (let* ((slash (position #\/ rest))
           (hostport (if slash (subseq rest 0 slash) rest))
           (path (if slash (subseq rest slash) "/"))
           (colon (position #\: hostport))
           (host (if colon (subseq hostport 0 colon) hostport))
           (port (if colon
                     (or (parse-integer hostport :start (1+ colon) :junk-allowed t)
                         (if https-p 443 80))
                     (if https-p 443 80))))
      (when (plusp (length host))
        (values host port (if (plusp (length path)) path "/") https-p)))))

(defun add-or-find-direct-station (raw-url)
  "Find existing station by URL or register a new direct HTTP Icecast station at index 0."
  (let* ((url (string-trim '(#\Space #\Tab #\Return #\Newline) (or raw-url "")))
         (stations (ensure-radio-directory)))
    (sup:with-mutex (*radio-lock*)
      ;; Push into recent URLs
      (setf *recent-direct-urls*
            (cons url (subseq (remove url *recent-direct-urls* :test #'string-equal)
                              0 (min 5 (length (remove url *recent-direct-urls* :test #'string-equal))))))
      (dotimes (i (length stations))
        (when (string-equal url (radio-station-url (aref stations i)))
          (return-from add-or-find-direct-station (values (aref stations i) i))))
      (multiple-value-bind (host port path) (parse-http-url url)
        (declare (ignore port))
        (let* ((hstr (string-upcase (or host "STREAM")))
               (slug-raw (if (and path (> (length path) 1))
                             (let ((last-sl (position #\/ path :from-end t)))
                               (subseq path (1+ (or last-sl 0))))
                             hstr))
               (slug (if (plusp (length slug-raw)) slug-raw hstr))
               (st (make-radio-station
                    :code "NET"
                    :name slug
                    :city (subseq hstr 0 (min 18 (length hstr)))
                    :tz 0
                    :listeners 1
                    :fmt "HTTP ICY"
                    :moods '(:all)
                    :url url
                    :icy "Connecting..."
                    :hist (list (format nil "Dialed ~A" url))
                    :bg0 '(16 19 34)
                    :bg1 '(6 7 14)
                    :tint '(108 232 255))))
          ;; Insert at front
          (vector-push-extend st stations)
          (loop for k from (1- (length stations)) downto 1 do
            (setf (aref stations k) (aref stations (1- k))))
          (setf (aref stations 0) st)
          (bump-radio-gen)
          (values st 0))))))

;;; =========================================================================
;;; Live SomaFM Directory Refresher (Async Plain HTTP /channels.json)
;;; =========================================================================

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

;;; =========================================================================
;;; ICY Stream Metadata Parser & MPEG Layer III Frame Synchronizer
;;; =========================================================================

(defun parse-icy-metadata-block (raw-bytes len)
  "Extract (values stream-title stream-url) from an ICY metadata block."
  (when (plusp len)
    (let* ((actual-end (loop for i from (1- len) downto 0
                             unless (zerop (aref raw-bytes i))
                               return (1+ i)
                             finally (return 0)))
           (txt (octets-to-utf8 raw-bytes 0 actual-end)))
      (flet ((extract (key)
               (let ((p0 (search key txt :test #'char-equal)))
                 (when p0
                   (let* ((start (+ p0 (length key)))
                          (p1 (or (search "';" txt :start2 start)
                                  (position #\' txt :start start)
                                  (length txt)))
                          (val (string-trim '(#\Space #\Tab #\Return #\Newline)
                                            (subseq txt start (min p1 (length txt))))))
                     (when (plusp (length val)) val))))))
        (values (extract "StreamTitle='")
                (extract "StreamUrl='"))))))

(defun record-station-icy (station title &optional stream-url)
  (when station
    (sup:with-mutex (*radio-lock*)
      (let ((changed nil))
        (when (and title (plusp (length title)))
          (let ((old (radio-station-icy station)))
            (unless (string= old title)
              (when (and old (plusp (length old))
                         (not (search "Connecting" old))
                         (not (search "Ready to tune" old))
                         (not (search "Buffering" old)))
                (let ((h (remove old (radio-station-hist station) :test #'string=)))
                  (setf (radio-station-hist station)
                        (cons old (subseq h 0 (min 7 (length h)))))))
              (setf (radio-station-icy station) title
                    changed t))))
        (when (image-url-p stream-url)
          (unless (equal stream-url (radio-station-image-url station))
            (setf (radio-station-image-url station) stream-url
                  changed t)))
        (when changed
          (bump-radio-gen))))))

(defparameter *mpeg1-l3-bitrates*
  #(0 32 40 48 56 64 80 96 112 128 160 192 224 256 320 0))
(defparameter *mpeg2-l3-bitrates*
  #(0 8 16 24 32 40 48 56 64 80 96 112 128 144 160 0))
(defparameter *mpeg1-l2-bitrates*
  #(0 32 48 56 64 80 96 112 128 160 192 224 256 320 384 0))
(defparameter *mpeg1-sr* #(44100 48000 32000 0))
(defparameter *mpeg2-sr* #(22050 24000 16000 0))
(defparameter *mpeg25-sr* #(11025 12000 8000 0))

(defun parse-mpeg-header (buf pos end)
  "Validate a 4-byte MPEG Layer II/III frame header at BUF[POS].
Returns (values frame-bytes samples-per-frame sample-rate ver lay) or NIL."
  (when (> (+ pos 4) end)
    (return-from parse-mpeg-header nil))
  (let ((b0 (aref buf pos))
        (b1 (aref buf (+ pos 1)))
        (b2 (aref buf (+ pos 2))))
    (when (and (= b0 #xFF) (= (logand b1 #xE0) #xE0))
      (let ((ver (ldb (byte 2 3) b1))
            (lay (ldb (byte 2 1) b1))
            (bri (ldb (byte 4 4) b2))
            (sri (ldb (byte 2 2) b2))
            (pad (ldb (byte 1 1) b2)))
        (when (and (/= ver 1) (or (= lay 1) (= lay 2))
                   (<= 1 bri 14) (<= 0 sri 2))
          (let* ((sr (ecase ver
                       (3 (aref *mpeg1-sr* sri))
                       (2 (aref *mpeg2-sr* sri))
                       (0 (aref *mpeg25-sr* sri))))
                 (kbps (cond
                         ((and (= ver 3) (= lay 1)) (aref *mpeg1-l3-bitrates* bri))
                         ((= lay 1) (aref *mpeg2-l3-bitrates* bri))
                         ((= ver 3) (aref *mpeg1-l2-bitrates* bri))
                         (t (aref *mpeg2-l3-bitrates* bri)))))
            (when (and (plusp sr) (plusp kbps))
              (let* ((samples (if (and (= lay 1) (/= ver 3)) 576 1152))
                     (coef (if (= samples 576) 72000 144000))
                     (fbytes (+ (truncate (* coef kbps) sr) pad)))
                (when (<= 24 fbytes 2880)
                  (values fbytes samples sr ver lay))))))))))

;;; =========================================================================
;;; HTTP/ICY Connection Opener (HTTP/1.x 200, ICY 200 OK, 301/302/307/308)
;;; =========================================================================

(defun open-icy-connection (url &optional (max-redirects 4) &key abort-fn)
  "Open plain-HTTP Icecast/SHOUTcast stream with Icy-MetaData: 1.
Returns (values stream metaint header-plist)."
  (let ((cur-url url))
    (dotimes (hop (1+ max-redirects))
      (when (and abort-fn (funcall abort-fn))
        (error "Radio stream cancelled"))
      (multiple-value-bind (host port path https-p) (parse-http-url cur-url)
        (unless host
          (error "Invalid stream URL: ~A" cur-url))
        (when https-p
          (error "HTTPS streams need TLS — try an http:// mount!"))
        (let ((stream (mezzano.network.tcp:tcp-stream-connect
                       host port
                       :element-type '(unsigned-byte 8)
                       :timeout 6)))
          (let ((keep nil))
            (unwind-protect
                 (progn
                   (write-sequence
                    (string-to-ascii-octets
                     (format nil "GET ~A HTTP/1.0~C~CHost: ~A~C~CUser-Agent: MezzanoMusic/1.0~C~CAccept: */*~C~CIcy-MetaData: 1~C~CConnection: close~C~C~C~C"
                             path #\Return #\Linefeed
                             host #\Return #\Linefeed
                             #\Return #\Linefeed
                             #\Return #\Linefeed
                             #\Return #\Linefeed
                             #\Return #\Linefeed
                             #\Return #\Linefeed))
                    stream)
                   (let ((status (read-http-line-octets stream)))
                     (unless status
                       (error "Stream closed before HTTP headers (~A)" host))
                     (let ((metaint 0)
                           (icy-name nil)
                           (icy-genre nil)
                           (icy-desc nil)
                           (icy-url nil)
                           (icy-br nil)
                           (icy-sr nil)
                           (server-hdr nil)
                           (ctype "audio/mpeg")
                           (location nil))
                       (loop for ln = (read-http-line-octets stream)
                             while (and ln (plusp (length ln))) do
                               (let ((col (position #\: ln)))
                                 (when col
                                   (let ((k (string-downcase (string-trim '(#\Space #\Tab) (subseq ln 0 col))))
                                         (v (string-trim '(#\Space #\Tab) (subseq ln (1+ col)))))
                                     (cond
                                       ((string= k "icy-metaint")
                                        (setf metaint (or (parse-integer v :junk-allowed t) 0)))
                                       ((string= k "icy-name") (setf icy-name v))
                                       ((string= k "icy-genre") (setf icy-genre v))
                                       ((string= k "icy-description") (setf icy-desc v))
                                       ((string= k "icy-url") (setf icy-url v))
                                       ((string= k "icy-br") (setf icy-br (parse-integer v :junk-allowed t)))
                                       ((string= k "icy-sr") (setf icy-sr (parse-integer v :junk-allowed t)))
                                       ((string= k "server") (setf server-hdr v))
                                       ((string= k "content-type") (setf ctype (string-downcase v)))
                                       ((string= k "location") (setf location v)))))))
                       (cond
                         ((and location
                               (or (search " 301" status) (search " 302" status)
                                   (search " 303" status) (search " 307" status)
                                   (search " 308" status)))
                          (setf cur-url location))
                         ((or (search " 200" status)
                              (and (>= (length status) 7)
                                   (string-equal status "ICY 200" :end1 7)))
                          (setf keep t)
                          (return-from open-icy-connection
                            (values stream metaint
                                    (list :name icy-name :genre icy-genre :desc icy-desc
                                          :url icy-url :br icy-br :sr icy-sr
                                          :server server-hdr :ctype ctype))))
                         (t
                          (error "Stream rejected: ~A" status))))))
              (unless keep
                (ignore-errors (close stream :abort t))))))))
    (error "Too many HTTP redirects for ~A" url)))

(defun apply-icy-headers (station hdrs)
  "Populate real station name, genre, description, homepage, bitrate & server info from live HTTP headers."
  (when (and station hdrs)
    (sup:with-mutex (*radio-lock*)
      (let ((name (getf hdrs :name))
            (genre (getf hdrs :genre))
            (desc (getf hdrs :desc))
            (hurl (getf hdrs :url))
            (br (getf hdrs :br))
            (sr (getf hdrs :sr))
            (srv (getf hdrs :server)))
        ;; Adopt real icy-name for direct HTTP mounts (or when station name was a placeholder)
        (when (and name (plusp (length name))
                   (or (string= (radio-station-code station) "NET")
                       (zerop (length (radio-station-name station)))))
          (setf (radio-station-name station) name))
        (when (and genre (plusp (length genre)))
          (setf (radio-station-genre station) genre))
        (when (and desc (plusp (length desc)) (zerop (length (radio-station-description station))))
          (setf (radio-station-description station) desc))
        (when (and hurl (plusp (length hurl)) (zerop (length (radio-station-homepage station))))
          (setf (radio-station-homepage station) hurl))
        (when (and br (plusp br))
          (setf (radio-station-bitrate station) br
                (radio-station-fmt station) (format nil "~Dk MP3" br)))
        (when (and sr (plusp sr))
          (setf (radio-station-sample-rate station) sr))
        (when (and srv (plusp (length srv)))
          (setf (radio-station-server-info station) srv))
        (bump-radio-gen)))))

;;; =========================================================================
;;; Glitchless Zero-Drop Streaming MP3 Harmony Source (radio-source)
;;; =========================================================================

(defconstant +pcm-ring-size+ 524288) ; ~2.97s stereo 44.1kHz s16le ring buffer (jitter-proof!)
(defconstant +pcm-ring-mask+ (1- +pcm-ring-size+))
(defconstant +overlap-frames+ 3)     ; 3 frames = 3456 samples (~1250B > 511B Layer III reservoir + 529-sample polyphase synth!)

(defstruct radio-session
  (url "" :type string)
  (station nil)
  (ring (make-array +pcm-ring-size+ :element-type '(unsigned-byte 8))
        :type (simple-array (unsigned-byte 8) (*)))
  (ring-r 0 :type fixnum)
  (ring-w 0 :type fixnum)
  (ring-count 0 :type fixnum)
  (ring-lock (sup:make-mutex "Radio PCM ring"))
  (ring-cvar (sup:make-condition-variable "Radio PCM ring"))
  (tcp-stream nil)
  (worker nil)
  (stop-p nil)
  (ready-p nil)
  (detected-sr 44100 :type fixnum)
  (fatal-error nil)
  (abort-fn nil))

(defun radio-session-cancelled-p (session)
  "Return T when SESSION was explicitly superseded/cancelled by its caller."
  (let ((fn (radio-session-abort-fn session)))
    (and fn (funcall fn))))

(defun radio-session-aborted-p (session)
  (or (radio-session-stop-p session)
      (radio-session-cancelled-p session)))

(defun stop-radio-session (session)
  "Stop SESSION's worker thread, abort any active TCP stream, and wake ring waiters."
  (when session
    (sup:with-mutex ((radio-session-ring-lock session))
      (setf (radio-session-stop-p session) t)
      (sup:condition-notify (radio-session-ring-cvar session) t))
    (let ((s (radio-session-tcp-stream session)))
      (when s
        (setf (radio-session-tcp-stream session) nil)
        (ignore-errors (close s :abort t))))
    (sup:with-mutex (*radio-lock*)
      (when (eq *active-radio-session* session)
        (setf *active-radio-session* nil))))
  nil)

(defun stop-active-radio-session ()
  "Immediately abort whichever RADIO-SESSION is currently active or connecting."
  (let ((sess (sup:with-mutex (*radio-lock*) *active-radio-session*)))
    (when sess
      (stop-radio-session sess))))

(defun radio-buffer-ms ()
  "Return live decoded PCM buffer depth in milliseconds for the active radio stream."
  (let ((sess *active-radio-session*))
    (if sess
        (let ((cnt (radio-session-ring-count sess))
              (sr (max 8000 (radio-session-detected-sr sess))))
          (truncate (* cnt 1000) (* sr 4)))
        0)))

(defun radio-stream-stats ()
  "Return (values batches-decoded dropped-bytes underruns buffer-ms decode-ms-avg skipped-bytes)."
  (values *radio-batches-decoded*
          *radio-dropped-bytes*
          *radio-underrun-count*
          (radio-buffer-ms)
          (if (plusp *radio-batches-decoded*)
              (truncate *radio-decode-ms-total* *radio-batches-decoded*)
              0)
          *radio-skipped-bytes*))

(defun flush-active-radio-ring (&key (keep-ms 180))
  "Skip stale buffered PCM in the active radio ring down to KEEP-MS so unpause snaps near live edge
without causing an immediate underrun pop."
  (let ((sess *active-radio-session*))
    (when sess
      (sup:with-mutex ((radio-session-ring-lock sess))
        (let* ((cnt (radio-session-ring-count sess))
               (sr (max 8000 (radio-session-detected-sr sess)))
               (keep (min cnt (logand (truncate (* (max 0 keep-ms) sr 4) 1000) -4)))
               (drop (logand (- cnt keep) -4)))
          (when (plusp drop)
            (setf (radio-session-ring-r sess)
                  (logand (+ (radio-session-ring-r sess) drop) +pcm-ring-mask+)
                  (radio-session-ring-count sess) (- cnt drop)))
          (sup:condition-notify (radio-session-ring-cvar sess) t)))
      t)))

(defclass radio-stream-target ()
  ((url :initarg :url :reader radio-stream-target-url)
   (station :initarg :station :initform nil :reader radio-stream-target-station)
   (session :initarg :session :initform nil :reader radio-stream-target-session)))

(defun make-radio-stream-target (url &optional station session)
  (make-instance 'radio-stream-target :url url :station station :session session))

(defclass radio-source (mixed:source)
  ((url :initarg :url :reader radio-source-url)
   (station :initarg :station :initform nil :reader radio-source-station)
   (session :initarg :session :initform nil :accessor radio-source-session)
   (last-l :initform 0 :type fixnum :accessor radio-source-last-l)
   (last-r :initform 0 :type fixnum :accessor radio-source-last-r)))

(defmethod mixed:frame-count ((source radio-source))
  nil) ; Infinite live stream (natively supported by Harmony!)

(defun radio-ring-push (session buf start count)
  "Push COUNT bytes from BUF[START..START+COUNT) into SESSION's circular PCM ring."
  (let ((lock (radio-session-ring-lock session))
        (cvar (radio-session-ring-cvar session))
        (ring (radio-session-ring session))
        (off 0))
    (loop while (and (< off count) (not (radio-session-aborted-p session))) do
      (sup:with-mutex (lock)
        (loop while (and (not (radio-session-aborted-p session))
                         (> (radio-session-ring-count session) #.(* 3 (truncate +pcm-ring-size+ 4))))
              do (sup:condition-wait cvar lock))
        (when (radio-session-aborted-p session)
          (return))
        (let* ((free (- +pcm-ring-size+ (radio-session-ring-count session)))
               (n (min (- count off) free)))
          (when (plusp n)
            (let* ((w (radio-session-ring-w session))
                   (src-off (+ start off))
                   (first-n (min n (- +pcm-ring-size+ w))))
              (replace ring buf :start1 w :end1 (+ w first-n) :start2 src-off :end2 (+ src-off first-n))
              (when (< first-n n)
                (let ((rem (- n first-n)))
                  (replace ring buf :start1 0 :end1 rem :start2 (+ src-off first-n) :end2 (+ src-off n))))
              (setf (radio-session-ring-w session) (logand (+ w n) +pcm-ring-mask+))
              (incf (radio-session-ring-count session) n)
              (incf off n)
              (unless (radio-session-ready-p session)
                (when (>= (radio-session-ring-count session) 196608)
                  (setf (radio-session-ready-p session) t)
                  (sup:condition-notify cvar t))))))))))

(defun decode-mp3-batch-to-ring (session raw-vec raw-len fresh-samples has-overlap-p
                                         wasm-out-ptr wasm-out-size batch-pcm)
  "Decode a frame-aligned MPEG batch (4 overlap + fresh frames) via libmad WASM.
Uses END-ALIGNED exact-sample extraction: takes the exact trailing FRESH-SAMPLES*4 bytes
so any MAD_ERROR_BADDATAPTR warm-up skips at the start NEVER drop real fresh audio frames!
Yields between small 4 KB WASM decode slices so Harmony's real-time audio mixer never stalls."
  (when (or (zerop raw-len) (radio-session-aborted-p session))
    (return-from decode-mp3-batch-to-ring nil))
  (let ((t0 (get-internal-run-time))
        (in-ptr (cffi:foreign-funcall "mp3_alloc" :unsigned-long raw-len :pointer)))
    (when (cffi:null-pointer-p in-ptr)
      (return-from decode-mp3-batch-to-ring nil))
    (let ((owned nil)
          (ctx nil))
      (unwind-protect
           (progn
             (cffi-sys::with-reactor
               (let ((base (cffi:pointer-address in-ptr)))
                 (replace (wasm2cl:wasm-context-memory (cffi-sys::reactor))
                          raw-vec :start1 base :end1 (+ base raw-len) :end2 raw-len)))
             (setf ctx (cffi:foreign-funcall "mp3_open_owned"
                                             :pointer in-ptr :unsigned-long raw-len :pointer)
                   owned t)
             (unless (cffi:null-pointer-p ctx)
               (let ((sr (cffi:foreign-funcall "mp3_sample_rate" :pointer ctx :unsigned-int))
                     (ch (cffi:foreign-funcall "mp3_channels" :pointer ctx :unsigned-int))
                     (st (radio-session-station session)))
                 (when (and (plusp sr) (/= sr (radio-session-detected-sr session)))
                   (setf (radio-session-detected-sr session) sr)
                   (when st
                     (setf (radio-station-sample-rate st) sr)))
                 (when (and st (plusp ch))
                   (setf (radio-station-channels st) ch)))
               (let ((out-base (cffi:pointer-address wasm-out-ptr))
                     (pcm-cap (length batch-pcm))
                     (pcm-len 0))
                 (loop until (radio-session-aborted-p session) do
                   (let ((got (cffi:foreign-funcall "mp3_decode"
                                                    :pointer ctx
                                                    :pointer wasm-out-ptr
                                                    :int wasm-out-size :int)))
                     (when (<= got 0)
                       (return))
                     (let ((take (min got (- pcm-cap pcm-len))))
                       (when (plusp take)
                         (cffi-sys::with-reactor
                           (replace batch-pcm
                                    (wasm2cl:wasm-context-memory (cffi-sys::reactor))
                                    :start1 pcm-len :end1 (+ pcm-len take)
                                    :start2 out-base :end2 (+ out-base take)))
                         (incf pcm-len take)))
                     (sup:thread-yield)))
                 (when (and (plusp pcm-len) (not (radio-session-aborted-p session)))
                   (let* ((fresh-bytes (* fresh-samples 4))
                          (emit-len (if has-overlap-p (min pcm-len fresh-bytes) pcm-len))
                          (emit-start (- pcm-len emit-len))
                          (elapsed-ms (truncate (* 1000 (- (get-internal-run-time) t0))
                                                internal-time-units-per-second)))
                     (incf *radio-batches-decoded*)
                     (incf *radio-decode-ms-total* elapsed-ms)
                     (when (and has-overlap-p (< pcm-len fresh-bytes))
                       (incf *radio-dropped-bytes* (- fresh-bytes pcm-len)))
                     (when (plusp emit-len)
                       (radio-ring-push session batch-pcm emit-start emit-len)))))))
        (when (and ctx (not (cffi:null-pointer-p ctx)))
          (cffi:foreign-funcall "mp3_close" :pointer ctx :void))
        (unless owned
          (cffi:foreign-free in-ptr))))))

(defun radio-worker-loop (session)
  "Background thread: open HTTP/ICY socket (with auto-reconnect on drop), adopt real ICY
headers, demux StreamTitle/StreamUrl metadata, synchronize MPEG frames, and feed
bit-exact end-aligned stereo s16le PCM to RADIO-SESSION."
  (let ((station (radio-session-station session))
        (url (radio-session-url session))
        (wasm-out-size 32768) ; 32 KB decode slices -> ~4 FFI calls per 627ms batch -> minimal yield overhead!
        (wasm-out-ptr nil)
        (batch-pcm (make-array 262144 :element-type '(unsigned-byte 8))))
    (flet ((set-status-if-active (status &optional (err nil err-p))
             (sup:with-mutex (*radio-lock*)
               (when (and (eq *active-radio-session* session)
                          (not (radio-session-aborted-p session)))
                 (setf *radio-status* status)
                 (when err-p
                   (setf *radio-error* err))
                 (bump-radio-gen)))))
      (sup:with-mutex (*radio-lock*)
        (unless (radio-session-aborted-p session)
          (setf *active-radio-session* session
                *radio-batches-decoded* 0
                *radio-dropped-bytes* 0
                *radio-underrun-count* 0
                *radio-decode-ms-total* 0
                *radio-skipped-bytes* 0
                *radio-status* :connecting
                *radio-error* nil)
          (bump-radio-gen)))
      (unless (radio-session-aborted-p session)
        (probe-icecast-status-async station))
      (unwind-protect
           (progn
             (when (radio-session-aborted-p session)
               (return-from radio-worker-loop nil))
             (handler-case
                 (progn
                   (setf wasm-out-ptr (cffi:foreign-funcall "mp3_alloc" :unsigned-long wasm-out-size :pointer))
                   (when (cffi:null-pointer-p wasm-out-ptr)
                     (error "Out of WASM memory for radio decoder")))
               (error (c)
                 (let ((msg (princ-to-string c)))
                   (setf (radio-session-fatal-error session) msg)
                   (set-status-if-active :error msg))
                 (return-from radio-worker-loop nil)))
             (loop for attempt from 0 to 3
                   until (radio-session-aborted-p session) do
                     (handler-case
                         (multiple-value-bind (stream metaint hdrs)
                             (open-icy-connection url 4 :abort-fn (lambda () (radio-session-aborted-p session)))
                           (when (radio-session-aborted-p session)
                             (ignore-errors (close stream :abort t))
                             (return))
                           (let ((ctype (or (getf hdrs :ctype) "audio/mpeg")))
                             (when (or (search "ogg" ctype) (search "flac" ctype) (search "aac" ctype))
                               (ignore-errors (close stream :abort t))
                               (error "Unsupported codec ~A (MP3 Icecast supported)" ctype)))
                           (apply-icy-headers station hdrs)
                           (setf (radio-session-tcp-stream session) stream)
                           (set-status-if-active :buffering)
                           (let* ((acc (make-array 65536 :element-type '(unsigned-byte 8)))
                                  (acc-len 0)
                                  (net-chunk (make-array 4096 :element-type '(unsigned-byte 8)))
                                  (meta-buf (make-array 4096 :element-type '(unsigned-byte 8)))
                                  (until-meta metaint)
                                  (overlap-buf (make-array 16384 :element-type '(unsigned-byte 8)))
                                  (overlap-len 0)
                                  (batch-buf (make-array 65536 :element-type '(unsigned-byte 8)))
                                  (combined-buf (make-array 81920 :element-type '(unsigned-byte 8)))
                                  (batch-len 0)
                                  (batch-frames 0)
                                  (batch-samples 0)
                                  (recent-starts (make-array 64 :element-type 'fixnum :initial-element 0))
                                  (first-batch-p t)
                                  (synced-p nil))
                             (flet ((flush-batch ()
                                      (when (plusp batch-frames)
                                        (let ((total (+ overlap-len batch-len)))
                                          (when (<= total (length combined-buf))
                                            (when (plusp overlap-len)
                                              (replace combined-buf overlap-buf :end1 overlap-len :end2 overlap-len))
                                            (replace combined-buf batch-buf :start1 overlap-len :end1 total :end2 batch-len)
                                            (decode-mp3-batch-to-ring session combined-buf total
                                                                      batch-samples (plusp overlap-len)
                                                                      wasm-out-ptr wasm-out-size batch-pcm))
                                          (let* ((keep-n (min +overlap-frames+ batch-frames))
                                                 (keep-idx (- batch-frames keep-n))
                                                 (keep-off (aref recent-starts keep-idx))
                                                 (keep-bytes (- batch-len keep-off)))
                                            (when (<= keep-bytes (length overlap-buf))
                                              (replace overlap-buf batch-buf
                                                       :end1 keep-bytes :start2 keep-off :end2 batch-len)
                                              (setf overlap-len keep-bytes)))
                                          (setf batch-len 0
                                                batch-frames 0
                                                batch-samples 0
                                                first-batch-p nil)
                                          (when (and (radio-session-ready-p session)
                                                     (not (eq *radio-status* :live)))
                                            (set-status-if-active :live))))))
                               (loop until (radio-session-aborted-p session) do
                                 (let* ((want (if (plusp metaint)
                                                  (min (length net-chunk) until-meta)
                                                  (length net-chunk)))
                                        (got (if (plusp want)
                                                 (read-sequence net-chunk stream :end want)
                                                 0)))
                                   (when (and (plusp want) (zerop got))
                                     (return)) ; EOF -> attempt gentle reconnect
                                   (when (plusp got)
                                     (when (> (+ acc-len got) (length acc))
                                       (setf acc-len 0 synced-p nil))
                                     (replace acc net-chunk :start1 acc-len :end1 (+ acc-len got) :end2 got)
                                     (incf acc-len got)
                                     (when (plusp metaint)
                                       (decf until-meta got)))
                                   (when (and (plusp metaint) (zerop until-meta))
                                     (let ((mlen-b (read-byte stream nil nil)))
                                       (unless mlen-b (return))
                                       (let ((mlen (* mlen-b 16)))
                                         (when (plusp mlen)
                                           (let ((mgot (read-sequence meta-buf stream :end (min mlen (length meta-buf)))))
                                             (when (plusp mgot)
                                               (multiple-value-bind (title surl) (parse-icy-metadata-block meta-buf mgot)
                                                 (when (or title surl)
                                                   (record-station-icy station title surl)))))))
                                       (setf until-meta metaint)))
                                   (let ((pos 0))
                                     (loop while (<= (+ pos 4) acc-len) do
                                       (multiple-value-bind (fbytes samps sr ver lay)
                                           (parse-mpeg-header acc pos acc-len)
                                         (declare (ignore sr))
                                         (cond
                                           ((null fbytes)
                                            (when synced-p (incf *radio-skipped-bytes*))
                                            (incf pos))
                                           ((> (+ pos fbytes (if synced-p 0 4)) acc-len) (return))
                                           (t
                                            (let ((ok t))
                                              (unless synced-p
                                                (multiple-value-bind (nb ns nsr nver nlay)
                                                    (parse-mpeg-header acc (+ pos fbytes) acc-len)
                                                  (declare (ignore ns nsr))
                                                  (unless (and nb (= nver ver) (= nlay lay))
                                                    (setf ok nil))))
                                              (if ok
                                                  (progn
                                                    (setf synced-p t)
                                                    (when (or (>= batch-frames 48)
                                                              (> (+ batch-len fbytes) (length batch-buf)))
                                                      (flush-batch))
                                                    (setf (aref recent-starts batch-frames) batch-len)
                                                    (replace batch-buf acc
                                                             :start1 batch-len :end1 (+ batch-len fbytes)
                                                             :start2 pos :end2 (+ pos fbytes))
                                                    (incf batch-len fbytes)
                                                    (incf batch-frames)
                                                    (incf batch-samples samps)
                                                    (incf pos fbytes)
                                                    (when (>= batch-frames (if first-batch-p 12 24))
                                                      (flush-batch)))
                                                  (incf pos)))))))
                                     (when (plusp pos)
                                       (let ((rem (- acc-len pos)))
                                         (when (plusp rem)
                                           (replace acc acc :end1 rem :start2 pos :end2 acc-len))
                                         (setf acc-len rem))))))
                               (let ((s (radio-session-tcp-stream session)))
                                 (when s
                                   (setf (radio-session-tcp-stream session) nil)
                                   (ignore-errors (close s :abort t))))
                               ;; If stream dropped mid-playback (was already ready), gently reconnect;
                               ;; if it closed before audio became ready or retries exhausted, fail cleanly.
                               (cond
                                 ((radio-session-aborted-p session)
                                  (return))
                                 ((or (not (radio-session-ready-p session)) (>= attempt 3))
                                  (let ((msg "Stream closed by server"))
                                    (setf (radio-session-fatal-error session) msg)
                                    (set-status-if-active :error msg))
                                  (return))
                                 (t
                                  (set-status-if-active :reconnecting)
                                  (sleep 1.2))))))
                       (error (c)
                         (let ((s (radio-session-tcp-stream session)))
                           (when s
                             (setf (radio-session-tcp-stream session) nil)
                             (ignore-errors (close s :abort t))))
                         (cond
                           ((radio-session-aborted-p session) (return))
                           ;; First-connect errors (e.g. HTTPS/404/unsupported codec) fail immediately!
                           ((or (not (radio-session-ready-p session)) (>= attempt 3))
                            (let ((msg (princ-to-string c)))
                              (setf (radio-session-fatal-error session) msg)
                              (set-status-if-active :error msg))
                            (return))
                           (t
                            (set-status-if-active :reconnecting)
                            (sleep 1.2)))))))
        (sup:with-mutex (*radio-lock*)
          (when (eq *active-radio-session* session)
            (setf *active-radio-session* nil)))
        (sup:with-mutex ((radio-session-ring-lock session))
          (setf (radio-session-stop-p session) t)
          (sup:condition-notify (radio-session-ring-cvar session) t))
        (when (and wasm-out-ptr (not (cffi:null-pointer-p wasm-out-ptr)))
          (ignore-errors (cffi:foreign-free wasm-out-ptr)))
        (let ((s (radio-session-tcp-stream session)))
          (when s
            (setf (radio-session-tcp-stream session) nil)
            (ignore-errors (close s :abort t))))))))

(defun start-radio-session (url station &key abort-fn)
  "Connect and pre-buffer an Icecast/SHOUTcast MP3 stream without holding playback locks.
Returns the ready RADIO-SESSION, or NIL if ABORT-FN triggered before connect completed."
  (let ((session (make-radio-session :url url :station station :abort-fn abort-fn)))
    (setf (radio-session-worker session)
          (sup:make-thread (lambda () (radio-worker-loop session))
                           :name "Icecast radio stream"))
    ;; Wait up to 8s (> 6s TCP connect timeout) for initial stream connect + sample-rate
    ;; detection so Harmony configures its resampler cleanly before audio mixing begins.
    (let ((deadline (+ (get-internal-run-time) (* 8 internal-time-units-per-second))))
      (loop
        (when (radio-session-cancelled-p session)
          (stop-radio-session session)
          (return-from start-radio-session nil))
        (when (or (radio-session-fatal-error session)
                  (radio-session-ready-p session)
                  (radio-session-stop-p session)
                  (>= (get-internal-run-time) deadline))
          (return))
        (sleep 0.04)))
    (when (radio-session-cancelled-p session)
      (stop-radio-session session)
      (return-from start-radio-session nil))
    (when (radio-session-fatal-error session)
      (let ((err (radio-session-fatal-error session)))
        (stop-radio-session session)
        (error "~A" err)))
    (when (radio-session-stop-p session)
      (stop-radio-session session)
      (error "Radio stream closed before audio started"))
    (unless (radio-session-ready-p session)
      (stop-radio-session session)
      (error "Timed out buffering radio stream"))
    session))

(defmethod initialize-instance :after ((source radio-source) &key url station session)
  (let* ((sess (or session (start-radio-session url station)))
         (pack (mixed:pack source)))
    (unless sess
      (error "Radio stream cancelled"))
    (setf (radio-source-session source) sess)
    (setf (mixed:channels pack) 2
          (mixed:encoding pack) :int16
          (mixed:samplerate pack) (radio-session-detected-sr sess))))

(defmethod mixed:free ((source radio-source))
  (let ((sess (radio-source-session source)))
    (setf (radio-source-session source) nil)
    (when sess
      (stop-radio-session sess)))
  nil)

(defmethod mixed:mix ((source radio-source))
  (cffi-sys::with-reactor
    (let ((pack (mixed:pack source))
          (sess (radio-source-session source)))
      (cond
        ((or (null sess) (radio-session-aborted-p sess))
         (when (zerop (mixed:available-read pack))
           (setf (mixed:done-p source) t)))
        (t
         (multiple-value-bind (start size) (mixed:request-write pack #xffffffff)
           (when (plusp size)
             (let* ((ptr (mixed:data-ptr (mixed:data pack) start))
                    (base (cffi:pointer-address ptr))
                    (wasm-mem (wasm2cl:wasm-context-memory (cffi-sys::reactor)))
                    (ring (radio-session-ring sess))
                    (lock (radio-session-ring-lock sess))
                    (cvar (radio-session-ring-cvar sess))
                    (copied 0))
               (sup:with-mutex (lock)
                 (let* ((avail (logand (radio-session-ring-count sess) -4))
                        (want (min (logand size -4) avail)))
                   (when (plusp want)
                     (let* ((r (radio-session-ring-r sess))
                            (first-n (min want (- +pcm-ring-size+ r))))
                       (replace wasm-mem ring
                                :start1 base :end1 (+ base first-n)
                                :start2 r :end2 (+ r first-n))
                       (when (< first-n want)
                         (let ((rem (- want first-n)))
                           (replace wasm-mem ring
                                    :start1 (+ base first-n) :end1 (+ base want)
                                    :start2 0 :end2 rem)))
                       (setf (radio-session-ring-r sess) (logand (+ r want) +pcm-ring-mask+))
                       (decf (radio-session-ring-count sess) want)
                       (setf copied want)
                       (sup:condition-notify cvar t)))))
               (cond
                 ((plusp copied)
                  (let* ((end-off (+ base copied -4))
                         (ul (logior (aref wasm-mem end-off) (ash (aref wasm-mem (+ end-off 1)) 8)))
                         (ur (logior (aref wasm-mem (+ end-off 2)) (ash (aref wasm-mem (+ end-off 3)) 8))))
                    (setf (radio-source-last-l source) (if (>= ul 32768) (- ul 65536) ul)
                          (radio-source-last-r source) (if (>= ur 32768) (- ur 65536) ur)))
                  (mixed:finish-write pack copied)
                  (incf (mixed:frame-position source) (ash copied -2)))
                 (t
                  ;; Rare network underrun: smooth ramp from last sample to zero (no click/pop!)
                  (when (radio-session-ready-p sess)
                    (incf *radio-underrun-count*))
                  (let* ((sil (min (logand size -4) 1024))
                         (frames (ash sil -2))
                         (ll (radio-source-last-l source))
                         (lr (radio-source-last-r source)))
                    (if (and (zerop ll) (zerop lr))
                        (fill wasm-mem 0 :start base :end (+ base sil))
                        (let ((ramp (min frames 64)))
                          (dotimes (i frames)
                            (let* ((sl (if (< i ramp) (truncate (* ll (- ramp i)) ramp) 0))
                                   (sr (if (< i ramp) (truncate (* lr (- ramp i)) ramp) 0))
                                   (off (+ base (ash i 2))))
                              (setf (aref wasm-mem off) (logand sl #xFF)
                                    (aref wasm-mem (+ off 1)) (logand (ash sl -8) #xFF)
                                    (aref wasm-mem (+ off 2)) (logand sr #xFF)
                                    (aref wasm-mem (+ off 3)) (logand (ash sr -8) #xFF))))
                          (setf (radio-source-last-l source) 0
                                (radio-source-last-r source) 0)))
                    (mixed:finish-write pack sil))))))))))))

(defmethod harmony:make-source-for ((target radio-stream-target) &rest initargs)
  (apply #'make-instance 'radio-source
         :url (radio-stream-target-url target)
         :station (radio-stream-target-station target)
         :session (radio-stream-target-session target)
         initargs))

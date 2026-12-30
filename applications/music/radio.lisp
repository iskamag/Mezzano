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

;;; Station Model & Persistent Heap State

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

;;; URL Parsing & Direct Stream Registration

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

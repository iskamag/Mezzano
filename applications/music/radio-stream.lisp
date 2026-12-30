(in-package #:mezzano.music.radio)

;;; ICY Stream Metadata Parser & MPEG Layer III Frame Synchronizer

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

;;; HTTP/ICY Connection Opener (HTTP/1.x 200, ICY 200 OK, 301/302/307/308)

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

;;; Glitchless Zero-Drop Streaming MP3 Harmony Source (radio-source)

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

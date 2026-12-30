;;;; Native Mezzano output for Harmony. The mixed pack stores interleaved
;;;; stereo samples. Mezzano handles device selection and resampling.
(defpackage #:org.shirakumo.fraf.mixed.mezzano
  (:use #:cl)
  (:local-nicknames (#:mixed #:org.shirakumo.fraf.mixed)
                    (#:sound #:mezzano.driver.sound))
  (:export #:drain #:sink #:pcm-hook
           #:*tactile-audio-enabled*
           #:trigger-tactile-tick
           #:trigger-tactile-switch
           #:update-tactile-volume))

(in-package #:org.shirakumo.fraf.mixed.mezzano)

(defclass drain (mixed:drain)
  ((sink :reader sink)
   (pcm-hook :initform nil :accessor pcm-hook)))

(defmethod initialize-instance :after ((drain drain) &key program-name)
  (declare (ignore program-name))
  (unless (= 2 (mixed:channels drain))
    (error "Mezzano requires a stereo output."))
  (unless mezzano.driver.sound::*cards*
    (error "No sound card registered."))
  (setf (mixed:encoding (mixed:pack drain)) :int16
        (slot-value drain 'sink)
        (sound:make-sound-output-sink :format :pcm-s16le
                                      :sample-rate (mixed:samplerate drain)
                                      :buffer-duration 0.1)))

(defmethod mixed:mix ((drain drain))
  (mixed:with-buffer-tx (data start size (mixed:pack drain))
    (when (plusp size)
      ;; A visualizer may copy this range before the pack is reused.
      (when (pcm-hook drain)
        (funcall (pcm-hook drain) data start size))
      (sound:output-sound data (sink drain) :start start :end (+ start size))
      (mixed:finish size))))

(defmethod mixed:end ((drain drain))
  (sound:flush-sink (sink drain)))

(defmethod mixed:free ((drain drain))
  (when (slot-boundp drain 'sink)
    (sound:flush-sink (sink drain))))

;;; =========================================================================
;;; Zero-Cons Hardware-Mixed Tactile Audio Cues (Velvet Haptic NO-LPF + Bayonet)
;;; =========================================================================
;;; Uses a dedicated lightweight Mezzano sound-output-sink so cues:
;;; - Work seamlessly whether music is playing, paused, or stopped
;;; - Never pollute Harmony's pcm-hook / visualizer FFT
;;; - Choke monophonically via flush-sink (zero overlap comb-filtering, NO LPF!)
;;; - Cons 0 bytes on trigger (all stereo float32 buffers pre-baked once at init)

(defvar *tactile-audio-enabled* t)
(defvar *tactile-lock* (mezzano.supervisor:make-mutex "Music tactile cues"))
(defvar *tactile-sink* nil)
(defvar *tactile-switch-sink* nil)
(defvar *tactile-velvet-pool* nil) ; 4x round-robin Velvet Haptic stereo float32 buffers
(defvar *tactile-bayonet-buf* nil) ; Matte double-detent Bayonet switch cue
(defvar *tactile-rr-idx* 0)
(defvar *tactile-last-tick-time* 0)
(defvar *tactile-master-vol* 1.0f0)

(defun tactile-lcg (state)
  (let ((next (logand (+ (* state 1103515245) 12345) #x7FFFFFFF)))
    (values next (- (/ (float (logand (ash next -8) #xFFFF) 0.0d0) 32768.0d0) 1.0d0))))

(defun tactile-biquad (samples sr kind fc q)
  "Offline biquad filter used once during startup cue baking (zero runtime cost)."
  (let* ((n (length samples))
         (out (make-array n :element-type 'double-float :initial-element 0.0d0))
         (w0 (/ (* 2.0d0 pi fc) (float sr 0.0d0)))
         (cw (cos w0))
         (sw (sin w0))
         (alpha (/ sw (* 2.0d0 q)))
         (b0 0.0d0) (b1 0.0d0) (b2 0.0d0)
         (a0 (+ 1.0d0 alpha))
         (a1 (* -2.0d0 cw))
         (a2 (- 1.0d0 alpha)))
    (ecase kind
      (:lp
       (setf b0 (* 0.5d0 (- 1.0d0 cw))
             b1 (- 1.0d0 cw)
             b2 b0))
      (:hp
       (setf b0 (* 0.5d0 (+ 1.0d0 cw))
             b1 (- (+ 1.0d0 cw))
             b2 b0))
      (:bp
       (setf b0 (* q alpha)
             b1 0.0d0
             b2 (- b0))))
    (setf b0 (/ b0 a0) b1 (/ b1 a0) b2 (/ b2 a0)
          a1 (/ a1 a0) a2 (/ a2 a0))
    (let ((x1 0.0d0) (x2 0.0d0) (y1 0.0d0) (y2 0.0d0))
      (dotimes (i n out)
        (let* ((x0 (aref samples i))
               (y0 (+ (* b0 x0) (* b1 x1) (* b2 x2) (- (* a1 y1)) (- (* a2 y2)))))
          (setf (aref out i) y0
                x2 x1 x1 x0
                y2 y1 y1 y0))))))

(defun tactile-normalize-mono (samples peak-target)
  (let ((mx 1.0d-9)
        (n (length samples)))
    (dotimes (i n)
      (let ((a (abs (aref samples i))))
        (when (> a mx) (setf mx a))))
    (let ((sc (/ (float peak-target 0.0d0) mx))
          (out (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (dotimes (i n out)
        (let ((v (* (aref samples i) sc)))
          ;; Tiny 0.5ms edge taper guarantees zero click on monophonic choke!
          (when (< i 22)
            (setf v (* v (/ (float i 0.0d0) 22.0d0))))
          (when (> i (- n 24))
            (setf v (* v (/ (float (- n 1 i) 0.0d0) 23.0d0))))
          (setf (aref out i) v))))))

(defun mono-double-to-stereo-f32 (mono)
  (let* ((n (length mono))
         (st (make-array (* n 2) :element-type 'single-float :initial-element 0.0f0)))
    (dotimes (i n st)
      (let ((v (float (aref mono i) 0.0f0))
            (off (ash i 1)))
        (setf (aref st off) v
              (aref st (1+ off)) v)))))

(defun bake-velvet-haptic (seed)
  "Bake one 14ms Velvet Haptic Ricker single-impulse thump at 44.1 kHz (mathematically zero pitch)."
  (let* ((sr 44100)
         (n (truncate (* sr 14) 1000))
         (raw (make-array n :element-type 'double-float :initial-element 0.0d0))
         (rng (+ 101 (* seed 7919)))
         (jitter 0.0d0))
    (multiple-value-setq (rng jitter) (tactile-lcg rng))
    (dotimes (i n)
      (let* ((tt (/ (float i 0.0d0) (float sr 0.0d0)))
             (u (/ (- tt 0.0022d0) 0.00085d0))
             (ricker (* (- 1.0d0 (* u u)) (exp (* -0.5d0 u u))))
             (nz 0.0d0))
        (multiple-value-setq (rng nz) (tactile-lcg rng))
        (setf (aref raw i) (+ ricker (* nz (exp (/ (- tt) 0.0010d0)) 0.14d0)))))
    (let* ((hp (tactile-biquad raw sr :hp 85.0d0 0.70d0))
           (lp (tactile-biquad hp sr :lp (+ 920.0d0 (* jitter 80.0d0)) 0.65d0)))
      (mono-double-to-stereo-f32 (tactile-normalize-mono lp 0.24d0)))))

(defun bake-knurled-dial-mono (seed)
  (let* ((sr 44100)
         (n (truncate (* sr 11) 1000))
         (raw-hi (make-array n :element-type 'double-float :initial-element 0.0d0))
         (raw-lo (make-array n :element-type 'double-float :initial-element 0.0d0))
         (rng (+ 313 (* seed 3571)))
         (jitter 0.0d0))
    (multiple-value-setq (rng jitter) (tactile-lcg rng))
    (dotimes (i n)
      (let* ((tt (/ (float i 0.0d0) (float sr 0.0d0)))
             (u (/ (- tt 0.0016d0) 0.00095d0))
             (nz 0.0d0))
        (multiple-value-setq (rng nz) (tactile-lcg rng))
        (setf (aref raw-hi i) (* nz (exp (/ (- tt) 0.00075d0)))
              (aref raw-lo i) (* (- u) (exp (* -0.5d0 u u))))))
    (let* ((hi (tactile-biquad raw-hi sr :bp (+ 2400.0d0 (* jitter 200.0d0)) 0.65d0))
           (lo (tactile-biquad (tactile-biquad raw-lo sr :hp 90.0d0 0.70d0) sr :lp 780.0d0 0.707d0))
           (sum (make-array n :element-type 'double-float :initial-element 0.0d0)))
      (dotimes (i n)
        (setf (aref sum i) (+ (* 0.42d0 (aref hi i)) (* 0.78d0 (aref lo i)))))
      (tactile-normalize-mono sum 0.50d0))))

(defun bake-matte-detent-mono (seed)
  (let* ((sr 44100)
         (n (truncate (* sr 14) 1000))
         (raw (make-array n :element-type 'double-float :initial-element 0.0d0))
         (rng (+ 521 (* seed 6199)))
         (jitter 0.0d0))
    (multiple-value-setq (rng jitter) (tactile-lcg rng))
    (dotimes (i n)
      (let* ((tt (/ (float i 0.0d0) (float sr 0.0d0)))
             (thump (* (/ tt 0.0014d0) (exp (/ (- tt) 0.0014d0))))
             (nz 0.0d0))
        (multiple-value-setq (rng nz) (tactile-lcg rng))
        (setf (aref raw i) (+ (* 0.75d0 thump) (* 0.35d0 nz (exp (/ (- tt) 0.0011d0)))))))
    (let* ((hp (tactile-biquad raw sr :hp 110.0d0 0.70d0))
           (lp (tactile-biquad hp sr :lp (+ 1350.0d0 (* jitter 120.0d0)) 0.65d0)))
      (tactile-normalize-mono lp 0.48d0))))

(defun bake-bayonet-switch ()
  "Bake 36ms atonal matte double-detent Bayonet switch cue at 44.1 kHz (zero musical notes)."
  (let* ((sr 44100)
         (n (truncate (* sr 36) 1000))
         (s1 (bake-knurled-dial-mono 11))
         (s2 (bake-matte-detent-mono 22))
         (off (truncate (* sr 10) 1000))
         (out (make-array n :element-type 'double-float :initial-element 0.0d0)))
    (dotimes (i (min n (length s1)))
      (incf (aref out i) (* 0.48d0 (aref s1 i))))
    (dotimes (i (length s2))
      (when (< (+ off i) n)
        (incf (aref out (+ off i)) (* 0.92d0 (aref s2 i)))))
    (mono-double-to-stereo-f32 (tactile-normalize-mono out 0.28d0))))

(defun ensure-tactile-audio ()
  (unless (and *tactile-velvet-pool* *tactile-bayonet-buf*)
    (let ((pool (make-array 4)))
      (dotimes (k 4)
        (setf (aref pool k) (bake-velvet-haptic (+ 10 k))))
      (setf *tactile-velvet-pool* pool
            *tactile-bayonet-buf* (bake-bayonet-switch))))
  (when mezzano.driver.sound::*cards*
    (unless (and *tactile-sink*
                 (eql (sound:sink-format *tactile-sink*) :pcm-single-float))
      (setf *tactile-sink*
            (sound:make-sound-output-sink :format :pcm-single-float
                                          :sample-rate 44100
                                          :buffer-duration 0.06)))
    (unless (and *tactile-switch-sink*
                 (eql (sound:sink-format *tactile-switch-sink*) :pcm-single-float))
      (setf *tactile-switch-sink*
            (sound:make-sound-output-sink :format :pcm-single-float
                                          :sample-rate 44100
                                          :buffer-duration 0.08)))))

(defun update-tactile-volume (vol)
  (let ((v (max 0.0f0 (min 1.0f0 (float vol 0.0f0)))))
    (mezzano.supervisor:with-mutex (*tactile-lock*)
      (setf *tactile-master-vol* v)
      (when *tactile-sink*
        (setf (sound:sink-volume *tactile-sink*) v))
      (when *tactile-switch-sink*
        (setf (sound:sink-volume *tactile-switch-sink*) v)))))

(defun trigger-tactile-tick (&optional (speed-slots 0.0f0))
  "Play one monophonically-choked 4xRR Velvet Haptic scroll tick (NO LPF, 0 B consed, non-blocking)."
  (when (and *tactile-audio-enabled*
             (plusp *tactile-master-vol*)
             mezzano.driver.sound::*cards*)
    (ignore-errors
      (mezzano.supervisor:with-mutex (*tactile-lock*)
        (ensure-tactile-audio)
        (when *tactile-sink*
          ;; Minimum 22ms spacing keeps rapid flicks buttery without chatter.
          (let* ((now (get-internal-run-time))
                 (min-gap #.(truncate (* 22 internal-time-units-per-second) 1000)))
            (when (>= (- now *tactile-last-tick-time*) min-gap)
              (setf *tactile-last-tick-time* now)
              ;; Gentle speed-based level ducking ONLY (NO LPF!).
              (let* ((spd (max 0.0f0 (min 1.0f0 (/ (abs (float speed-slots 0.0f0)) 28.0f0))))
                     (gain (* *tactile-master-vol* (- 1.0f0 (* spd 0.28f0))))
                     (idx (logand *tactile-rr-idx* 3))
                     (buf (aref *tactile-velvet-pool* idx)))
                (setf *tactile-rr-idx* (logand (1+ idx) 3)
                      (sound:sink-volume *tactile-sink*) gain)
                (sound:flush-sink *tactile-sink*)
                (sound:output-sound buf *tactile-sink* :wait-p nil)))))))))

(defun trigger-tactile-switch ()
  "Play the atonal matte double-detent Bayonet switch cue (0 B consed, non-blocking)."
  (when (and *tactile-audio-enabled*
             (plusp *tactile-master-vol*)
             mezzano.driver.sound::*cards*)
    (ignore-errors
      (mezzano.supervisor:with-mutex (*tactile-lock*)
        (ensure-tactile-audio)
        (when *tactile-switch-sink*
          (setf (sound:sink-volume *tactile-switch-sink*) *tactile-master-vol*)
          (sound:flush-sink *tactile-switch-sink*)
          (sound:output-sound *tactile-bayonet-buf* *tactile-switch-sink* :wait-p nil))))))

(defpackage #:mezzano.music
  (:use #:cl)
  (:local-nicknames (#:mixed #:org.shirakumo.fraf.mixed)
                    (#:harmony #:org.shirakumo.fraf.harmony)
                    (#:audio #:org.shirakumo.fraf.mixed.mezzano))
  (:export #:music #:play-file #:stop #:pause #:resume #:tracker-source #:mp3-source))

(in-package #:mezzano.music)

(defclass tracker-source (mixed:source)
  ((context :initform nil :accessor context)
   (frames :reader mixed:frame-count)
   (exhausted :initform nil :accessor exhausted)))

(defun check-xmp (result operation)
  (when (minusp result)
    (error "libxmp failed to ~A (code ~D)." operation result))
  result)

(defun load-tracker (context file)
  ;; Mezzano pathnames don't live in the WASI filesystem.
  (with-open-file (stream file :element-type '(unsigned-byte 8))
    (let* ((size (file-length stream))
           (bytes (make-array size :element-type '(unsigned-byte 8))))
      (unless (= size (read-sequence bytes stream)) (error "Short read from ~A" file))
      (cffi:with-pointer-to-vector-data (data bytes)
        (check-xmp (cffi:foreign-funcall "xmp_load_module_from_memory"
                                         :pointer context :pointer data :long size :int)
                   (format nil "load ~A" file))))))

(defmethod initialize-instance :after ((source tracker-source) &key file)
  (let* ((pack (mixed:pack source))
         (rate (mixed:samplerate pack))
         (ctx (cffi:foreign-funcall "xmp_create_context" :pointer))
         (loaded nil))
    (when (cffi:null-pointer-p ctx) (error "Cannot allocate libxmp context."))
    (unwind-protect
         (progn
           (load-tracker ctx file)
           (setf loaded t
                 (mixed:channels pack) 2
                 (mixed:encoding pack) :int16
                 (slot-value source 'frames)
                 (round (* rate (cffi:foreign-funcall "module_duration_ms" :pointer ctx :int)) 1000))
           (check-xmp (cffi:foreign-funcall "xmp_start_player" :pointer ctx :int rate :int 0 :int)
                      "start playback")
           (setf (context source) ctx))
      (unless (context source)
        (when loaded (cffi:foreign-funcall "xmp_release_module" :pointer ctx :void))
        (cffi:foreign-funcall "xmp_free_context" :pointer ctx :void)))))

(defmethod mixed:free ((source tracker-source))
  (let ((ctx (context source)))
    (when ctx
      (cffi:foreign-funcall "xmp_end_player" :pointer ctx :void)
      (cffi:foreign-funcall "xmp_release_module" :pointer ctx :void)
      (cffi:foreign-funcall "xmp_free_context" :pointer ctx :void)
      (setf (context source) nil))))

(defmethod mixed:seek-to-frame ((source tracker-source) frame)
  (let ((ctx (context source)))
    (check-xmp (cffi:foreign-funcall "xmp_seek_time" :pointer ctx
                                     :int (round (* frame 1000) (mixed:samplerate source)) :int)
               "seek")
    ;; Discard the partial libxmp frame left from the previous position.
    (cffi:foreign-funcall "xmp_play_buffer" :pointer ctx :pointer (cffi:null-pointer)
                          :int 0 :int 1 :int)
    (mixed:clear (mixed:pack source))
    (setf (exhausted source) nil)))

(defmethod mixed:mix ((source tracker-source))
  (let ((pack (mixed:pack source)))
    (cond ((exhausted source)
           (when (zerop (mixed:available-read pack))
             (setf (mixed:done-p source) t)))
          (t
           ;; libxmp and libmixed see the same linear memory. Commit directly,
           ;; without copying a stale Lisp mirror over the decoded samples.
           (multiple-value-bind (start size) (mixed:request-write pack #xffffffff)
             (when (plusp size)
               (let ((result (cffi:foreign-funcall "xmp_play_buffer"
                                                   :pointer (context source)
                                                   :pointer (mixed:data-ptr (mixed:data pack) start)
                                                   :int size :int 1 :int)))
                 (cond ((= -1 result)
                        (mixed:finish-write pack 0)
                        (setf (exhausted source) t))
                       (t
                        (check-xmp result "decode")
                        (mixed:finish-write pack size)
                        (incf (mixed:frame-position source) (truncate size 4)))))))))))

(defmacro define-tracker-format (extension)
  `(defmethod harmony:make-source-for-path-type (file (type (eql ,extension)) &rest args)
     (apply #'make-instance 'tracker-source :file file args)))

(define-tracker-format :mod)
(define-tracker-format :xm)
(define-tracker-format :s3m)
(define-tracker-format :it)

(defclass mp3-source (mixed:source)
  ((context :initform nil :accessor context)
   (frames :reader mixed:frame-count)
   (exhausted :initform nil :accessor exhausted)))

(defvar *mp3-read-chunk-lock* (mezzano.supervisor:make-mutex "MP3 read chunk"))
(defvar *mp3-read-chunk* nil)

(defun acquire-mp3-read-chunk ()
  (or (mezzano.supervisor:with-mutex (*mp3-read-chunk-lock*)
        (let ((c *mp3-read-chunk*))
          (setf *mp3-read-chunk* nil)
          c))
      (make-array 65536 :element-type '(unsigned-byte 8))))

(defun release-mp3-read-chunk (chunk)
  (when (and chunk (= (length chunk) 65536))
    (mezzano.supervisor:with-mutex (*mp3-read-chunk-lock*)
      (unless *mp3-read-chunk*
        (setf *mp3-read-chunk* chunk)))))

(defun load-mp3 (file)
  ;; Stream into WASM memory so we don't hold a full Lisp copy alongside libmad's buffer.
  (with-open-file (stream file :element-type '(unsigned-byte 8))
    (let* ((size (file-length stream))
           (ptr (cffi:foreign-funcall "mp3_alloc" :unsigned-long size :pointer)))
      (when (cffi:null-pointer-p ptr)
        (error "Out of WASM memory loading ~A." file))
      (let ((owned nil)
            (chunk (acquire-mp3-read-chunk)))
        (unwind-protect
             (let ((base (cffi:pointer-address ptr))
                   (offset 0))
               (loop while (< offset size) do
                 (let* ((want (min (length chunk) (- size offset)))
                        (got (read-sequence chunk stream :end want)))
                   (when (zerop got)
                     (error "Short read from ~A" file))
                   (cffi-sys::with-reactor
                     (replace (wasm2cl:wasm-context-memory (cffi-sys::reactor))
                              chunk :start1 (+ base offset) :end1 (+ base offset got) :end2 got))
                   (incf offset got)))
               (let ((ctx (cffi:foreign-funcall "mp3_open_owned"
                                                :pointer ptr :unsigned-long size :pointer)))
                 (setf owned t) ; mp3_open_owned takes ownership and frees ptr on failure
                 (when (cffi:null-pointer-p ctx)
                   (error "libmad failed to load ~A." file))
                 ctx))
          (release-mp3-read-chunk chunk)
          (unless owned
            (cffi:foreign-free ptr)))))))

(defmethod initialize-instance :after ((source mp3-source) &key file)
  (let* ((pack (mixed:pack source))
         (ctx (load-mp3 file)))
    (setf (mixed:samplerate pack) (cffi:foreign-funcall "mp3_sample_rate" :pointer ctx :unsigned-int)
          (mixed:channels pack) 2
          (mixed:encoding pack) :int16
          (slot-value source 'frames) (cffi:foreign-funcall "mp3_frame_count" :pointer ctx :unsigned-int)
          (context source) ctx)))

(defmethod mixed:free ((source mp3-source))
  (let ((ctx (context source)))
    (when ctx
      (cffi:foreign-funcall "mp3_close" :pointer ctx :void)
      (setf (context source) nil))))

(defmethod mixed:seek-to-frame ((source mp3-source) frame)
  (let ((result (cffi:foreign-funcall "mp3_seek_frame" :pointer (context source)
                                      :unsigned-int (max 0 (round frame)) :int)))
    (when (minusp result)
      (error "libmad failed to seek (code ~D)." result))
    (mixed:clear (mixed:pack source))
    (setf (exhausted source) nil)))

(defmethod mixed:mix ((source mp3-source))
  (let ((pack (mixed:pack source)))
    (cond ((exhausted source)
           (when (zerop (mixed:available-read pack))
             (setf (mixed:done-p source) t)))
          (t
           ;; libmad and libmixed share the same linear memory.
           (multiple-value-bind (start size) (mixed:request-write pack #xffffffff)
             (when (plusp size)
               (let ((result (cffi:foreign-funcall "mp3_decode"
                                                   :pointer (context source)
                                                   :pointer (mixed:data-ptr (mixed:data pack) start)
                                                   :int size :int)))
                 (cond ((= -1 result)
                        (mixed:finish-write pack 0)
                        (setf (exhausted source) t))
                       ((minusp result)
                        (mixed:finish-write pack 0)
                        (error "libmad failed to decode (code ~D)." result))
                       (t
                        (mixed:finish-write pack result)
                        (incf (mixed:frame-position source) (truncate result 4)))))))))))

(defmethod harmony:make-source-for-path-type (file (type (eql :mp3)) &rest args)
  (apply #'make-instance 'mp3-source :file file args))

;;;; Stereo frequency-band analyser for the Music player seismograph & liquid wave.
;;;; Consumes borrowed interleaved s16le PCM chunks with zero allocation on the
;;;; mixer thread, then lazily runs a 1024-pt FFT on the UI thread with calibrated
;;;; RMS perceptual scaling plus low-frequency bass/mid onset flux extraction.
(defpackage #:mezzano.music.spectrum
  (:use #:cl)
  (:export #:make-spectrum-analyzer
           #:push-pcm
           #:snapshot-ring
           #:compute-snapshot
           #:analyze-pcm
           #:reset-spectrum
           #:decay-spectrum
           #:copy-spectrum
           #:copy-raw-bands
           #:copy-linear-bands
           #:spectrum-level
           #:spectrum-peak
           #:+bar-count+
           #:+bands-per-channel+))

(in-package #:mezzano.music.spectrum)

(defconstant +bar-count+ 48)
(defconstant +bands-per-channel+ 24)
(defconstant +fft-size+ 1024)
(defconstant +half-fft+ 512)

(defstruct (spectrum-analyzer (:constructor %make-spectrum-analyzer))
  (levels (make-array +bar-count+ :element-type 'single-float :initial-element 0.0f0))
  (peaks (make-array +bar-count+ :element-type 'single-float :initial-element 0.0f0))
  ;; Continuous 1024-sample stereo ring buffers written on the real-time mixer thread.
  (ring-l (make-array +fft-size+ :element-type 'single-float :initial-element 0.0f0))
  (ring-r (make-array +fft-size+ :element-type 'single-float :initial-element 0.0f0))
  (ring-pos 0 :type fixnum)
  (pcm-seq 0 :type fixnum)
  ;; UI-thread snapshot & FFT workspace (never touched by mixer thread).
  (work-l (make-array +fft-size+ :element-type 'single-float :initial-element 0.0f0))
  (work-r (make-array +fft-size+ :element-type 'single-float :initial-element 0.0f0))
  (work-pos 0 :type fixnum)
  (last-fft-seq -1 :type fixnum)
  (re (make-array +fft-size+ :element-type 'single-float :initial-element 0.0f0))
  (im (make-array +fft-size+ :element-type 'single-float :initial-element 0.0f0))
  (window (make-array +fft-size+ :element-type 'single-float :initial-element 0.0f0))
  (cos-table (make-array +half-fft+ :element-type 'single-float :initial-element 1.0f0))
  (sin-table (make-array +half-fft+ :element-type 'single-float :initial-element 0.0f0))
  (bitrev (make-array +fft-size+ :element-type 'fixnum :initial-element 0))
  (bin-lo (make-array +bands-per-channel+ :element-type 'fixnum :initial-element 1))
  (bin-hi (make-array +bands-per-channel+ :element-type 'fixnum :initial-element 2))
  (bin-center (make-array +bands-per-channel+ :element-type 'single-float :initial-element 1.0f0))
  (band-gain (make-array +bands-per-channel+ :element-type 'single-float :initial-element 1.0f0))
  (acc-l (make-array +bands-per-channel+ :element-type 'single-float :initial-element 0.0f0))
  (acc-r (make-array +bands-per-channel+ :element-type 'single-float :initial-element 0.0f0))
  (pulse 0.0f0 :type single-float)
  ;; Low-frequency (45..180 Hz) & mid (250..1800 Hz) envelopes and onset flux for liquid physics.
  (bass-env 0.0f0 :type single-float)
  (bass-avg 0.0f0 :type single-float)
  (bass-flux 0.0f0 :type single-float)
  (mid-avg 0.0f0 :type single-float)
  (mid-flux 0.0f0 :type single-float))

(defun bit-reverse-10 (x)
  (let ((r 0))
    (dotimes (i 10 r)
      (setf r (logior (ash r 1) (logand x 1))
            x (ash x -1)))))

(defun make-spectrum-analyzer ()
  (let ((an (%make-spectrum-analyzer)))
    (let ((window (spectrum-analyzer-window an))
          (cos-table (spectrum-analyzer-cos-table an))
          (sin-table (spectrum-analyzer-sin-table an))
          (bitrev (spectrum-analyzer-bitrev an))
          (lo (spectrum-analyzer-bin-lo an))
          (hi (spectrum-analyzer-bin-hi an))
          (center (spectrum-analyzer-bin-center an))
          (gain (spectrum-analyzer-band-gain an))
          ;; Musical logarithmic band edges from 45 Hz to 12 kHz at 44.1 kHz
          ;; (43.07 Hz per bin for 1024-pt FFT -> clean sub-bass & zero dead MP3 top bar!).
          (f-min 45.0d0)
          (f-max 12000.0d0)
          (bin-hz (/ 44100.0d0 +fft-size+)))
      (dotimes (i +fft-size+)
        (setf (aref bitrev i) (bit-reverse-10 i)
              (aref window i)
              (float (* 0.5d0 (- 1.0d0 (cos (* 2.0d0 pi i (/ 1.0d0 (1- +fft-size+))))))
                     0.0f0)))
      (dotimes (i +half-fft+)
        (let ((angle (/ (* 2.0d0 pi i) +fft-size+)))
          (setf (aref cos-table i) (float (cos angle) 0.0f0)
                (aref sin-table i) (float (sin angle) 0.0f0))))
      (let ((ratio (/ f-max f-min)))
        (dotimes (b +bands-per-channel+)
          (let* ((t0 (/ (float b 0.0d0) +bands-per-channel+))
                 (t1 (/ (float (1+ b) 0.0d0) +bands-per-channel+))
                 (tc (* 0.5d0 (+ t0 t1)))
                 (f0 (* f-min (expt ratio t0)))
                 (f1 (* f-min (expt ratio t1)))
                 (fc (* f-min (expt ratio tc)))
                 (b0 (max 1 (min (- +half-fft+ 2) (floor (/ f0 bin-hz)))))
                 (b1 (max (1+ b0) (min (1- +half-fft+) (ceiling (/ f1 bin-hz)))))
                 (bc (max 1.0d0 (min (float (- +half-fft+ 2) 0.0d0) (/ fc bin-hz))))
                 ;; Perceptual pink-noise tilt (~f^0.42 on pure RMS) balances sub-bass,
                 ;; vocals, snares, and hi-hats evenly across all 24 bars.
                 (tilt (expt (/ fc 220.0d0) 0.42d0)))
            (setf (aref lo b) b0
                  (aref hi b) b1
                  (aref center b) (float bc 0.0f0)
                  (aref gain b) (float (max 0.68d0 (min 4.20d0 tilt)) 0.0f0)))))
      an)))

(defun fft-1024 (re im cos-table sin-table bitrev)
  (declare (type (simple-array single-float (1024)) re im)
           (type (simple-array single-float (512)) cos-table sin-table)
           (type (simple-array fixnum (1024)) bitrev)
           (optimize (speed 3) (safety 0) (debug 0)))
  (dotimes (i +fft-size+)
    (let ((j (aref bitrev i)))
      (declare (type fixnum j))
      (when (< i j)
        (rotatef (aref re i) (aref re j))
        (rotatef (aref im i) (aref im j)))))
  (let ((len 2))
    (declare (type fixnum len))
    (loop while (<= len +fft-size+) do
      (let* ((half (ash len -1))
             (step (the fixnum (truncate +fft-size+ len)))
             (start 0))
        (declare (type fixnum half step start))
        (loop while (< start +fft-size+) do
          (let ((k 0))
            (declare (type fixnum k))
            (loop while (< k half) do
              (let* ((twiddle (the fixnum (* k step)))
                     (wr (aref cos-table twiddle))
                     (wi (- (aref sin-table twiddle)))
                     (a (the fixnum (+ start k)))
                     (b (the fixnum (+ a half)))
                     (xr (aref re b))
                     (xi (aref im b))
                     (tr (- (* xr wr) (* xi wi)))
                     (ti (+ (* xr wi) (* xi wr)))
                     (ar (aref re a))
                     (ai (aref im a)))
                (declare (type fixnum twiddle a b)
                         (type single-float wr wi xr xi tr ti ar ai))
                (setf (aref re b) (- ar tr)
                      (aref im b) (- ai ti)
                      (aref re a) (+ ar tr)
                      (aref im a) (+ ai ti))
                (incf k)))
            (incf start len)))
        (setf len (ash len 1))))))

(declaim (inline bin-mag2 fast-20log10f fast-log1p40-norm))

(defun bin-mag2 (re im bin)
  (declare (type (simple-array single-float (1024)) re im)
           (type fixnum bin)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((r (aref re bin))
        (i (aref im bin)))
    (declare (type single-float r i))
    (+ (* r r) (* i i))))

(defun fast-log1p40-norm (m)
  "Zero-cons Böck & Widmer log-compressed magnitude: log2(1 + 40*m) / log2(41).
Maps m=0 -> 0.0f0, m=1.0 -> 1.0f0 with smooth dynamic range from -40 dB solo piano
up to 0 dBFS full-scale hits without dB-floor flux inversion."
  (declare (type single-float m)
           (optimize (speed 3) (safety 0) (debug 0)))
  (if (<= m 0.0f0)
      0.0f0
      (let ((x (+ 1.0f0 (* 40.0f0 m))))
        (declare (type single-float x))
        #+mezzano
        (let* ((bits (the fixnum (mezzano.internals::%single-float-as-integer x)))
               (exp (the fixnum (- (the fixnum (logand (ash bits -23) #xFF)) 127)))
               (mant-bits (the fixnum (logand bits #x7FFFFF)))
               (frac (* (float mant-bits 0.0f0) #.(/ 1.0f0 8388608.0f0)))
               (log2-x (+ (float exp 0.0f0) (* frac (- 1.33985f0 (* 0.33985f0 frac))))))
          (declare (type fixnum bits exp mant-bits)
                   (type single-float frac log2-x))
          (* log2-x #.(float (/ 1.0d0 (log 41.0d0 2.0d0)) 0.0f0)))
        #-mezzano
        (* (float (log x 2.0f0) 0.0f0) #.(float (/ 1.0d0 (log 41.0d0 2.0d0)) 0.0f0)))))

(defun fast-20log10f (x)
  "Zero-cons single-float 20*log10(x) approximation accurate to ~0.05 dB."
  (declare (type single-float x)
           (optimize (speed 3) (safety 0) (debug 0)))
  (if (<= x 1.0f-5)
      -100.0f0
      #+mezzano
      (let* ((bits (the fixnum (mezzano.internals::%single-float-as-integer x)))
             (exp (the fixnum (- (the fixnum (logand (ash bits -23) #xFF)) 127)))
             (mant-bits (the fixnum (logand bits #x7FFFFF)))
             (frac (* (float mant-bits 0.0f0) #.(/ 1.0f0 8388608.0f0)))
             ;; Quadratic fit for log2(1 + frac) on [0, 1] exact at 0, 0.5, 1.
             (log2-x (+ (float exp 0.0f0) (* frac (- 1.33985f0 (* 0.33985f0 frac))))))
        (declare (type fixnum bits exp mant-bits)
                 (type single-float frac log2-x))
        (* 6.0206f0 log2-x))
      #-mezzano
      (* 20.0f0 (float (log x 10.0f0) 0.0f0))))

(defun analyze-ring-channel (an ring ring-pos acc)
  "Compute 24 log-spaced pure-RMS band magnitudes from continuous 1024-sample RING ending at RING-POS."
  (declare (type (simple-array single-float (1024)) ring)
           (type (simple-array single-float (24)) acc)
           (type fixnum ring-pos)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((re (spectrum-analyzer-re an))
        (im (spectrum-analyzer-im an))
        (window (spectrum-analyzer-window an)))
    (declare (type (simple-array single-float (1024)) re im window))
    (dotimes (i +fft-size+)
      (let ((idx (logand (+ ring-pos i) #.(1- +fft-size+))))
        (declare (type fixnum idx))
        (setf (aref re i) (* (aref ring idx) (aref window i))
              (aref im i) 0.0f0)))
    (fft-1024 re im
              (spectrum-analyzer-cos-table an)
              (spectrum-analyzer-sin-table an)
              (spectrum-analyzer-bitrev an))
    (let ((lo (spectrum-analyzer-bin-lo an))
          (hi (spectrum-analyzer-bin-hi an))
          (center (spectrum-analyzer-bin-center an)))
      (declare (type (simple-array fixnum (24)) lo hi)
               (type (simple-array single-float (24)) center))
      (dotimes (b +bands-per-channel+)
        (let* ((b0 (aref lo b))
               (b1 (aref hi b))
               (span (- b1 b0))
               (val 0.0f0))
          (declare (type fixnum b0 b1 span)
                   (type single-float val))
          (if (<= span 1)
              (let* ((cf (aref center b))
                     (i0 (max 1 (min (- +half-fft+ 2) (the fixnum (truncate cf)))))
                     (frac (max 0.0f0 (min 1.0f0 (- cf (float i0 0.0f0)))))
                     (m0 (sqrt (bin-mag2 re im i0)))
                     (m1 (sqrt (bin-mag2 re im (1+ i0)))))
                (declare (type fixnum i0)
                         (type single-float cf frac m0 m1))
                (setf val (+ (* m0 (- 1.0f0 frac)) (* m1 frac))))
              (let ((sum-sq 0.0f0)
                    (bend (min +half-fft+ b1)))
                (declare (type fixnum bend)
                         (type single-float sum-sq))
                (loop for bin fixnum from b0 below bend
                      do (incf sum-sq (bin-mag2 re im bin)))
                ;; Pure RMS across the band: accurate perceptual power without treble peak inflation.
                (setf val (sqrt (/ sum-sq (float (max 1 span) 0.0f0))))))
          (setf (aref acc b) val))))))

(defun push-pcm (an data start size)
  "Zero-cons real-time audio-thread hook: copy stereo s16le PCM into the 1024-sample ring only."
  (declare (type (simple-array (unsigned-byte 8) (*)) data)
           (type fixnum start size)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((frames (ash size -2)))
    (declare (type fixnum frames))
    (when (and an (plusp frames))
      (let* ((ring-l (spectrum-analyzer-ring-l an))
             (ring-r (spectrum-analyzer-ring-r an))
             (pos (spectrum-analyzer-ring-pos an))
             (skip (if (> frames +fft-size+) (- frames +fft-size+) 0))
             (count (- frames skip))
             (scale #.(/ 1.0f0 32768.0f0)))
        (declare (type (simple-array single-float (1024)) ring-l ring-r)
                 (type fixnum pos skip count)
                 (type single-float scale))
        (dotimes (i count)
          (declare (type fixnum i))
          (let* ((p (+ start (the fixnum (ash (+ skip i) 2))))
                 (vl #+mezzano (mezzano.internals::%%object-ref-signed-byte-16-unscaled data p)
                     #-mezzano (let ((u (logior (aref data p) (the fixnum (ash (aref data (1+ p)) 8)))))
                                 (if (>= u 32768) (- u 65536) u)))
                 (vr #+mezzano (mezzano.internals::%%object-ref-signed-byte-16-unscaled data (+ p 2))
                     #-mezzano (let ((u (logior (aref data (+ p 2)) (the fixnum (ash (aref data (+ p 3)) 8)))))
                                 (if (>= u 32768) (- u 65536) u))))
            (declare (type fixnum p vl vr))
            (setf (aref ring-l pos) (* (float vl 0.0f0) scale)
                  (aref ring-r pos) (* (float vr 0.0f0) scale)
                  pos (logand (1+ pos) #.(1- +fft-size+)))))
        (setf (spectrum-analyzer-ring-pos an) pos
              (spectrum-analyzer-pcm-seq an) (logand (1+ (spectrum-analyzer-pcm-seq an)) #x3FFFFFFF)))))
  nil)

(defun snapshot-ring (an)
  "Copy live ring into UI work buffers (call under *spectrum-lock*). Returns T if new PCM arrived."
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (when (and an (/= (spectrum-analyzer-pcm-seq an) (spectrum-analyzer-last-fft-seq an)))
    (replace (the (simple-array single-float (1024)) (spectrum-analyzer-work-l an))
             (the (simple-array single-float (1024)) (spectrum-analyzer-ring-l an)))
    (replace (the (simple-array single-float (1024)) (spectrum-analyzer-work-r an))
             (the (simple-array single-float (1024)) (spectrum-analyzer-ring-r an)))
    (setf (spectrum-analyzer-work-pos an) (spectrum-analyzer-ring-pos an)
          (spectrum-analyzer-last-fft-seq an) (spectrum-analyzer-pcm-seq an))
    t))

(defun compute-snapshot (an)
  "Run zero-cons single-float 1024-pt stereo FFT on the UI snapshot buffer (no lock required!)."
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (when an
    (let* ((bands +bands-per-channel+)
           (work-l (spectrum-analyzer-work-l an))
           (work-r (spectrum-analyzer-work-r an))
           (pos (spectrum-analyzer-work-pos an))
           (acc-l (spectrum-analyzer-acc-l an))
           (acc-r (spectrum-analyzer-acc-r an))
           (gains (spectrum-analyzer-band-gain an))
           (levels (spectrum-analyzer-levels an))
           (peaks (spectrum-analyzer-peaks an))
           ;; Reference magnitude for 1024-pt Hann FFT (full-scale sine = 256.0).
           ;; -34 dB..0 dB dynamic window with gentle musical expansion gives lively
           ;; headroom across quiet passages, grooves, and loud transients.
           (inv-ref #.(/ 1.0f0 155.0f0))
           (inv-db #.(/ 1.0f0 34.0f0))
           (inv-bars #.(/ 1.0f0 +bar-count+)))
      (declare (type (simple-array single-float (1024)) work-l work-r)
               (type (simple-array single-float (24)) acc-l acc-r gains)
               (type (simple-array single-float (48)) levels peaks)
               (type fixnum bands pos)
               (type single-float inv-ref inv-db inv-bars))
      (analyze-ring-channel an work-l pos acc-l)
      (analyze-ring-channel an work-r pos acc-r)
      (flet ((update-bar (index raw gain)
               (declare (type fixnum index)
                        (type single-float raw gain))
               (let* ((norm (* raw inv-ref gain))
                      (db (fast-20log10f norm))
                      (lin (max 0.0f0 (min 1.0f0 (* (+ db 34.0f0) inv-db))))
                      ;; Gentle musical knee: keeps floor low and lets real hits jump out!
                      (target (* lin (+ 0.30f0 (* 0.70f0 lin))))
                      (current (aref levels index))
                      (next (if (> target current)
                                (+ current (* (- target current) 0.72f0))
                                (+ current (* (- target current) 0.24f0))))
                      (peak (aref peaks index)))
                 (declare (type single-float norm db lin target current next peak))
                 (setf (aref levels index) next)
                 (setf (aref peaks index)
                       (if (> next peak)
                           next
                           (max 0.0f0 (- peak 0.025f0)))))))
        (dotimes (b bands)
          (declare (type fixnum b))
          (let ((g (aref gains b)))
            (declare (type single-float g))
            (update-bar b (aref acc-l b) g)
            (update-bar (+ bands b) (aref acc-r b) g))))
      ;; Compute overall pulse (from display bars) + Böck & Widmer log-compressed linear
      ;; low (45..230 Hz) and mid (230..2500 Hz) envelopes & onset flux for liquid physics.
      ;; Using log(1 + 40*m) instead of a clamped -54 dB floor prevents quiet ambient piano
      ;; notes (-60 -> -32 dB) from producing larger flux spikes than loud kicks (-10 -> -2 dB),
      ;; and blending band mean + peak preserves crisp solo-instrument notes without 10x dilution.
      (let ((energy 0.0f0)
            (b-sum 0.0f0)
            (b-max 0.0f0)
            (m-sum 0.0f0)
            (m-max 0.0f0))
        (declare (type single-float energy b-sum b-max m-sum m-max))
        (dotimes (i +bar-count+)
          (declare (type fixnum i))
          (incf energy (aref levels i)))
        ;; Bands 0..5 cover ~45..230 Hz (sub-bass, kick, cello/piano fundamentals)
        (dotimes (b 6)
          (declare (type fixnum b))
          (let* ((wt (* 0.65f0 (+ 0.55f0 (aref gains b))))
                 (m (* 0.5f0 (+ (aref acc-l b) (aref acc-r b)) inv-ref wt))
                 (lv (fast-log1p40-norm m)))
            (declare (type single-float wt m lv))
            (incf b-sum lv)
            (when (> lv b-max) (setf b-max lv))))
        ;; Bands 6..15 cover ~230..2500 Hz (piano melodies, snares, guitars, vocals, synth leads)
        (loop for b fixnum from 6 to 15 do
          (let* ((wt (* 0.65f0 (+ 0.55f0 (aref gains b))))
                 (m (* 0.5f0 (+ (aref acc-l b) (aref acc-r b)) inv-ref wt))
                 (lv (fast-log1p40-norm m)))
            (declare (type single-float wt m lv))
            (incf m-sum lv)
            (when (> lv m-max) (setf m-max lv))))
        (let* ((bass-raw (+ (* 0.60f0 (* b-sum #.(/ 1.0f0 6.0f0))) (* 0.40f0 b-max)))
               (mid-raw (+ (* 0.55f0 (* m-sum 0.10f0)) (* 0.45f0 m-max)))
               (body-raw (+ (* 0.58f0 bass-raw) (* 0.42f0 mid-raw)))
               (b-avg (spectrum-analyzer-bass-avg an))
               (b-flux (max 0.0f0 (- bass-raw b-avg)))
               (m-avg (spectrum-analyzer-mid-avg an))
               (m-flux (max 0.0f0 (- mid-raw m-avg)))
               (b-env (spectrum-analyzer-bass-env an)))
          (declare (type single-float bass-raw mid-raw body-raw b-avg b-flux m-avg m-flux b-env))
          (setf energy (* energy inv-bars)
                (spectrum-analyzer-pulse an) (+ (* 0.70f0 (spectrum-analyzer-pulse an)) (* 0.30f0 energy))
                (spectrum-analyzer-bass-env an) (if (> body-raw b-env)
                                                    (+ b-env (* (- body-raw b-env) 0.35f0))
                                                    (+ b-env (* (- body-raw b-env) 0.10f0)))
                (spectrum-analyzer-bass-avg an) (+ (* 0.82f0 b-avg) (* 0.18f0 bass-raw))
                (spectrum-analyzer-bass-flux an) b-flux
                (spectrum-analyzer-mid-avg an) (+ (* 0.82f0 m-avg) (* 0.18f0 mid-raw))
                (spectrum-analyzer-mid-flux an) m-flux)))))
  nil)

(defun analyze-pcm (an data start size)
  "Backward-compatible combined push + FFT."
  (push-pcm an data start size)
  (when (snapshot-ring an)
    (compute-snapshot an)))

(defun reset-spectrum (an)
  (when an
    (fill (spectrum-analyzer-levels an) 0.0f0)
    (fill (spectrum-analyzer-peaks an) 0.0f0)
    (fill (spectrum-analyzer-ring-l an) 0.0f0)
    (fill (spectrum-analyzer-ring-r an) 0.0f0)
    (fill (spectrum-analyzer-work-l an) 0.0f0)
    (fill (spectrum-analyzer-work-r an) 0.0f0)
    (fill (spectrum-analyzer-acc-l an) 0.0f0)
    (fill (spectrum-analyzer-acc-r an) 0.0f0)
    (setf (spectrum-analyzer-ring-pos an) 0
          (spectrum-analyzer-work-pos an) 0
          ;; Keep pcm-seq monotonic across resets so consumers never hit a seq collision.
          (spectrum-analyzer-pcm-seq an) (logand (1+ (spectrum-analyzer-pcm-seq an)) #x3FFFFFFF)
          (spectrum-analyzer-last-fft-seq an) -1
          (spectrum-analyzer-pulse an) 0.0f0
          (spectrum-analyzer-bass-env an) 0.0f0
          (spectrum-analyzer-bass-avg an) 0.0f0
          (spectrum-analyzer-bass-flux an) 0.0f0
          (spectrum-analyzer-mid-avg an) 0.0f0
          (spectrum-analyzer-mid-flux an) 0.0f0)))

(defun decay-spectrum (an &optional (level-factor 0.80f0) (peak-factor 0.86f0))
  "Decay bars smoothly when no new PCM is arriving (paused/stopped)."
  (when an
    (let ((levels (spectrum-analyzer-levels an))
          (peaks (spectrum-analyzer-peaks an)))
      (dotimes (i +bar-count+)
        (let ((level (float (* (aref levels i) level-factor) 0.0f0))
              (peak (float (* (aref peaks i) peak-factor) 0.0f0)))
          (when (< level 0.003f0) (setf level 0.0f0))
          (when (< peak 0.003f0) (setf peak 0.0f0))
          (setf (aref levels i) (max 0.0f0 level))
          (setf (aref peaks i) (max (aref levels i) peak)))))
    (let ((next-pulse (float (* (spectrum-analyzer-pulse an) level-factor) 0.0f0))
          (next-bass (float (* (spectrum-analyzer-bass-env an) level-factor) 0.0f0)))
      (setf (spectrum-analyzer-pulse an) (if (< next-pulse 0.004f0) 0.0f0 next-pulse)
            (spectrum-analyzer-bass-env an) (if (< next-bass 0.004f0) 0.0f0 next-bass)
            (spectrum-analyzer-bass-avg an) (* (spectrum-analyzer-bass-avg an) level-factor)
            (spectrum-analyzer-bass-flux an) 0.0f0
            (spectrum-analyzer-mid-avg an) (* (spectrum-analyzer-mid-avg an) level-factor)
            (spectrum-analyzer-mid-flux an) 0.0f0))))

(defun copy-spectrum (an levels peaks &optional (consume-flux t))
  "Copy current levels into LEVELS and peaks into PEAKS (if supplied).
Returns (values pulse bass-env bass-flux mid-flux).
When CONSUME-FLUX is true (default), bass-flux and mid-flux are delivered once per
fresh FFT frame and cleared to 0.0f0 so 60 Hz UI ticks never replay stale onsets."
  (when an
    (replace levels (spectrum-analyzer-levels an))
    (when peaks
      (replace peaks (spectrum-analyzer-peaks an))))
  (if an
      (let ((bf (spectrum-analyzer-bass-flux an))
            (mf (spectrum-analyzer-mid-flux an)))
        (when consume-flux
          (setf (spectrum-analyzer-bass-flux an) 0.0f0
                (spectrum-analyzer-mid-flux an) 0.0f0))
        (values (spectrum-analyzer-pulse an)
                (spectrum-analyzer-bass-env an)
                bf
                mf))
      (values 0.0f0 0.0f0 0.0f0 0.0f0)))

(defun spectrum-level (an index)
  (aref (spectrum-analyzer-levels an) index))

(defun copy-raw-bands (an out24)
  "Copy un-smoothed psychoacoustic linear-dB 24-band 1024-pt FFT magnitudes (0..1) into OUT24 (zero-cons).
Returns (values ok-p fft-seq) so callers can clock-gate onset detection to fresh FFT frames only.
Uses a calibrated -48..-4 dB musical window with balanced half-pink tilt so quiet ambient pads,
soft piano notes, and loud beats all retain full 0..1 spectral contrast."
  (declare (type (simple-array single-float (24)) out24)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((seq (if an (spectrum-analyzer-last-fft-seq an) -1)))
    (declare (type fixnum seq))
    (if (and an (>= seq 0))
        (let ((acc-l (spectrum-analyzer-acc-l an))
              (acc-r (spectrum-analyzer-acc-r an))
              (gains (spectrum-analyzer-band-gain an))
              (inv-ref #.(/ 1.0f0 155.0f0))
              (inv-db #.(/ 1.0f0 44.0f0)))
          (declare (type (simple-array single-float (24)) acc-l acc-r gains)
                   (type single-float inv-ref inv-db))
          (dotimes (b +bands-per-channel+)
            (declare (type fixnum b))
            ;; Balanced half-pink tilt (~0.80 sub -> 3.09 air, ~+11.7 dB across 8 octaves)
            ;; so upper harmonics and hi-hats register crisply without harsh treble boost.
            (let* ((wt (* 0.65f0 (+ 0.55f0 (aref gains b))))
                   (m (* 0.5f0 (+ (aref acc-l b) (aref acc-r b)) inv-ref wt))
                   (db (fast-20log10f m))
                   (lin (max 0.0f0 (min 1.0f0 (* (+ db 48.0f0) inv-db)))))
              (declare (type single-float wt m db lin))
              (setf (aref out24 b) lin)))
          (values t seq))
        (progn
          (fill out24 0.0f0)
          (values nil -1)))))

(defun copy-linear-bands (an out24)
  "Copy un-smoothed linear RMS 24-band 1024-pt FFT magnitudes into OUT24 for Böck & Widmer SuperFlux (zero-cons).
Returns (values ok-p fft-seq) clocked to fresh FFT frames only."
  (declare (type (simple-array single-float (24)) out24)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((seq (if an (spectrum-analyzer-last-fft-seq an) -1)))
    (declare (type fixnum seq))
    (if (and an (>= seq 0))
        (let ((acc-l (spectrum-analyzer-acc-l an))
              (acc-r (spectrum-analyzer-acc-r an))
              (gains (spectrum-analyzer-band-gain an))
              (inv-ref #.(/ 1.0f0 155.0f0)))
          (declare (type (simple-array single-float (24)) acc-l acc-r gains)
                   (type single-float inv-ref))
          (dotimes (b +bands-per-channel+)
            (declare (type fixnum b))
            (let* ((wt (* 0.65f0 (+ 0.55f0 (aref gains b))))
                   (m (* 0.5f0 (+ (aref acc-l b) (aref acc-r b)) inv-ref wt)))
              (declare (type single-float wt m))
              (setf (aref out24 b) m)))
          (values t seq))
        (progn
          (fill out24 0.0f0)
          (values nil -1)))))

(defun spectrum-peak (an index)
  (aref (spectrum-analyzer-peaks an) index))

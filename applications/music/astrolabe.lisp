;;;; Astrolabe Iris Internet Radio UI + Studio-Tuned Dual-Layer Coupled Orbital Visualizer
;;;; Pure ARGB32 zero-cons hot rendering matching astrolabe-iris-v9.html:
;;;; - Astrolabe Ring (dual concentric arcs, horizontal mood labels, inertial drag-to-spin,
;;;;   1-click instant tune, star beside station name, subtle 1px favorited-track replay underscore)
;;;; - Borderless XMB Optical-Focus Search (lowercase = GLOBAL, Capital = current mood) +
;;;;   instant `http` Direct Stream Dialer
;;;; - Observatory Focus Room (single Moonstone Silver bottom-left wedge exit, live ICY hero
;;;;   track + pinnable receding history, beating play diamond, right-edge seismograph)
;;;; - Studio-tuned Dual-Layer Background Visualizer (Layer 1: continuous 24-band Harmonic
;;;;   Resonance Corona + Moonlight Filament; Layer 2: spring-physics Orbital Star-Dust +
;;;;   coupled Kick/Snare Gravity Wavefronts + Hi-Hat Star-Glints + Ephemeral Constellations)
;;;;   that follows the live Astrolabe pole seamlessly across Ring <-> Search <-> Focus!
(in-package #:mezzano.gui.music-player)

;;; Constants, Mood Catalog & Zero-Cons Astrolabe State

(defconstant +astro-dust-count+ 175)
(defconstant +astro-max-ripples+ 6)
(defconstant +astro-corona-segs+ 48)
(defconstant +astro-max-lit+ 32)

(defparameter *radio-moods*
  #((:all     . "ALL LIVE")
    (:night   . "3AM NIGHT")
    (:ambient . "AMBIENT")
    (:breaks  . "BREAKS")
    (:jazz    . "JAZZ")
    (:small   . "SMALL <80")
    (:saved   . "★ SAVED")))

(defstruct (radio-view (:conc-name astrolabe-state-) (:constructor %make-astrolabe-state))
  ;; Stage & navigation springs
  (stage :ring) ; :ring or :focus
  (focus-anim 0.0f0 :type single-float)
  (focus-vel 0.0f0 :type single-float)
  (info-open nil)
  (info-anim 0.0f0 :type single-float)
  (search-anim 0.0f0 :type single-float)
  (url-anim 0.0f0 :type single-float)
  (search-sel 0 :type fixnum)
  (search-anim-idx 0.0f0 :type single-float)
  (mood-idx 0 :type fixnum)
  (mood-anim 0.0f0 :type single-float)
  (sel-idx 0 :type fixnum)
  (sel-anim 0.0f0 :type single-float)
  (drag-active nil)
  (drag-moved nil)
  (drag-last-y 0 :type fixnum)
  (drag-vel 0.0f0 :type single-float)
  (query (make-array 64 :element-type 'character :adjustable t :fill-pointer 0))
  (tune-token 0 :type fixnum)
  (page-wash 0.0f0 :type single-float)
  (t-sec 0.0f0 :type single-float)
  (bg-cache-key nil)
  ;; Zero-cons per-frame string & ring caches
  (ring-cache nil)
  (ring-cache-mood -1 :type fixnum)
  (ring-cache-gen -1 :type fixnum)
  (clock-minute -1 :type fixnum)
  (clock-cache (make-array 24 :initial-element nil))
  (count-ci -1 :type fixnum)
  (count-n -1 :type fixnum)
  (count-str "")
  (meta-key nil)
  (meta-str "")
  (eyebrow-key nil)
  (eyebrow-str "")
  ;; Psychoacoustic & MIR DSP telemetry (ITU-R hybrid AGC + SuperFlux log-flux onsets)
  (fresh24 (make-array 24 :element-type 'single-float :initial-element 0.0f0))
  (raw24 (make-array 24 :element-type 'single-float :initial-element 0.0f0))
  (spec-target24 (make-array 24 :element-type 'single-float :initial-element 0.0f0))
  (spec24 (make-array 24 :element-type 'single-float :initial-element 0.0f0))
  (spec-smooth24 (make-array 24 :element-type 'single-float :initial-element 0.0f0))
  (spec-peak24 (make-array 24 :element-type 'single-float :initial-element 0.24f0))
  (band-target (make-array 4 :element-type 'single-float :initial-element 0.0f0))
  (last-fft-seq -1 :type fixnum)
  (dsp-primed nil)
  (sub 0.0f0 :type single-float)
  (bass 0.0f0 :type single-float)
  (mid 0.0f0 :type single-float)
  (air 0.0f0 :type single-float)
  (sub-punch 0.0f0 :type single-float)
  (mid-punch 0.0f0 :type single-float)
  (air-punch 0.0f0 :type single-float)
  (kick-pulse 0.0f0 :type single-float)
  (snare-pulse 0.0f0 :type single-float)
  (last-kick-t -1.0f0 :type single-float)
  (last-snare-t -1.0f0 :type single-float)
  (last-air-t -1.0f0 :type single-float)
  ;; Layer 1 pre-allocated arc polyline buffers (0 B/f!)
  (in-xs (make-array (1+ +astro-corona-segs+) :element-type 'single-float :initial-element 0.0f0))
  (in-ys (make-array (1+ +astro-corona-segs+) :element-type 'single-float :initial-element 0.0f0))
  (out-xs (make-array (1+ +astro-corona-segs+) :element-type 'single-float :initial-element 0.0f0))
  (out-ys (make-array (1+ +astro-corona-segs+) :element-type 'single-float :initial-element 0.0f0))
  ;; Layer 2 flat struct-of-arrays Orbital Star-Dust (0 B/f!)
  (dust-shell (make-array +astro-dust-count+ :element-type 'fixnum :initial-element 0))
  (dust-frac (make-array +astro-dust-count+ :element-type 'single-float :initial-element 0.0f0))
  (dust-ring-ratio (make-array +astro-dust-count+ :element-type 'single-float :initial-element 0.6f0))
  (dust-a (make-array +astro-dust-count+ :element-type 'single-float :initial-element 0.0f0))
  (dust-base-va (make-array +astro-dust-count+ :element-type 'single-float :initial-element 0.0f0))
  (dust-off-r (make-array +astro-dust-count+ :element-type 'single-float :initial-element 0.0f0))
  (dust-vel-r (make-array +astro-dust-count+ :element-type 'single-float :initial-element 0.0f0))
  (dust-boost-a (make-array +astro-dust-count+ :element-type 'single-float :initial-element 0.0f0))
  (dust-glint (make-array +astro-dust-count+ :element-type 'single-float :initial-element 0.0f0))
  (dust-sz (make-array +astro-dust-count+ :element-type 'single-float :initial-element 1.0f0))
  (dust-base-al (make-array +astro-dust-count+ :element-type 'single-float :initial-element 0.08f0))
  (dust-accent (make-array +astro-dust-count+ :element-type 'fixnum :initial-element 0))
  ;; Layer 2 pre-allocated Gravity Wavefront pool (0 B/f!)
  (rip-active (make-array +astro-max-ripples+ :element-type 'fixnum :initial-element 0))
  (rip-kick (make-array +astro-max-ripples+ :element-type 'fixnum :initial-element 1))
  (rip-prev-r-norm (make-array +astro-max-ripples+ :element-type 'single-float :initial-element 0.5f0))
  (rip-r-norm (make-array +astro-max-ripples+ :element-type 'single-float :initial-element 0.5f0))
  (rip-speed (make-array +astro-max-ripples+ :element-type 'single-float :initial-element 0.025f0))
  (rip-strength (make-array +astro-max-ripples+ :element-type 'single-float :initial-element 0.0f0))
  (rip-hit (make-array (* +astro-max-ripples+ +astro-dust-count+) :element-type '(unsigned-byte 8) :initial-element 0))
  (rip-next-slot 0 :type fixnum)
  ;; Ephemeral constellation node scratch
  (lit-x (make-array +astro-max-lit+ :element-type 'single-float :initial-element 0.0f0))
  (lit-y (make-array +astro-max-lit+ :element-type 'single-float :initial-element 0.0f0))
  (lit-e (make-array +astro-max-lit+ :element-type 'single-float :initial-element 0.0f0))
  ;; Deterministic fast PRNG state for star glints (zero consing!)
  (rng-state 133742 :type fixnum)
  (search-key nil)
  (search-results nil)
  (hero-genre nil)
  (hero-label "")
  ;; True Böck & Widmer (DAFx 2013) SuperFlux lag=2 + 3-bin max-filter + 7-frame adaptive peak picker
  (lin24 (make-array 24 :element-type 'single-float :initial-element 0.0f0))
  (sf-hist (make-array 72 :element-type 'single-float :initial-element 0.0f0))
  (sf-hist-pos 0 :type fixnum)
  (sf-hist-fill 0 :type fixnum)
  (sf-kick-win (make-array 7 :element-type 'single-float :initial-element 0.0f0))
  (sf-snare-win (make-array 7 :element-type 'single-float :initial-element 0.0f0))
  (sf-air-win (make-array 7 :element-type 'single-float :initial-element 0.0f0))
  (sf-win-pos 0 :type fixnum)
  (sf-win-fill 0 :type fixnum)
  (sf-k-p2 0.0f0 :type single-float)
  (sf-k-p1 0.0f0 :type single-float)
  (sf-k-cnt1 0 :type fixnum)
  (sf-k-rms1 0.0f0 :type single-float)
  (sf-s-p2 0.0f0 :type single-float)
  (sf-s-p1 0.0f0 :type single-float)
  (sf-s-cnt1 0 :type fixnum)
  (sf-s-rms1 0.0f0 :type single-float)
  (sf-a-p2 0.0f0 :type single-float)
  (sf-a-p1 0.0f0 :type single-float)
  (sf-a-cnt1 0 :type fixnum)
  (sf-a-rms1 0.0f0 :type single-float)
  ;; Last-ticked integer index for monotonic Velvet Haptic ticks + zero-cons vertical genre drift
  (last-tick-slot -1 :type fixnum)
  (genre-drift 0.0f0 :type single-float)
  (genre-cache-raw nil)
  (genre-cache-city nil)
  (genre-cache-font nil)
  (genre-cache-str "")
  (genre-cache-w 80 :type fixnum))

(declaim (inline astro-rand-f))
(defun astro-rand-f (as)
  "Zero-cons LCG uniform float in [0.0f0, 1.0f0)."
  (let ((s (logand (+ (* (astrolabe-state-rng-state as) 1103515245) 12345) #x7FFFFFFF)))
    (setf (astrolabe-state-rng-state as) s)
    (* (float (logand (ash s -8) #xFFFF) 0.0f0) #.(/ 1.0f0 65536.0f0))))

(defun make-astrolabe-state ()
  (let ((as (%make-astrolabe-state)))
    (dotimes (i +astro-dust-count+ as)
      (let* ((frac (/ (float i 0.0f0) (float +astro-dust-count+ 0.0f0)))
             (shell (cond ((< frac 0.34f0) 0) ((< frac 0.70f0) 1) (t 2)))
             (r1 (astro-rand-f as))
             (r2 (astro-rand-f as))
             (r3 (astro-rand-f as)))
        (setf (aref (astrolabe-state-dust-shell as) i) shell
              (aref (astrolabe-state-dust-frac as) i) frac
              (aref (astrolabe-state-dust-ring-ratio as) i) (+ 0.62f0 (* frac 1.92f0))
              (aref (astrolabe-state-dust-a as) i) (* (- r1 0.5f0) 2.05f0)
              (aref (astrolabe-state-dust-base-va as) i)
                    (* (+ 0.00022f0 (* (- 1.0f0 frac) 0.00046f0))
                       (if (zerop (mod i 7)) -0.55f0 1.0f0))
              (aref (astrolabe-state-dust-sz as) i)
                    (case shell
                      (0 (+ 1.5f0 (* r2 0.7f0)))
                      (1 (+ 1.15f0 (* r2 0.6f0)))
                      (t (+ 0.9f0 (* r2 0.55f0))))
              (aref (astrolabe-state-dust-base-al as) i) (+ 0.055f0 (* r3 0.085f0))
              (aref (astrolabe-state-dust-accent as) i)
                    (if (or (and (= shell 0) (evenp i))
                            (and (= shell 1) (zerop (mod i 3)))
                            (and (= shell 2) (zerop (mod i 5))))
                        1 0))))))

(defun ensure-astrolabe (ui)
  (let ((as (ui-radio-state ui)))
    (if (radio-view-p as)
        as
        (setf (ui-radio-state ui) (make-astrolabe-state)))))

;;; Filtering, Clocks, Search & Direct HTTP Mode Helpers

(defun astro-query-trimmed (as)
  ;; Most frames have no query, or a query without edge whitespace.
  (let ((q (astrolabe-state-query as)))
    (if (or (zerop (length q))
            (and (not (member (char q 0) '(#\Space #\Tab)))
                 (not (member (char q (1- (length q))) '(#\Space #\Tab)))))
        q
        (string-trim '(#\Space #\Tab) q))))

(defun astro-http-mode-p (as)
  (let ((q (astro-query-trimmed as)))
    (and (>= (length q) 4)
         (string-equal q "http" :end1 4))))

(defun astro-category-scoped-p (as)
  "Lowercase first char = GLOBAL search; Capital first char = scoped to current mood category!"
  (let ((q (astro-query-trimmed as)))
    (and (plusp (length q))
         (let ((c (char q 0)))
           (and (upper-case-p c) (not (char= c (char-downcase c))))))))

(defun station-in-mood-p (station mood-id)
  (case mood-id
    (:all t)
    (:saved (radio:station-saved-p station))
    (:small (< (radio:radio-station-listeners station) 80))
    (t (not (null (member mood-id (radio:radio-station-moods station)))))))

(defun astro-ring-list (as)
  (let* ((nm (length *radio-moods*))
         (mi (mod (astrolabe-state-mood-idx as) nm))
         (gen radio:*radio-generation*))
    (when (and (= mi (astrolabe-state-ring-cache-mood as))
               (= gen (astrolabe-state-ring-cache-gen as)))
      (return-from astro-ring-list (astrolabe-state-ring-cache as)))
    (let* ((stations (radio:ensure-radio-directory))
           (mood-id (car (aref *radio-moods* mi)))
           (out nil))
      (mezzano.supervisor:with-mutex (radio:*radio-lock*)
        (setf gen radio:*radio-generation*)
        (dotimes (i (length stations))
          (let ((st (aref stations i)))
            (when (station-in-mood-p st mood-id)
              (push st out)))))
      (let ((res (nreverse out)))
        (setf (astrolabe-state-ring-cache as) res
              (astrolabe-state-ring-cache-mood as) mi
              (astrolabe-state-ring-cache-gen as) gen)
        res))))

(defun station-matches-query-p (st q-low)
  (or (zerop (length q-low))
      (search q-low (radio:radio-station-name st) :test #'char-equal)
      (search q-low (radio:radio-station-city st) :test #'char-equal)
      (search q-low (radio:radio-station-code st) :test #'char-equal)
      (search q-low (radio:radio-station-icy st) :test #'char-equal)
      (search q-low (radio:radio-station-genre st) :test #'char-equal)
      (search q-low (radio:radio-station-dj st) :test #'char-equal)
      (search q-low (radio:radio-station-fmt st) :test #'char-equal)))

(defun astro-search-list (as)
  "Reuse the filtered directory until the query, scope or station data changes."
  (let* ((q (astro-query-trimmed as))
         (mood (when (astro-category-scoped-p as)
                 (car (aref *radio-moods* (astrolabe-state-mood-idx as)))))
         (key (astrolabe-state-search-key as)))
    (unless (and key (string= q (first key)) (eq mood (second key))
                 (= radio:*radio-generation* (third key)))
      (let ((stations (radio:ensure-radio-directory)))
        (sup:with-mutex (radio:*radio-lock*)
          ;; The editable query uses a fill pointer, so retain a copy.
          (setf (astrolabe-state-search-key as) (list (copy-seq q) mood radio:*radio-generation*)
                (astrolabe-state-search-results as)
                (loop for st across stations
                      when (and (or (null mood) (station-in-mood-p st mood))
                                (station-matches-query-p st q))
                        collect st)))))
    (astrolabe-state-search-results as)))

(defun astro-current-ring-station (as)
  (let ((lst (astro-ring-list as)))
    (if lst
        (let ((ci (mod (astrolabe-state-sel-idx as) (length lst))))
          (values (nth ci lst) lst ci))
        (let ((stations (radio:ensure-radio-directory)))
          (values (or radio:*active-station*
                      (mezzano.supervisor:with-mutex (radio:*radio-lock*)
                        (when (plusp (length stations)) (aref stations 0))))
                  nil 0)))))

(defun astro-active-station (as)
  (or radio:*active-station*
      (multiple-value-bind (st) (astro-current-ring-station as) st)
      (let ((stations (radio:ensure-radio-directory)))
        (mezzano.supervisor:with-mutex (radio:*radio-lock*)
          (when (plusp (length stations)) (aref stations 0))))))

(defun station-clock-str (as tz)
  "Return (values hh-mm-string night-p) for UTC offset TZ with zero-cons per-minute caching."
  (let* ((ut (get-universal-time))
         (tot-min (truncate ut 60))
         (min (mod tot-min 60))
         (hr (mod (truncate tot-min 60) 24))
         (loc-h (mod (+ hr tz) 24))
         (cache (astrolabe-state-clock-cache as)))
    (unless (= tot-min (astrolabe-state-clock-minute as))
      (fill cache nil)
      (setf (astrolabe-state-clock-minute as) tot-min))
    (let ((s (aref cache loc-h)))
      (unless s
        (setf s (format nil "~2,'0D:~2,'0D" loc-h min)
              (aref cache loc-h) s))
      (values s (or (>= loc-h 20) (< loc-h 6))))))

;;; Async Blurred Station Artwork Cache (Plain-HTTP SomaFM / ICY StreamUrl)

(defvar *radio-art-lock* (sup:make-mutex "Radio art cache"))
(defvar *radio-art-cache* (make-hash-table :test 'equal))   ; url -> surface or :failed
(defvar *radio-art-pending* (make-hash-table :test 'equal)) ; url -> t

(defun ensure-station-blurred-art (ui station)
  "Return cached blurred station backdrop surface if ready, else fetch & blur asynchronously."
  (let ((url (and station (radio:radio-station-image-url station))))
    (when (and url (stringp url) (>= (length url) 8)
               (string-equal url "http://" :end1 7))
      (let ((cached nil)
            (launch nil))
        (sup:with-mutex (*radio-art-lock*)
          (setf cached (gethash url *radio-art-cache*))
          (when (and (null cached) (not (gethash url *radio-art-pending*)))
            (setf (gethash url *radio-art-pending*) t
                  launch t)))
        (when launch
          (sup:make-thread
           (lambda ()
             (let ((surf :failed))
               (ignore-errors
                 (let ((octs (radio:fetch-http-octets url :max-bytes 393216 :timeout 6)))
                   (when (and octs (> (length octs) 32))
                     (let ((raw (image:load-image-from-octets octs)))
                       (when raw
                         (setf surf (make-blurred-cover-surface raw :size 64 :radius 4 :passes 3)))))))
               (sup:with-mutex (*radio-art-lock*)
                 (remhash url *radio-art-pending*)
                 (setf (gethash url *radio-art-cache*) surf))
               (when (and ui (not (ui-closing ui)) (not (eq surf :failed)))
                 (setf (ui-dirty ui) t)
                 (wake-ui ui))))
           :name "Radio art fetch"))
        (if (and cached (not (eq cached :failed))) cached nil)))))

;;; Async Non-Blocking Station Tuning & Navigation Actions

(defun reset-astrolabe-dsp (as &key clear-ripples)
  "Reset DSP priming, SuperFlux history rings & stale targets so pause/resume, station switches,
and mode re-entry never spike."
  (setf (astrolabe-state-dsp-primed as) nil
        (astrolabe-state-last-fft-seq as) -1
        (astrolabe-state-sf-hist-pos as) 0
        (astrolabe-state-sf-hist-fill as) 0
        (astrolabe-state-sf-win-pos as) 0
        (astrolabe-state-sf-win-fill as) 0
        (astrolabe-state-sf-k-p2 as) 0.0f0
        (astrolabe-state-sf-k-p1 as) 0.0f0
        (astrolabe-state-sf-k-cnt1 as) 0
        (astrolabe-state-sf-k-rms1 as) 0.0f0
        (astrolabe-state-sf-s-p2 as) 0.0f0
        (astrolabe-state-sf-s-p1 as) 0.0f0
        (astrolabe-state-sf-s-cnt1 as) 0
        (astrolabe-state-sf-s-rms1 as) 0.0f0
        (astrolabe-state-sf-a-p2 as) 0.0f0
        (astrolabe-state-sf-a-p1 as) 0.0f0
        (astrolabe-state-sf-a-cnt1 as) 0
        (astrolabe-state-sf-a-rms1 as) 0.0f0)
  (fill (astrolabe-state-raw24 as) 0.0f0)
  (fill (astrolabe-state-lin24 as) 0.0f0)
  (fill (astrolabe-state-spec-target24 as) 0.0f0)
  (fill (astrolabe-state-spec-peak24 as) 0.14f0)
  (fill (astrolabe-state-band-target as) 0.0f0)
  (fill (astrolabe-state-sf-hist as) 0.0f0)
  (fill (astrolabe-state-sf-kick-win as) 0.0f0)
  (fill (astrolabe-state-sf-snare-win as) 0.0f0)
  (fill (astrolabe-state-sf-air-win as) 0.0f0)
  (when clear-ripples
    (fill (astrolabe-state-rip-active as) 0)))

(defun enter-astrolabe-radio (ui)
  (radio:ensure-radio-directory)
  (let ((as (ensure-astrolabe ui)))
    (setf (astrolabe-state-drag-active as) nil
          (astrolabe-state-drag-vel as) 0.0f0)
    (reset-astrolabe-dsp as :clear-ripples t)
    ;; Refresh live SomaFM listener counts & live tracks quietly in background!
    (radio:refresh-directory-async)
    (setf (ui-dirty ui) t)))

(defun radio-open-focus-on-active (ui)
  (let ((as (ensure-astrolabe ui)))
    (setf (astrolabe-state-stage as) :focus
          (astrolabe-state-page-wash as) 0.9f0
          (ui-dirty ui) t)))

(defun radio-tune-station (ui station &key open-focus)
  "Tune STATION asynchronously so the Astrolabe Iris stays 50 FPS while TCP connects!"
  (when station
    (let* ((as (ensure-astrolabe ui))
           (tok (incf (astrolabe-state-tune-token as))))
      (setf (astrolabe-state-drag-vel as) 0.0f0)
      (reset-astrolabe-dsp as :clear-ripples nil)
      ;; Sync ring selection index if station is in current mood list
      (let* ((lst (astro-ring-list as))
             (pos (position station lst)))
        (when pos
          (setf (astrolabe-state-sel-idx as) pos)))
      (when open-focus
        (setf (fill-pointer (astrolabe-state-query as)) 0
              (astrolabe-state-stage as) :focus
              (astrolabe-state-page-wash as) 1.0f0))
      (set-toast ui (format nil "Tuning ~A..." (radio:radio-station-name station)) :duration 4.0f0)
      (music:play-tactile-switch)
      (setf (ui-dirty ui) t)
      (sup:make-thread
       (lambda ()
         (unless (or (ui-closing ui) (/= tok (astrolabe-state-tune-token as)))
           (handler-case
               (progn
                 (music:play-radio-station station)
                 (if (or (ui-closing ui) (/= tok (astrolabe-state-tune-token as)))
                     nil
                     (progn
                       (sup:with-mutex ((ui-async-lock ui))
                         (setf (ui-async-loaded ui) t))
                       (wake-ui ui))))
             (error (c)
               (when (= tok (astrolabe-state-tune-token as))
                 (sup:with-mutex ((ui-async-lock ui))
                   (setf (ui-async-error ui) (princ-to-string c)))
                 (wake-ui ui))))))
       :name "Radio tune"))))

(defun radio-connect-direct-url (ui raw-url)
  (let ((url (string-trim '(#\Space #\Tab) (or raw-url ""))))
    (multiple-value-bind (host port path https-p) (radio:parse-http-url url)
      (declare (ignore port path))
      (cond
        ((null host)
         (set-toast ui "Enter http://host/mount..." :duration 3.0f0 :error-p t))
        (https-p
         (set-toast ui "HTTPS needs TLS — try http:// mount (e.g. http://ice1.somafm.com/...)"
                    :duration 4.5f0 :error-p t))
        (t
         (multiple-value-bind (st idx) (radio:add-or-find-direct-station url)
           (declare (ignore idx))
           (let ((as (ensure-astrolabe ui)))
             (setf (fill-pointer (astrolabe-state-query as)) 0
                   (astrolabe-state-mood-idx as) 0
                   (astrolabe-state-sel-idx as) 0
                   (astrolabe-state-sel-anim as) 0.0f0))
           (radio-tune-station ui st :open-focus t)))))))

(defun radio-set-mood (ui m-idx)
  (let* ((as (ensure-astrolabe ui))
         (nm (length *radio-moods*)))
    (setf (astrolabe-state-mood-idx as) (mod m-idx nm)
          (astrolabe-state-sel-idx as) 0
          (astrolabe-state-sel-anim as) 0.0f0
          (astrolabe-state-last-tick-slot as) 0
          (astrolabe-state-drag-vel as) 0.0f0
          (ui-dirty ui) t)))

(defun radio-step-station (ui delta &key open-focus)
  "Step +/-DELTA stations on the active Astrolabe mood ring and tune immediately (used by Mini/keys)."
  (let* ((as (ensure-astrolabe ui))
         (lst (astro-ring-list as)))
    (when lst
      (let* ((ni (mod (+ (astrolabe-state-sel-idx as) delta) (length lst)))
             (st (nth ni lst)))
        (setf (astrolabe-state-sel-idx as) ni)
        (radio-tune-station ui st :open-focus open-focus)
        st))))

(defun radio-wedge-action (ui)
  "Unified Moonstone Silver wedge behavior: close ? info -> clear search -> Focus->Ring -> Ring->Bookcase!"
  (let ((as (ensure-astrolabe ui)))
    (cond
      ((and (eq (astrolabe-state-stage as) :focus)
            (astrolabe-state-info-open as))
       (setf (astrolabe-state-info-open as) nil
             (ui-dirty ui) t))
      ((and (eq (astrolabe-state-stage as) :ring)
            (plusp (length (astrolabe-state-query as))))
       (setf (fill-pointer (astrolabe-state-query as)) 0
             (astrolabe-state-search-sel as) 0
             (astrolabe-state-search-anim-idx as) 0.0f0
             (ui-dirty ui) t))
      ((eq (astrolabe-state-stage as) :focus)
       (setf (astrolabe-state-stage as) :ring
             (astrolabe-state-info-open as) nil
             (ui-dirty ui) t))
      (t
       (close-radio-mode ui)))))

(defun invalidate-astrolabe-bg-cache (ui)
  (let ((as (ui-radio-state ui)))
    (when (radio-view-p as)
      (setf (astrolabe-state-bg-cache-key as) nil))))

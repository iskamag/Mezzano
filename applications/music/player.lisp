;;;; Harmony playback core and playlist-aware transport for the Music player.
(in-package #:mezzano.music)

(export '(*player*
          *voice*
          *finished*
          *track*
          *controls*
          *spectrum*
          *playing-index*
          *track-ended*
          *auto-advance-p*
          stop-playback
          ensure-playlist
          ensure-spectrum
          play-playlist-index
          service-playback
          playback-state
          toggle-pause
          next-track
          prev-track
          playback-position
          seek-fraction
          seek-seconds
          volume
          muted-p
          set-volume
          adjust-volume
          toggle-mute
          play-radio-station
          radio-active-p
          copy-spectrum-levels
          copy-raw-spectrum-bands
          copy-linear-spectrum-bands
          decay-spectrum-levels
          play-tactile-tick
          play-tactile-switch)
        "MEZZANO.MUSIC")

;; Keep the player's server separate from an application using the default
;; Harmony server. Stop the mixing thread before changing its graph.
(defvar *player* nil)
(defvar *voice* nil)
(defvar *finished* nil)
(defvar *track* nil)
(defvar *controls* (mezzano.supervisor:make-mutex "Music controls"))

(defvar *spectrum* nil)
(defvar *spectrum-lock* (mezzano.supervisor:make-mutex "Music spectrum"))
;; Set when the audio thread reports the end of the current track.
(defvar *track-ended* nil)
(defvar *playing-index* nil)
(defvar *auto-advance-p* nil)
(defvar *user-pcm-hook* nil)
(defvar *play-token* 0)
(defvar *volume* 1.0f0)
(defvar *muted* nil)

(defun effective-volume ()
  (if *muted* 0.0f0 (float *volume* 1.0f0)))

(defun apply-mixer-volume (&optional (server *player*))
  (let ((vol (effective-volume)))
    (audio:update-tactile-volume vol)
    (when server
      (ignore-errors
        (cffi-sys::with-reactor
          (setf (mixed:volume server) vol))))))

(defun play-tactile-tick (&optional (speed-slots 0.0f0))
  (audio:trigger-tactile-tick speed-slots))

(defun play-tactile-switch ()
  (audio:trigger-tactile-switch))

(defun volume ()
  "Current linear master volume in [0.0, 1.0]."
  *volume*)

(defun muted-p ()
  "Return T when playback output is muted."
  (not (null *muted*)))

(defun set-volume (level)
  "Set master playback volume in [0.0, 1.0], unmuting on nonzero level."
  (let ((clamped (max 0.0f0 (min 1.0f0 (float level 1.0f0)))))
    (mezzano.supervisor:with-mutex (*controls*)
      (setf *volume* clamped)
      (when (plusp clamped)
        (setf *muted* nil))
      (apply-mixer-volume *player*)
      *volume*)))

(defun adjust-volume (delta)
  "Adjust master volume by DELTA (snapped to integer percent). Returns (values volume muted-p)."
  (mezzano.supervisor:with-mutex (*controls*)
    (let* ((raw (max 0.0f0 (min 1.0f0 (+ *volume* (float delta 1.0f0)))))
           (snapped (/ (float (round (* raw 100.0f0)) 1.0f0) 100.0f0)))
      (setf *volume* snapped)
      (when (and (plusp delta) (plusp snapped) *muted*)
        (setf *muted* nil))
      (apply-mixer-volume *player*)
      (values *volume* *muted*))))

(defun toggle-mute ()
  "Toggle master mute state and apply immediately. Returns new muted state."
  (mezzano.supervisor:with-mutex (*controls*)
    (setf *muted* (not *muted*))
    (apply-mixer-volume *player*)
    *muted*))

(defun ensure-spectrum ()
  (let ((spec *spectrum*))
    (when (and spec
               (/= (length (mezzano.music.spectrum::spectrum-analyzer-ring-l spec))
                   mezzano.music.spectrum::+fft-size+))
      (mezzano.supervisor:with-mutex (*spectrum-lock*)
        (setf *spectrum* nil
              spec nil)))
    (or spec (setf *spectrum* (mezzano.music.spectrum:make-spectrum-analyzer)))))

(defun ensure-playlist ()
  (or *playlist* (setf *playlist* (make-playlist))))

(defun dispatch-pcm (data start size)
  "Fan borrowed PCM out to the zero-cons spectrum ring, projectM ring, and any user hook."
  (let ((spec *spectrum*))
    (when spec
      (mezzano.supervisor:with-mutex (*spectrum-lock*)
        (mezzano.music.spectrum:push-pcm spec data start size))))
  (when (fboundp 'mezzano.music.visualizer:pcm-hook)
    (handler-case
        (mezzano.music.visualizer:pcm-hook data start size)
      (error () nil)))
  (let ((hook *user-pcm-hook*))
    (when (and hook (not (eq hook #'mezzano.music.visualizer:pcm-hook)))
      (funcall hook data start size))))

(defun stop-playback (&key (clear-radio t))
  (when *player*
    (let ((harmony:*server* *player*))
      (mixed:end *player*)
      (when *voice*
        (mixed:free *voice*)
        (setf *voice* nil))
      (setf *finished* nil
            *track-ended* nil)))
  (mezzano.music.radio:stop-active-radio-session)
  (when clear-radio
    (mezzano.supervisor:with-mutex (mezzano.music.radio:*radio-lock*)
      (when (or mezzano.music.radio:*active-station*
                (not (eq mezzano.music.radio:*radio-status* :idle)))
        (setf mezzano.music.radio:*active-station* nil
              mezzano.music.radio:*radio-status* :idle
              mezzano.music.radio:*radio-error* nil)
        (mezzano.music.radio:bump-radio-gen)))))

(defun radio-active-p ()
  (not (null mezzano.music.radio:*active-station*)))

(defun play-radio-station (station &key pcm-hook)
  "Tune and stream a live HTTP/ICY Icecast RADIO-STATION through Harmony (:music mixer).
Network connect and initial buffering run outside *CONTROLS* so transport commands never block."
  (let ((url (mezzano.music.radio:radio-station-url station))
        (server nil)
        (token 0))
    ;; Phase 1: fast locked teardown, server init & token claim (<1ms)
    (mezzano.supervisor:with-mutex (*controls*)
      (setf token (incf *play-token*)
            *auto-advance-p* nil
            *playing-index* nil)
      (stop-playback :clear-radio nil)
      (let ((harmony:*server* *player*))
        (unless *player*
          (harmony:make-simple-server :name "Music" :samplerate 44100
                                      :drain 'audio:drain :mixers '(:music))
          (setf *player* harmony:*server*)
          (apply-mixer-volume *player*)))
      (ensure-spectrum)
      (mezzano.supervisor:with-mutex (mezzano.music.radio:*radio-lock*)
        (setf mezzano.music.radio:*active-station* station
              mezzano.music.radio:*radio-status* :connecting
              mezzano.music.radio:*radio-error* nil)
        (mezzano.music.radio:bump-radio-gen))
      (setf server *player*))
    ;; Phase 2: unlocked TCP connect + MP3 pre-buffer (aborts promptly if *play-token* moves)
    (let ((session
            (handler-case
                (mezzano.music.radio:start-radio-session
                 url station :abort-fn (lambda () (/= token *play-token*)))
              (error (c)
                (mezzano.supervisor:with-mutex (mezzano.music.radio:*radio-lock*)
                  (when (and (= token *play-token*)
                             (eq mezzano.music.radio:*active-station* station))
                    (setf mezzano.music.radio:*radio-status* :error
                          mezzano.music.radio:*radio-error* (princ-to-string c))
                    (mezzano.music.radio:bump-radio-gen)))
                (error c)))))
      (unless session
        (return-from play-radio-station nil))
      ;; Phase 3: fast locked Harmony attach (0ms connect wait)
      (let ((attached nil)
            (voice nil)
            (attach-err nil))
        (mezzano.supervisor:with-mutex (*controls*)
          (unwind-protect
               (handler-bind
                   ((error (lambda (c) (setf attach-err (princ-to-string c)))))
                 (unless (= token *play-token*)
                   (return-from play-radio-station nil))
                 (let* ((harmony:*server* server)
                        (target (mezzano.music.radio:make-radio-stream-target url station session)))
                   (setf voice (harmony:create target :mixer :music :repeat nil
                                               :on-end (lambda (v)
                                                         (declare (ignore v))
                                                         (when (= token *play-token*)
                                                           (setf *finished* t
                                                                 *track-ended* t)
                                                           (setf (harmony:paused-p server) t)))))
                   (setf (audio:pcm-hook (harmony:segment :drain (harmony:segment :output server)))
                         #'dispatch-pcm
                         (harmony:paused-p server) nil
                         *user-pcm-hook* pcm-hook
                         *voice* (harmony:play voice :mixer :music)
                         *track* nil
                         *finished* nil
                         *track-ended* nil)
                   (apply-mixer-volume server)
                   (when *spectrum*
                     (mezzano.supervisor:with-mutex (*spectrum-lock*)
                       (mezzano.music.spectrum:reset-spectrum *spectrum*)))
                   (mixed:start server)
                   (setf attached t)
                   *voice*))
            (unless attached
              (let ((harmony:*server* server))
                (when (and voice (eq *voice* voice))
                  (setf *voice* nil))
                (if voice
                    (ignore-errors (mixed:free voice))
                    (mezzano.music.radio:stop-radio-session session)))
              (mezzano.supervisor:with-mutex (mezzano.music.radio:*radio-lock*)
                (when (and (= token *play-token*)
                           (eq mezzano.music.radio:*active-station* station))
                  (setf mezzano.music.radio:*radio-status* :error
                        mezzano.music.radio:*radio-error* (or attach-err "Audio attach failed"))
                  (mezzano.music.radio:bump-radio-gen))))))))))

(defun stop ()
  (mezzano.supervisor:with-mutex (*controls*)
    (incf *play-token*)
    (stop-playback)
    (when *spectrum*
      (mezzano.supervisor:with-mutex (*spectrum-lock*)
        (mezzano.music.spectrum:reset-spectrum *spectrum*)))
    (setf *playing-index* nil *auto-advance-p* nil)
    nil))

(defun update-track-metadata (path)
  (let ((playlist *playlist*))
    (when playlist
      (let ((index (playlist-find-path playlist path)))
        (when index
          (let* ((track (playlist-entry playlist index))
                 (voice *voice*)
                 (frames (and voice (ignore-errors (mixed:frame-count voice))))
                 (rate (and voice (ignore-errors (mixed:samplerate voice)))))
            (when (and (numberp frames) (numberp rate) (plusp rate))
              (setf (track-frames track) frames
                    (track-samplerate track) rate
                    (track-duration track) (float (/ frames rate))))))))))

(defun play-file (file &key repeat pcm-hook auto-advance)
  "Play a tracker module, MP3 or WAV file. PCM-HOOK receives a borrowed vector of
stereo s16le bytes, a starting byte offset and a byte count on the mixer thread."
  (let ((path (or (probe-file file) (error "Cannot open ~A" file))))
    (unless (supported-audio-path-p path)
      (error "Select a FLAC, WAV, MP3, MOD, XM, IT or S3M file."))
    (mezzano.supervisor:with-mutex (*controls*)
      (let ((token (incf *play-token*)))
        (setf *auto-advance-p* auto-advance
              *playing-index* nil)
        (stop-playback)
        (let ((harmony:*server* *player*))
          (unless *player*
            (harmony:make-simple-server :name "Music" :samplerate 44100
                                        :drain 'audio:drain :mixers '(:music))
            (setf *player* harmony:*server*))
          (apply-mixer-volume *player*)
          (ensure-spectrum)
          (let ((server *player*))
            (setf (audio:pcm-hook (harmony:segment :drain (harmony:segment :output server)))
                  #'dispatch-pcm
                  (harmony:paused-p server) nil
                  *user-pcm-hook* pcm-hook
                  *voice* (harmony:play path :mixer :music :repeat repeat
                                        :on-end (lambda (voice)
                                                  (declare (ignore voice))
                                                  (when (= token *play-token*)
                                                    (setf *finished* t
                                                          *track-ended* t)
                                                    (setf (harmony:paused-p server) t))))
                  *track* path
                  *finished* nil
                  *track-ended* nil)
            (when *spectrum*
              (mezzano.supervisor:with-mutex (*spectrum-lock*)
                (mezzano.music.spectrum:reset-spectrum *spectrum*)))
            (mixed:start server)
            (update-track-metadata path)
            *voice*))))))

(defun pause ()
  (mezzano.supervisor:with-mutex (*controls*)
    (when (and *voice* *player*)
      (setf (harmony:paused-p *player*) t))
    nil))

(defun resume ()
  (mezzano.supervisor:with-mutex (*controls*)
    (when (and *voice* *player* (not *finished*) (not *track-ended*))
      (when (radio-active-p)
        (mezzano.music.radio:flush-active-radio-ring))
      (setf (harmony:paused-p *player*) nil))
    nil))

(defun playback-state ()
  (cond ((null *voice*) :stopped)
        ((or *finished* *track-ended*) :finished)
        ((harmony:paused-p *player*) :paused)
        (t :playing)))

(defun toggle-pause ()
  (when (and *voice* *player* (not *finished*) (not *track-ended*))
    (if (harmony:paused-p *player*)
        (progn (resume) :resumed)
        (progn (pause) :paused))))

(defun play-playlist-index (index &key pcm-hook)
  "Select INDEX in the playlist and start playing it."
  (let* ((playlist (ensure-playlist))
         (track (playlist-entry playlist index)))
    (when track
      (playlist-select playlist index)
      (handler-case
          (let ((voice (play-file (track-path track)
                                  :repeat (eql (playlist-repeat playlist) :one)
                                  :pcm-hook pcm-hook
                                  :auto-advance t)))
            (setf *playing-index* index)
            voice)
        (error (condition)
          (setf *playing-index* nil *auto-advance-p* nil)
          (error condition))))))

(defun service-playback ()
  "Advance the playlist when the current track ended. Call from the UI timer."
  (when *track-ended*
    (let ((playlist *playlist*))
      (cond
        ((and playlist *auto-advance-p*)
         (let ((next (playlist-auto-advance playlist)))
           (if next
               (play-playlist-index next)
               (progn
                 (setf *track-ended* nil
                       *finished* t
                       *auto-advance-p* nil
                       *playing-index* nil)
                 nil))))
        (t (setf *track-ended* nil))))))

(defun next-track ()
  (let* ((playlist (ensure-playlist))
         (index (playlist-next playlist :wrap t)))
    (when index
      (play-playlist-index index))
    index))

(defun prev-track ()
  (let* ((playlist (ensure-playlist))
         (index (playlist-prev playlist :wrap t)))
    (when index
      (play-playlist-index index))
    index))

(defun playback-position ()
  "Return position frames, total frames and samplerate for the current voice."
  (let ((voice *voice*))
    (if voice
        (let ((total (ignore-errors (mixed:frame-count voice)))
              (rate (ignore-errors (mixed:samplerate voice)))
              (position (ignore-errors (mixed:frame-position voice))))
          (values (or position 0)
                  (or total 0)
                  (or rate 1)))
        (values 0 0 1))))

(defun seek-fraction (fraction)
  "Seek the current voice to FRACTION (0..1) of its duration, synchronized with Harmony mixer."
  (mezzano.supervisor:with-mutex (*controls*)
    (let ((voice *voice*)
          (server *player*))
      (when voice
        (let ((total (ignore-errors (mixed:frame-count voice))))
          (when (and (numberp total) (plusp total))
            (let ((frame (seek-target-frame fraction total)))
              (when frame
                (let ((was-paused (and server (harmony:paused-p server))))
                  (when server
                    (let ((harmony:*server* server))
                      (mixed:end server)))
                  (unwind-protect
                       (progn
                         (mixed:seek voice frame)
                         (when (or *finished* *track-ended*)
                           (setf *finished* nil
                                 *track-ended* nil
                                 was-paused nil)))
                    (when server
                      (let ((harmony:*server* server))
                        (setf (harmony:paused-p server) was-paused)
                        (apply-mixer-volume server)
                        (mixed:start server)))
                    (when *spectrum*
                      (mezzano.supervisor:with-mutex (*spectrum-lock*)
                        (mezzano.music.spectrum:reset-spectrum *spectrum*)))))
                frame))))))))

(defun seek-seconds (seconds)
  (multiple-value-bind (position total rate) (playback-position)
    (declare (ignore position))
    (when (and (numberp total) (plusp total) (numberp rate) (plusp rate))
      (seek-fraction (/ (* (float seconds) rate) total)))))

(defun copy-spectrum-levels (levels &optional peaks)
  "Lazily compute FFT on the UI thread if new PCM arrived, then copy bars into LEVELS/PEAKS."
  (let ((spec *spectrum*)
        (has-new nil))
    (when spec
      (mezzano.supervisor:with-mutex (*spectrum-lock*)
        (setf has-new (mezzano.music.spectrum:snapshot-ring spec)))
      (when has-new
        (mezzano.music.spectrum:compute-snapshot spec))
      (mezzano.music.spectrum:copy-spectrum spec levels peaks))))

(defun copy-raw-spectrum-bands (out24)
  "Copy latest 24 un-smoothed log-spaced 1024-pt FFT magnitudes into OUT24 (zero-cons)."
  (let ((spec *spectrum*))
    (mezzano.music.spectrum:copy-raw-bands spec out24)))

(defun copy-linear-spectrum-bands (out24)
  "Copy latest 24 un-smoothed linear RMS FFT magnitudes into OUT24 for Böck & Widmer SuperFlux (zero-cons)."
  (let ((spec *spectrum*))
    (mezzano.music.spectrum:copy-linear-bands spec out24)))

(defun decay-spectrum-levels ()
  (when *spectrum*
    (mezzano.supervisor:with-mutex (*spectrum-lock*)
      (mezzano.music.spectrum:decay-spectrum *spectrum*))))

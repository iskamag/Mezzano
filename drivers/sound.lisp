;;; The interface that all sound device drivers must conform to.

(defpackage :mezzano.driver.sound
  (:use :cl)
  (:local-nicknames (:sync :mezzano.sync)
                    (:sup :mezzano.supervisor))
  (:export #:sound-card
           #:register-sound-card
           #:unregister-sound-card
           #:sound-card-run
           #:sound-card-presence-event
           #:master-volume
           #:make-sound-output-sink
           #:sink-format
           #:sink-n-channels
           #:sink-sample-rate
           #:sink-volume
           #:output-sound
           #:flush-sink
           #:sink-buffered-frames
           #:sound-format-error))

(in-package :mezzano.driver.sound)

(defclass sound-card () ())

(defclass sound-output-sink ()
  ((%buffer :initarg :buffer :reader buffer)
   (%buffer-empty :initarg :buffer-empty :accessor buffer-empty)
   (%buffer-head :initarg :buffer-head :accessor buffer-head)
   (%buffer-tail :initarg :buffer-tail :accessor buffer-tail)
   (%format :initarg :format :reader sink-format)
   (%n-channels :initarg :n-channels :reader sink-n-channels)
   (%sample-rate :initarg :sample-rate :reader sink-sample-rate)
   (%volume :initarg :volume :accessor sink-volume)
   (%buffer-not-full :reader sink-not-full-event)
   ;; Resampler state
   (%resample-phase :initform 0 :accessor sink-resample-phase)
   (%resample-previous
    :initform (make-array 2 :element-type 'single-float
                            :initial-element 0.0f0)
    :accessor sink-resample-prev)
   (%resample-next
    :initform (make-array 2 :element-type 'single-float
                            :initial-element 0.0f0)
    :accessor sink-resample-next)))

(defmethod initialize-instance :after ((instance sound-output-sink) &key)
  (setf (slot-value instance '%buffer-not-full)
        (sup:make-event
         :name `(sink-not-full-event ,instance)
         :state t)))

(defmethod sync:get-object-event ((object sound-output-sink))
  (sink-not-full-event object))

(defmethod (setf sink-volume) :around (value (sink sound-output-sink))
  (check-type value single-float)
  (call-next-method))

(define-condition sound-format-error (simple-error)
  ((%format :initarg :format
            :reader sound-format-error-format)
   (%channels :initarg :channels
              :reader sound-format-error-channels)
   (%sample-rate :initarg :sample-rate
                 :reader sound-format-error-sample-rate)))

(defvar *cards* '())
(defvar *cards-lock* (sup:make-mutex "Sound cards lock"))

(defvar *sinks* '())
(defvar *sink-lock* (sup:make-mutex "Sound output sink lock"))
(defvar *sink-cvar* (sup:make-condition-variable "Sound output sink cvar"))
(defvar *sinks-present-event* (sup:make-event :name "Sound sinks present"))

(defvar *master-volume* 1.0)

(defun master-volume ()
  *master-volume*)

(defun (setf master-volume) (value)
  (check-type value single-float)
  (setf *master-volume* value))

(defun mix (dest source volume &key (start1 0) end1 (start2 0) end2)
  (unless end1 (setf end1 (length dest)))
  (unless end2 (setf end2 (length source)))
  (when (eql dest source)
    (setf source (subseq source start2 end2)
          end2 (- end2 start2)
          start2 0))
  (assert (<= 0 start1 end1 (length dest)))
  (assert (<= 0 start2 end2 (length source)))
  (check-type dest (simple-array single-float (*)))
  (check-type source (simple-array single-float (*)))
  (check-type volume single-float)
  (locally
      (declare (optimize speed (safety 0))
               (type (simple-array single-float (*)) dest source)
               (type fixnum start1 end1 start2 end2)
               (type single-float volume))
    (loop
       for i fixnum from start1 below end1
       for j fixnum from start2 below end2
       do
         (incf (aref dest i) (* (aref source j) volume))))
  dest)

(defun mix-out-of-sink (sink samples start end)
  (let* ((buffer (buffer sink))
         (buffer-size (length buffer))
         (total-copied 0))
    (when (buffer-empty sink)
      (return-from mix-out-of-sink 0))
    (when (eql (- end start) 0)
      (return-from mix-out-of-sink 0))
    (when (<= (buffer-tail sink) (buffer-head sink))
      ;; Tail behind head, copy from head to end of buffer.
      (let ((n-to-copy (min (- end start)
                            (- buffer-size (buffer-head sink)))))
        (unless (eql n-to-copy 0)
          (mix samples buffer
               (* *master-volume* (sink-volume sink))
               :start1 start
               :start2 (buffer-head sink)
               :end2 (+ (buffer-head sink) n-to-copy))
          (incf start n-to-copy)
          (incf total-copied n-to-copy)
          (setf (buffer-head sink) (rem (+ (buffer-head sink) n-to-copy)
                                        buffer-size)))))
    (when (> (buffer-tail sink) (buffer-head sink))
      ;; Head behind tail, copy from head to tail.
      (let ((n-to-copy (min (- end start)
                            (- (buffer-tail sink) (buffer-head sink)))))
        (unless (eql n-to-copy 0)
          (mix samples buffer
               (* *master-volume* (sink-volume sink))
               :start1 start
               :start2 (buffer-head sink)
               :end2 (+ (buffer-head sink) n-to-copy))
          (incf start n-to-copy)
          (incf total-copied n-to-copy)
          (setf (buffer-head sink) (rem (+ (buffer-head sink) n-to-copy)
                                        buffer-size)))))
    (setf (buffer-empty sink) (eql (buffer-head sink) (buffer-tail sink)))
    total-copied))

(defgeneric sound-card-run (card buffer-fill-callback))
(defgeneric sound-card-presence-event (card)
  (:method (card) nil))

(defun refill-sound-output-buffer (buffer start end)
  (check-type buffer (simple-array single-float (*)))
  (assert (<= 0 start end (length buffer)))
  (locally
      (declare (optimize speed (safety 0))
               (type (simple-array single-float (*)) buffer)
               (type fixnum start end))
    (fill buffer 0.0 :start start :end end))
  ;; TODO: Rework this so that the producer/consumer parts are
  ;; separate. Sound cards shouldn't need to take a lock at all along
  ;; this path. Consider some kind of MPSC queue maybe.
  (mezzano.supervisor:with-mutex (*sink-lock*)
    (when (endp *sinks*)
      (return-from refill-sound-output-buffer
        nil))
    (dolist (sink *sinks*)
      (mix-out-of-sink sink buffer start end)
      (setf (sup:event-state (sink-not-full-event sink)) t))
    (setf *sinks* (delete-if
                   (lambda (sink)
                     (buffer-empty sink))
                   *sinks*))
    (when (endp *sinks*)
      (setf (sup:event-state *sinks-present-event*) nil))
    (mezzano.supervisor:condition-notify *sink-cvar* t))
  t)

(defun sound-worker (device)
  (loop
     (sync:wait-for-objects *sinks-present-event*
                            (or (sound-card-presence-event device)
                                (sync:always-false-event)))
     ;; There are sinks. Start the card.
     (format t "Starting playback on ~S~%" device)
     (sound-card-run device 'refill-sound-output-buffer)
     (format t "Finished playback on ~S~%" device)))

(defun register-sound-card (device)
  (format t "Registered sound card ~S~%" device)
  (sup:with-mutex (*cards-lock*)
    (push device *cards*))
  (mezzano.supervisor:make-thread
   (lambda () (sound-worker device))
   :name (format nil "Sound worker for ~S" device)
   :priority :high))

(defun unregister-sound-card (device)
  (sup:with-mutex (*cards-lock*)
    (setf *cards* (remove device *cards*)))
  (values))

(defgeneric transcode (sink audio-format audio-buffer data-buffer
                       &key (start1 0) end1 (start2 0) end2))
(defgeneric elements-per-sample (audio-format))

(defmacro define-audio-transcoder (name (input-elements element-type) &body body)
  `(progn
     (defmethod transcode (sink (audio-format (eql ',name)) audio-buffer data-buffer &key (start1 0) end1 (start2 0) end2)
       (declare (optimize (speed 3) (safety 0) (debug 0))
                (type (simple-array single-float (*)) audio-buffer)
                (type (simple-array ,element-type (*)) data-buffer))
       (check-type data-buffer (simple-array ,element-type (*)))
       (check-type audio-buffer (simple-array single-float (*)))
       (setf end1 (or end1 (length audio-buffer)))
       (setf end2 (or end2 (length data-buffer)))
       (assert (<= 0 start1 end1 (length audio-buffer)))
       (assert (<= 0 start2 end2 (length data-buffer)))
       (let ((n-samples-written 0)
             (n-elements-read 0)
             (in-rate (sink-sample-rate sink))
             (out-rate 44100)
             (phase (sink-resample-phase sink))
             (next-samples (sink-resample-next sink))
             (prev-samples (sink-resample-prev sink)))
         (declare (type fixnum n-samples-written n-elements-read
                        in-rate out-rate phase
                        start1 end1 start2 end2)
                  (type (simple-array single-float (2))
                        next-samples prev-samples))
         (when (= in-rate out-rate)
           (let ((eps ,(length input-elements)))
             (declare (type fixnum eps))
             (loop while (and (< start1 end1)
                              (<= (+ start2 eps) end2))
                   do (setf (aref audio-buffer start1)
                            (let ,(loop for elt in input-elements
                                        collect `(,elt (prog1
                                                            (aref data-buffer start2)
                                                          (incf start2)
                                                          (incf n-elements-read))))
                              ,@body))
                      (incf start1)
                      (incf n-samples-written)))
           (return-from transcode (values n-samples-written n-elements-read)))
         (let ((eps ,(length input-elements)))
           (declare (type fixnum eps))
           (loop
             (when (> (+ start1 2) end1)
               (return))
             (when (> (+ start2 (* 2 eps)) end2)
               (return))
             ;; Resample audio
             (loop while (and (< phase out-rate)
                              (<= (+ start1 2) end1))
                   for f = (/ (float phase 0.0f0) out-rate)
                   do (loop for channel below 2
                            for next = (aref next-samples channel)
                            for prev = (aref prev-samples channel)
                            do (setf (aref audio-buffer start1)
                                     (+ prev (* f (- next prev))))
                               (incf start1)
                               (incf n-samples-written))
                      (incf phase in-rate))
             (when (>= phase out-rate)
               ;; Need to read a new stereo frame.
               (decf phase out-rate)
               ;; Swap the next/prev buffers so we don't have to copy new to old.
               (rotatef next-samples prev-samples)
               ;; TODO: This is where we can normalize channels
               ;; 1 channel should be replicated across the two
               ;; output channels, if more than 2 channels then
               ;; drop the excess.
               (loop for channel below 2
                     do (setf (aref next-samples channel)
                              (let ,(loop for elt in input-elements
                                          collect `(,elt (prog1
                                                              (aref data-buffer start2)
                                                            (incf start2)
                                                            (incf n-elements-read))))
                                ,@body))))))
         (setf (sink-resample-phase sink) phase
               (sink-resample-next sink) next-samples
               (sink-resample-prev sink) prev-samples)
         (values n-samples-written
                 n-elements-read)))
     (defmethod elements-per-sample ((audio-format (eql ',name)))
       ',(length input-elements))))

(define-audio-transcoder :pcm-single-float ((sample) single-float)
  sample)

(define-audio-transcoder :pcm-u8 ((octet) (unsigned-byte 8))
  (/ (float (- octet 128)) 128.0))

(defmethod transcode (sink (audio-format (eql :pcm-s16le)) audio-buffer data-buffer
                      &key (start1 0) end1 (start2 0) end2)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array single-float (*)) audio-buffer)
           (type (simple-array (unsigned-byte 8) (*)) data-buffer))
  (check-type data-buffer (simple-array (unsigned-byte 8) (*)))
  (check-type audio-buffer (simple-array single-float (*)))
  (setf end1 (or end1 (length audio-buffer)))
  (setf end2 (or end2 (length data-buffer)))
  (assert (<= 0 start1 end1 (length audio-buffer)))
  (assert (<= 0 start2 end2 (length data-buffer)))
  (let ((n-samples-written 0)
        (n-elements-read 0)
        (in-rate (sink-sample-rate sink))
        (out-rate 44100)
        (phase (sink-resample-phase sink))
        (next-samples (sink-resample-next sink))
        (prev-samples (sink-resample-prev sink))
        (scale #.(/ 1.0f0 32768.0f0)))
    (declare (type fixnum n-samples-written n-elements-read
                   in-rate out-rate phase
                   start1 end1 start2 end2)
             (type single-float scale)
             (type (simple-array single-float (2))
                   next-samples prev-samples))
    (when (= in-rate out-rate)
      (let* ((max-out-frames (ash (- end1 start1) -1))
             (max-in-frames (ash (- end2 start2) -2))
             (frames (if (< max-out-frames max-in-frames) max-out-frames max-in-frames))
             (count (ash frames 1)))
        (declare (type fixnum max-out-frames max-in-frames frames count))
        (dotimes (i count)
          (declare (type fixnum i))
          (let ((s (mezzano.internals::%%object-ref-signed-byte-16-unscaled data-buffer start2)))
            (declare (type fixnum s))
            (setf (aref audio-buffer start1) (* (float s 0.0f0) scale))
            (incf start1)
            (incf start2 2)))
        (return-from transcode (values count (ash count 1)))))
    (loop
      (when (> (+ start1 2) end1)
        (return))
      (when (> (+ start2 4) end2)
        (return))
      ;; Resample audio
      (loop while (and (< phase out-rate)
                       (<= (+ start1 2) end1))
            for f of-type single-float = (* (float phase 0.0f0) #.(/ 1.0f0 44100.0f0))
            do (loop for channel fixnum below 2
                     for next of-type single-float = (aref next-samples channel)
                     for prev of-type single-float = (aref prev-samples channel)
                     do (setf (aref audio-buffer start1)
                              (+ prev (* f (- next prev))))
                        (incf start1)
                        (incf n-samples-written))
               (incf phase in-rate))
      (when (>= phase out-rate)
        ;; Need to read a new stereo frame.
        (decf phase out-rate)
        (rotatef next-samples prev-samples)
        (loop for channel fixnum below 2
              do (let ((s (mezzano.internals::%%object-ref-signed-byte-16-unscaled data-buffer start2)))
                   (declare (type fixnum s))
                   (setf (aref next-samples channel) (* (float s 0.0f0) scale))
                   (incf start2 2)
                   (incf n-elements-read 2)))))
    (setf (sink-resample-phase sink) phase
          (sink-resample-next sink) next-samples
          (sink-resample-prev sink) prev-samples)
    (values n-samples-written
            n-elements-read)))

(defmethod elements-per-sample ((audio-format (eql :pcm-s16le)))
  2)

(defun make-sound-output-sink (&key
                                 (buffer-duration 0.2)
                                 buffer-size-in-samples
                                 (volume 1.0)
                                 (format :pcm-single-float)
                                 (channels 2)
                                 (sample-rate 44100))
  (unless (eql channels 2)
    (error 'sound-format-error
           :format format
           :channels channels
           :sample-rate sample-rate
           :format-control "Non-stereo sound formats not supported."))
  (make-instance 'sound-output-sink
                 :volume volume
                 :format format
                 :n-channels channels
                 :sample-rate sample-rate
                 :buffer (make-array (or buffer-size-in-samples
                                         (* (truncate (* 44100 buffer-duration))
                                            channels))
                                     :element-type 'single-float)
                 :buffer-empty t
                 :buffer-head 0
                 :buffer-tail 0))

;; FIXME: Verify we have a whole number of samples.
(defun copy-into-sink (sink samples start end)
  (let* ((buffer (buffer sink))
         (buffer-size (length buffer))
         (total-copied 0)
         (elements-consumed 0))
    (when (and (not (buffer-empty sink))
               (eql (buffer-head sink) (buffer-tail sink)))
      ;; Buffer is full.
      (return-from copy-into-sink
        (values 0 0)))
    (when (>= (buffer-tail sink) (buffer-head sink))
      ;; Head behind tail, copy to end of sink buffer.
      (let* ((available (- buffer-size (buffer-tail sink)))
             (n-to-copy (if (= (sink-sample-rate sink) 44100)
                            (min (truncate (- end start) (elements-per-sample (sink-format sink)))
                                 available)
                            available))
             (n-to-copy (logand n-to-copy -2)))
        (unless (eql n-to-copy 0)
          (multiple-value-bind (n-samples-sourced
                                n-elements-consumed)
              (transcode sink
                         (sink-format sink)
                         buffer samples
                         :start1 (buffer-tail sink)
                         :end1 (+ (buffer-tail sink) n-to-copy)
                         :start2 start
                         :end2 end)
            (incf start n-elements-consumed)
            (incf total-copied n-samples-sourced)
            (incf elements-consumed n-elements-consumed)
            (setf (buffer-tail sink) (rem (+ (buffer-tail sink) n-samples-sourced)
                                          buffer-size))
            (unless (eql n-samples-sourced 0)
              (setf (buffer-empty sink) nil))))))
    (when (< (buffer-tail sink) (buffer-head sink))
      ;; Tail behind head, copy to head.
      (let* ((available (- (buffer-head sink) (buffer-tail sink)))
             (n-to-copy (if (= (sink-sample-rate sink) 44100)
                            (min (truncate (- end start) (elements-per-sample (sink-format sink)))
                                 available)
                            available))
             (n-to-copy (logand n-to-copy -2)))
        (unless (eql n-to-copy 0)
          (multiple-value-bind (n-samples-sourced
                                n-elements-consumed)
              (transcode sink
                         (sink-format sink)
                         buffer samples
                         :start1 (buffer-tail sink)
                         :end1 (+ (buffer-tail sink) n-to-copy)
                         :start2 start
                         :end2 end)
            (incf start n-elements-consumed)
            (incf total-copied n-samples-sourced)
            (incf elements-consumed n-elements-consumed)
            (setf (buffer-tail sink) (rem (+ (buffer-tail sink) n-samples-sourced)
                                          buffer-size))
            (unless (eql n-samples-sourced 0)
              (setf (buffer-empty sink) nil))))))
    (values total-copied
            elements-consumed)))

(defun output-sound (samples sink &key (start 0) end (wait-p t))
  "Push SAMPLES into SINK. Returns the offset+1 of the last sample to be pushed.
Consumes all SAMPLES if WAIT-P is true, otherwise returns early if SINK is full."
  (check-type sink sound-output-sink)
  (check-type samples (array * (*)))
  (setf end (or end (length samples)))
  (assert (<= 0 start end (length samples)))
  (when (eql (- end start) 0)
    (return-from output-sound))
  (mezzano.supervisor:with-mutex (*sink-lock*)
    (let ((offset start))
      (loop
         ;; Fill the buffer first so we never publish an empty sink onto *SINKS*.
         (multiple-value-bind (total-samples-copied
                               total-elements-consumed)
             (copy-into-sink sink samples offset end)
           (incf offset total-elements-consumed)
           (when (and (not (buffer-empty sink))
                      (not (member sink *sinks*)))
             (setf (sup:event-state *sinks-present-event*) t)
             (push sink *sinks*))
           (when (not (eql total-samples-copied 0))
             (mezzano.supervisor:condition-notify *sink-cvar* t))
           (let ((full-p (and (not (buffer-empty sink))
                              (eql (buffer-tail sink) (buffer-head sink)))))
             (when full-p
               (setf (sup:event-state (sink-not-full-event sink)) nil))
             (when (or (not wait-p)
                       (>= offset end)
                       (and (eql total-samples-copied 0)
                            (eql total-elements-consumed 0)
                            (not full-p)))
               (return offset)))
           ;; Wait for the buffer to be consumed.
           (mezzano.supervisor:condition-wait *sink-cvar* *sink-lock*))))))

(defun flush-sink (sink)
  "Drop all samples in SINK's internal buffer, returning the number of samples dropped."
  (check-type sink sound-output-sink)
  (mezzano.supervisor:with-mutex (*sink-lock*)
    (if (buffer-empty sink)
        0
        (let* ((head (buffer-head sink))
               (tail (buffer-tail sink))
               (size (length (buffer sink)))
               (n-samples (if (>= head tail)
                              (+ (- size head) tail)
                              (- tail head))))
          (setf (buffer-head sink) 0
                (buffer-tail sink) 0
                (buffer-empty sink) t)
          (mezzano.supervisor:condition-notify *sink-cvar* t)
          (setf (sup:event-state (sink-not-full-event sink)) t)
          n-samples))))

(defun sink-buffered-frames (sink)
  "Return the number of frames currently buffered in SINK."
  (check-type sink sound-output-sink)
  (mezzano.supervisor:with-mutex (*sink-lock*)
    (if (buffer-empty sink)
        0
        (let ((head (buffer-head sink))
              (tail (buffer-tail sink))
              (size (length (buffer sink))))
          (/ (if (>= head tail)
                 (+ (- size head) tail)
                 (- tail head))
             ;; Two samples per frame, stereo.
             2)))))

(defun play-tone (frequency seconds &key (amplitude 0.5) (sample-rate 44100))
  "Play a sine wave at FREQUENCY Hz for SECONDS seconds, at AMPLITUDE (0..1).
For testing the driver. Blocks until the samples have been queued.
A frequency of 0 plays silence."
  (let* ((channels 2)
         (n-frames (truncate (* seconds sample-rate)))
         (n-samples (* n-frames channels))
         (sink (make-sound-output-sink :buffer-duration 0.2 :sample-rate sample-rate))
         (samples (make-array n-samples :element-type 'single-float))
         (phase-increment (/ (* 2.0f0 (float pi 0.0f0) frequency) sample-rate))
         (phase 0.0f0))
    (dotimes (i n-frames)
      (let ((v (* (float amplitude 0.0f0) (sin phase)))
            (base (* i 2)))
        (setf (aref samples base) v
              (aref samples (1+ base)) v))
      (incf phase phase-increment))
    (output-sound samples sink)))

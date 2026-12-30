;;; TCP
;;;
;;; Transmission Control Protocol - Protocol Specification (RFC 793 / RFC 9293)
;;; TCP Congestion Control (RFC 5681), RTO (RFC 6298), Window Scale (RFC 7323)

(in-package :mezzano.network.tcp)

(defconstant +tcp4-header-source-port+ 0)
(defconstant +tcp4-header-destination-port+ 2)
(defconstant +tcp4-header-sequence-number+ 4)
(defconstant +tcp4-header-acknowledgment-number+ 8)
(defconstant +tcp4-header-flags-and-data-offset+ 12)
(defconstant +tcp4-header-window-size+ 14)
(defconstant +tcp4-header-checksum+ 16)
(defconstant +tcp4-header-urgent-pointer+ 18)

(defconstant +tcp4-flag-fin+ #b00000001)
(defconstant +tcp4-flag-syn+ #b00000010)
(defconstant +tcp4-flag-rst+ #b00000100)
(defconstant +tcp4-flag-psh+ #b00001000)
(defconstant +tcp4-flag-ack+ #b00010000)
(defconstant +tcp4-flag-urg+ #b00100000)
(defconstant +tcp4-flag-ece+ #b01000000)
(defconstant +tcp4-flag-cwr+ #b10000000)

;;; TCP Option kinds.
(defconstant +tcp-opt-eol+ 0)
(defconstant +tcp-opt-nop+ 1)
(defconstant +tcp-opt-mss+ 2)
(defconstant +tcp-opt-wscale+ 3)

(defconstant +tcp-default-mss+ 1460)
(defconstant +tcp-omitted-mss+ 536)
(defconstant +tcp-min-mss+ 88)
(defconstant +tcp-rcv-wscale+ 4)
(defconstant +tcp-max-unordered+ 256)
(defconstant +tcp-ack-coalesce-segments+ 4)
(defconstant +tcp-max-cwnd+ (* 4 1024 1024))

;; DEFPARAMETER, not DEFCONSTANT, due to cross-compiler constraints.
(defparameter +ip-wildcard+ (mezzano.network.ip:make-ipv4-address "0.0.0.0"))
(defconstant +port-wildcard+ 0)

(defparameter *tcp-connect-timeout* 10)
(defparameter *tcp-initial-retransmit-time* 1.0)
(defparameter *minimum-rto* 0.2) ;; in seconds
(defparameter *maximum-rto* 60.0) ;; in seconds
(defparameter *tcp-max-retransmits* 12)

;; Receive buffer size advertised (scaled via RFC 7323 when peer supports WSCALE,
;; clamped to 65535 when unscaled).
(defparameter *initial-window-size* 262144)

(defparameter *netmangler-force-local-retransmit* nil
  "If true, then all data segments will be initially dropped
and forced to be sent from the retransmit queue.")
(defparameter *netmangler-iss* nil
  "Force the ISS to this value.
Set to a value near 2^32 to test SND sequence number wrapping.")

(defvar *tcp-connections* nil)
(defvar *tcp-connection-lock* (mezzano.supervisor:make-mutex "TCP connection list"))
(defvar *tcp-listeners* nil)
(defvar *tcp-listener-lock* (mezzano.supervisor:make-mutex "TCP listener list"))
(defvar *tcp-bad-checksum-count* 0)

;; Only accessed from *network-serial-queue*, no extra locking needed.
(defvar *pending-ack-connections* '())

(deftype tcp-connection-state ()
  "Possible states that a TCP connection can have."
  '(member
    :closed
    :syn-sent
    :syn-received
    :established
    :close-wait
    :last-ack
    :fin-wait-1
    :fin-wait-2
    :closing))

(deftype tcp-port-number ()
  '(unsigned-byte 16))

(deftype tcp-sequence-number ()
  '(unsigned-byte 32))

(declaim (inline +u32 -u32 seq< seq<= seq> seq>=))
(defun +u32 (x y)
  (logand (+ x y) #xFFFFFFFF))

(defun -u32 (x y)
  (logand (- x y) #xFFFFFFFF))

(defun seq< (a b)
  (logbitp 31 (-u32 a b)))

(defun seq<= (a b)
  (or (eql a b) (seq< a b)))

(defun seq> (a b)
  (seq< b a))

(defun seq>= (a b)
  (seq<= b a))

;;; Listeners.

(defclass tcp-listener ()
  ((local-port :reader tcp-listener-local-port
               :initarg :local-port
               :type tcp-port-number)
   (local-ip :reader tcp-listener-local-ip
             :initarg :local-ip
             :type mezzano.network.ip::ipv4-address)
   (lock :reader tcp-listener-lock
         :initform (mezzano.supervisor:make-mutex "TCP listener"))
   (closed-p :accessor tcp-listener-closed-p
             :initform nil)
   (pending-connections :reader tcp-listener-pending-connections
                        :initarg :pending-connections
                        :type hash-table)
   (connections :reader tcp-listener-connections
                :initarg :connections
                :type mezzano.sync:mailbox)
   (n-pending-connections :accessor tcp-listener-n-pending-connections
                          :initarg :n-pending-connections
                          :type integer)
   (backlog :reader tcp-listener-backlog
            :initarg :backlog))
  (:default-initargs :n-pending-connections 0))

(defmethod mezzano.sync:get-object-event ((object tcp-listener))
  (mezzano.sync:get-object-event (tcp-listener-connections object)))

(defmethod mezzano.network:local-endpoint ((object tcp-listener))
  (values (tcp-listener-local-ip object)
          (tcp-listener-local-port object)))

(defmethod print-object ((instance tcp-listener) stream)
  (print-unreadable-object (instance stream :type t :identity t)
    (format stream "~A:~A"
            (tcp-listener-local-ip instance)
            (tcp-listener-local-port instance))))

(defun get-tcp-listener-without-lock (local-ip local-port)
  (dolist (listener *tcp-listeners*)
    (when (and (or (mezzano.network.ip:address-equal
                    (tcp-listener-local-ip listener) local-ip)
                   (mezzano.network.ip:address-equal
                    (tcp-listener-local-ip listener) +ip-wildcard+))
               (eql (tcp-listener-local-port listener) local-port))
      (return listener))))

(defun get-tcp-listener (local-ip local-port)
  (mezzano.supervisor:with-mutex (*tcp-listener-lock*)
    (get-tcp-listener-without-lock local-ip local-port)))

(defun tcp-listen (local-host local-port &key backlog)
  (let* ((local-ip (mezzano.network:resolve-address local-host))
         (source-address (if (mezzano.network.ip:address-equal local-ip +ip-wildcard+)
                             +ip-wildcard+
                             (mezzano.network.ip:ipv4-interface-address
                              (nth-value 1 (mezzano.network.ip:ipv4-route local-ip))))))
    (mezzano.supervisor:with-mutex (*tcp-listener-lock*)
      (let* ((local-port (cond ((eql local-port +port-wildcard+)
                                (loop :for local-port := (+ (random 32768) 32768)
                                      :unless (get-tcp-listener-without-lock source-address local-port)
                                      :do (return local-port)))
                               ((get-tcp-listener-without-lock source-address local-port)
                                (error "Server already listening on port ~D" local-port))
                               (t
                                local-port)))
             (listener (make-instance 'tcp-listener
                                      :pending-connections (make-hash-table :test 'equalp :synchronized t)
                                      :connections (mezzano.sync:make-mailbox
                                                    :name "TCP Listener")
                                      :backlog backlog
                                      :local-port local-port
                                      :local-ip source-address)))
        (push listener *tcp-listeners*)
        listener))))

(defun tcp-accept (listener &key (wait-p t) element-type external-format)
  (let ((connection (mezzano.sync:mailbox-receive
                     (tcp-listener-connections listener)
                     :wait-p wait-p)))
    (cond (connection
           (when (tcp-listener-backlog listener)
             (mezzano.supervisor:with-mutex ((tcp-listener-lock listener))
               (when (plusp (tcp-listener-n-pending-connections listener))
                 (decf (tcp-listener-n-pending-connections listener)))))
           (tcp4-accept-connection connection :element-type element-type :external-format external-format))
          (t
           nil))))

(defun close-tcp-listener (listener)
  (mezzano.supervisor:with-mutex (*tcp-listener-lock*)
    (setf *tcp-listeners* (remove listener *tcp-listeners*)))
  (let ((pending '()))
    (mezzano.supervisor:with-mutex ((tcp-listener-lock listener))
      (setf (tcp-listener-closed-p listener) t
            (tcp-listener-n-pending-connections listener) 0)
      (maphash (lambda (k v)
                 (declare (ignore k))
                 (push v pending))
               (tcp-listener-pending-connections listener))
      (clrhash (tcp-listener-pending-connections listener)))
    (dolist (connection pending)
      (with-tcp-connection-locked connection
        (setf (tcp-connection-listener connection) nil)
        (abort-connection connection))))
  (dolist (connection (mezzano.sync:mailbox-flush (tcp-listener-connections listener)))
    (with-tcp-connection-locked connection
      (abort-connection connection))))

;;; Connections.

(defclass tcp-connection ()
  ((%state :accessor tcp-connection-state
           :initarg :state
           :type tcp-connection-state)
   (%local-port :reader tcp-connection-local-port
                :initarg :local-port
                :type tcp-port-number)
   (%local-ip :reader tcp-connection-local-ip
              :initarg :local-ip
              :type mezzano.network.ip::ipv4-address)
   (%remote-port :reader tcp-connection-remote-port
                 :initarg :remote-port
                 :type tcp-port-number)
   (%remote-ip :reader tcp-connection-remote-ip
               :initarg :remote-ip
               :type mezzano.network.ip::ipv4-address)
   (%snd.nxt :accessor tcp-connection-snd.nxt
             :initarg :snd.nxt
             :type tcp-sequence-number)
   (%snd.una :accessor tcp-connection-snd.una
             :initarg :snd.una
             :type tcp-sequence-number)
   (%snd.wnd :accessor tcp-connection-snd.wnd
             :initarg :snd.wnd)
   (%snd.wl1 :accessor tcp-connection-snd.wl1 :initform nil)
   (%snd.wl2 :accessor tcp-connection-snd.wl2 :initform nil)
   (%snd.wscale :accessor tcp-connection-snd.wscale :initform 0)
   (%rcv.nxt :accessor tcp-connection-rcv.nxt
             :initarg :rcv.nxt
             :type tcp-sequence-number)
   (%rcv.wnd :accessor tcp-connection-rcv.wnd :initarg :rcv.wnd)
   (%rcv.adv :accessor tcp-connection-rcv.adv :initform nil)
   (%rcv.wscale :accessor tcp-connection-rcv.wscale :initform 0)
   (%wscale-enabled-p :accessor tcp-connection-wscale-enabled-p :initform nil)
   (%max-rcv-buf :accessor tcp-connection-max-rcv-buf :initarg :max-rcv-buf)
   (%last-advertised-wnd :accessor tcp-connection-last-advertised-wnd :initform 65535)
   (%max-seg-size :accessor tcp-connection-max-seg-size :initarg :max-seg-size)
   (%cwnd :accessor tcp-connection-cwnd :initarg :cwnd)
   (%ssthresh :accessor tcp-connection-ssthresh :initarg :ssthresh)
   (%dup-ack-count :accessor tcp-connection-dup-ack-count :initform 0)
   (%in-fast-recovery-p :accessor tcp-connection-in-fast-recovery-p :initform nil)
   (%recover-seq :accessor tcp-connection-recover-seq :initform 0)
   (%rtx-count :accessor tcp-connection-rtx-count :initform 0)
   (%persist-mode-p :accessor tcp-connection-persist-mode-p :initform nil)
   (%rx-data :accessor tcp-connection-rx-data :initform '())
   (%rx-data-tail :accessor tcp-connection-rx-data-tail :initform nil)
   (%rx-queued-bytes :accessor tcp-connection-rx-queued-bytes :initform 0)
   (%rx-fin-seq :accessor tcp-connection-rx-fin-seq :initform nil)
   ;; Protected by %lock.
   (%rx-data-unordered :reader tcp-connection-rx-data-unordered
                       :initform (make-hash-table))
   (%unacked-segments :accessor tcp-connection-unacked-segments :initform 0)
   (%ack-pending-p :accessor tcp-connection-ack-pending-p :initform nil)
   (%listener :accessor tcp-connection-listener :initarg :listener :initform nil)
   (%last-ack-time :accessor tcp-connection-last-ack-time :initarg :last-ack-time)
   (%rtt-seq :accessor tcp-connection-rtt-seq :initform nil)
   (%srtt :accessor tcp-connection-srtt :initarg :srtt)
   (%rttvar :accessor tcp-connection-rttvar :initarg :rttvar)
   (%rto :accessor tcp-connection-rto :initarg :rto)
   (%retransmit-queue :accessor tcp-connection-retransmit-queue :initform '())
   (%retransmit-queue-tail :accessor tcp-connection-retransmit-queue-tail :initform nil)
   (%lock :reader tcp-connection-lock)
   ;; True when the connection attempt has succeeded or failed.
   (%connect-complete-event :reader tcp-connection-connected-event)
   ;; True when there's data to read (or a terminal outcome is reached).
   (%receive-event :reader tcp-connection-receive-event)
   ;; True when data can be written (or a terminal outcome is reached).
   (%send-event :reader tcp-connection-send-event)
   (%pending-error :accessor tcp-connection-pending-error :initform nil)
   (%retransmit-timer :reader tcp-connection-retransmit-timer)
   (%retransmit-source :reader tcp-connection-retransmit-source)
   (%timeout-timer :reader tcp-connection-timeout-timer)
   (%timeout-source :reader tcp-connection-timeout-source)
   (%timeout :initarg :timeout :reader tcp-connection-timeout)
   (%boot-id :reader tcp-connection-boot-id
             :initarg :boot-id))
  (:default-initargs
   :max-seg-size +tcp-default-mss+
   :snd.wnd 65535
   :max-rcv-buf *initial-window-size*
   :cwnd (* 10 +tcp-default-mss+)
   :ssthresh (* 1024 1024)
   :last-ack-time nil
   :srtt nil
   :rttvar nil
   :rto *tcp-initial-retransmit-time*
   :boot-id nil
   :timeout nil))

(defun (setf tcp-connection-timeout) (timeout connection)
  (with-tcp-connection-locked connection
    (setf (slot-value connection '%timeout) timeout)
    (update-timeout-timer connection)))

(defun arm-retransmit-timer (connection)
  (mezzano.supervisor:timer-arm (tcp-connection-rto connection)
                                (tcp-connection-retransmit-timer connection))
  (values))

(defun disarm-retransmit-timer (connection)
  (mezzano.supervisor:timer-disarm (tcp-connection-retransmit-timer connection))
  (values))

;;; O(1) queue helpers.

(defun enqueue-rx-data (connection entry byte-count)
  (let ((node (list entry)))
    (cond ((tcp-connection-rx-data-tail connection)
           (setf (cdr (tcp-connection-rx-data-tail connection)) node
                 (tcp-connection-rx-data-tail connection) node))
          (t
           (setf (tcp-connection-rx-data connection) node
                 (tcp-connection-rx-data-tail connection) node)))
    (incf (tcp-connection-rx-queued-bytes connection) byte-count)))

(defun dequeue-rx-data (connection)
  (let ((entry (pop (tcp-connection-rx-data connection))))
    (when (null (tcp-connection-rx-data connection))
      (setf (tcp-connection-rx-data-tail connection) nil))
    entry))

;; Retransmit entry layout: (seq data psh-p fin-p)
(defun enqueue-retransmit (connection seq data &key psh-p fin-p)
  (let ((node (list (list seq data psh-p fin-p))))
    (cond ((tcp-connection-retransmit-queue-tail connection)
           (setf (cdr (tcp-connection-retransmit-queue-tail connection)) node
                 (tcp-connection-retransmit-queue-tail connection) node))
          (t
           (setf (tcp-connection-retransmit-queue connection) node
                 (tcp-connection-retransmit-queue-tail connection) node)))))

(defun pop-retransmit (connection)
  (let ((entry (pop (tcp-connection-retransmit-queue connection))))
    (when (null (tcp-connection-retransmit-queue connection))
      (setf (tcp-connection-retransmit-queue-tail connection) nil))
    entry))

;;; Window & congestion helpers.

(defun tcp-accept-window (connection)
  "Return the right-edge receive window size we MUST accept without shrinking
our previously advertised right edge (RFC 1122 §4.2.2.16)."
  (let* ((max-buf (if (tcp-connection-wscale-enabled-p connection)
                      (tcp-connection-max-rcv-buf connection)
                      (min 65535 (tcp-connection-max-rcv-buf connection))))
         (free (max 0 (- max-buf (tcp-connection-rx-queued-bytes connection))))
         (rcv.nxt (tcp-connection-rcv.nxt connection))
         (rcv.adv (tcp-connection-rcv.adv connection))
         (adv-rem (if (and rcv.adv (seq> rcv.adv rcv.nxt))
                      (-u32 rcv.adv rcv.nxt)
                      0)))
    (max free adv-rem)))

(defun tcp-compute-advertised-window (connection)
  "Compute (VALUES header-window-u16 actual-window-bytes) for non-SYN segments,
avoiding receiver Silly Window Syndrome while never shrinking RCV.ADV."
  (let* ((max-buf (if (tcp-connection-wscale-enabled-p connection)
                      (tcp-connection-max-rcv-buf connection)
                      (min 65535 (tcp-connection-max-rcv-buf connection))))
         (free (max 0 (- max-buf (tcp-connection-rx-queued-bytes connection))))
         (mss (tcp-connection-max-seg-size connection))
         (rcv.nxt (tcp-connection-rcv.nxt connection))
         (rcv.adv (tcp-connection-rcv.adv connection))
         (adv-rem (if (and rcv.adv (seq> rcv.adv rcv.nxt))
                      (-u32 rcv.adv rcv.nxt)
                      0)))
    ;; Receiver Silly Window Syndrome avoidance (RFC 1122): don't advertise a tiny
    ;; fresh opening, but never shrink below what was already advertised (adv-rem).
    (when (and (< free (min mss (truncate max-buf 2)))
               (plusp (tcp-connection-rx-queued-bytes connection)))
      (setf free 0))
    (setf free (max free adv-rem))
    (cond ((tcp-connection-wscale-enabled-p connection)
           (let* ((shift (tcp-connection-rcv.wscale connection))
                  (hdr (min 65535 (ash free (- shift))))
                  (actual (ash hdr shift)))
             ;; Ensure scaled truncation never shrinks below adv-rem when adv-rem > 0.
             (when (and (< actual adv-rem) (< hdr 65535))
               (incf hdr)
               (setf actual (ash hdr shift)))
             (values hdr actual)))
          (t
           (let ((hdr (min 65535 free)))
             (values hdr hdr))))))

(defun tcp-in-flight-bytes (connection)
  (-u32 (tcp-connection-snd.nxt connection)
        (tcp-connection-snd.una connection)))

(defun tcp-available-send-window (connection)
  (let* ((eff-wnd (min (tcp-connection-snd.wnd connection)
                       (tcp-connection-cwnd connection)))
         (in-flight (tcp-in-flight-bytes connection)))
    (max 0 (- eff-wnd in-flight))))

(defun update-send-event (connection)
  (let* ((avail (tcp-available-send-window connection))
         (mss (tcp-connection-max-seg-size connection))
         (in-flight (tcp-in-flight-bytes connection))
         (ready (or (not (member (tcp-connection-state connection) '(:established :close-wait)))
                    (not (null (tcp-connection-pending-error connection)))
                    (>= avail mss)
                    (and (plusp avail) (zerop in-flight)))))
    (setf (sync:event-state (tcp-connection-send-event connection)) ready)))

(defun maybe-need-window-update-p (connection)
  (when (connection-may-have-additional-data-p connection)
    (multiple-value-bind (hdr actual)
        (tcp-compute-advertised-window connection)
      (declare (ignore hdr))
      (let* ((last-adv (tcp-connection-last-advertised-wnd connection))
             (mss (tcp-connection-max-seg-size connection))
             (max-buf (if (tcp-connection-wscale-enabled-p connection)
                          (tcp-connection-max-rcv-buf connection)
                          (min 65535 (tcp-connection-max-rcv-buf connection))))
             (threshold (max (* 2 mss) (truncate max-buf 4))))
        (or (and (< last-adv mss) (>= actual mss))
            (>= (- actual last-adv) threshold))))))

;;; TCP option encoding and parsing.

(defun make-syn-options (mss include-wscale-p wscale)
  (cond (include-wscale-p
         (let ((opts (make-array 8 :element-type '(unsigned-byte 8))))
           (setf (aref opts 0) +tcp-opt-mss+
                 (aref opts 1) 4
                 (ub16ref/be opts 2) mss
                 (aref opts 4) +tcp-opt-nop+
                 (aref opts 5) +tcp-opt-wscale+
                 (aref opts 6) 3
                 (aref opts 7) wscale)
           opts))
        (t
         (let ((opts (make-array 4 :element-type '(unsigned-byte 8))))
           (setf (aref opts 0) +tcp-opt-mss+
                 (aref opts 1) 4
                 (ub16ref/be opts 2) mss)
           opts))))

(defun parse-tcp-options (packet start header-length)
  "Parse MSS and Window Scale options from a TCP header.
Returns (VALUES mss wscale-or-nil)."
  (let ((pos (+ start 20))
        (opt-end (+ start header-length))
        (mss nil)
        (wscale nil))
    (loop while (< pos opt-end) do
      (let ((kind (aref packet pos)))
        (cond ((eql kind +tcp-opt-eol+)
               (return))
              ((eql kind +tcp-opt-nop+)
               (incf pos))
              (t
               (when (>= (1+ pos) opt-end)
                 (return))
               (let ((len (aref packet (1+ pos))))
                 (when (or (< len 2) (> (+ pos len) opt-end))
                   (return))
                 (cond ((and (eql kind +tcp-opt-mss+) (eql len 4))
                        (setf mss (ub16ref/be packet (+ pos 2))))
                       ((and (eql kind +tcp-opt-wscale+) (eql len 3))
                        (setf wscale (min 14 (aref packet (+ pos 2))))))
                 (incf pos len))))))
    (values mss wscale)))

;;; Retransmit & timeout handlers.

(defun retransmit-timer-handler (connection)
  (when (not (mezzano.supervisor:timer-expired-p
              (tcp-connection-retransmit-timer connection)))
    (return-from retransmit-timer-handler))
  (mezzano.supervisor:with-mutex ((tcp-connection-lock connection))
    (mezzano.supervisor:timer-disarm (tcp-connection-retransmit-timer connection))
    (when (eql (tcp-connection-state connection) :closed)
      (return-from retransmit-timer-handler))
    (let* ((state (tcp-connection-state connection))
           (persist-p (and (member state '(:established :close-wait))
                           (endp (tcp-connection-retransmit-queue connection))
                           (zerop (tcp-connection-snd.wnd connection)))))
      (cond (persist-p
             ;; RFC 1122 §4.2.2.17: zero-window persist probes MUST NOT abort a live peer.
             (setf (tcp-connection-rto connection)
                   (min *maximum-rto* (* 2.0 (tcp-connection-rto connection))))
             (tcp4-send-packet connection
                               (-u32 (tcp-connection-snd.nxt connection) 1)
                               (tcp-connection-rcv.nxt connection)
                               nil
                               :ack-p t)
             (when (not (eql (tcp-connection-state connection) :closed))
               (arm-retransmit-timer connection))
             (return-from retransmit-timer-handler))
            ((and (member state '(:established :close-wait :fin-wait-1 :fin-wait-2 :last-ack :closing))
                  (endp (tcp-connection-retransmit-queue connection)))
             ;; Spurious wakeup after queue emptied and window reopened.
             (setf (tcp-connection-persist-mode-p connection) nil)
             (return-from retransmit-timer-handler)))
      (incf (tcp-connection-rtx-count connection))
      (let ((max-rtx (if (eql state :syn-received) 5 *tcp-max-retransmits*)))
        (when (> (tcp-connection-rtx-count connection) max-rtx)
          (setf (tcp-connection-pending-error connection)
                (make-condition 'connection-timed-out
                                :host (tcp-connection-remote-ip connection)
                                :port (tcp-connection-remote-port connection)))
          (detach-tcp-connection connection)
          (return-from retransmit-timer-handler)))
      (setf (tcp-connection-rto connection)
            (min *maximum-rto* (* 2.0 (tcp-connection-rto connection))))
      (ecase state
        (:syn-sent
         (let ((seq (-u32 (tcp-connection-snd.nxt connection) 1)))
           (tcp4-send-packet connection seq 0 nil
                             :ack-p nil :syn-p t
                             :options (make-syn-options +tcp-default-mss+ t +tcp-rcv-wscale+))
           (when (not (eql (tcp-connection-state connection) :closed))
             (arm-retransmit-timer connection))))
        (:syn-received
         (let ((seq (tcp-connection-snd.una connection)))
           (tcp4-send-packet connection seq (tcp-connection-rcv.nxt connection) nil
                             :ack-p t :syn-p t
                             :options (make-syn-options +tcp-default-mss+
                                                        (tcp-connection-wscale-enabled-p connection)
                                                        +tcp-rcv-wscale+))
           (when (not (eql (tcp-connection-state connection) :closed))
             (arm-retransmit-timer connection))))
        ((:established
          :close-wait
          :last-ack
          :fin-wait-1
          :fin-wait-2
          :closing)
         (let ((entry (first (tcp-connection-retransmit-queue connection)))
               (mss (tcp-connection-max-seg-size connection)))
           (when entry
             ;; RTO congestion collapse (RFC 5681).
             (setf (tcp-connection-ssthresh connection)
                   (max (* 2 mss) (truncate (tcp-in-flight-bytes connection) 2))
                   (tcp-connection-cwnd connection) mss
                   (tcp-connection-dup-ack-count connection) 0
                   (tcp-connection-in-fast-recovery-p connection) nil
                   ;; Karn's algorithm: skip RTT sample on retransmitted segment.
                   (tcp-connection-last-ack-time connection) nil)
             (tcp4-send-packet connection
                               (first entry)
                               (tcp-connection-rcv.nxt connection)
                               (second entry)
                               :psh-p (third entry)
                               :fin-p (fourth entry))
             (when (not (eql (tcp-connection-state connection) :closed))
               (arm-retransmit-timer connection)))))))))

(defun arm-timeout-timer (seconds connection)
  (mezzano.supervisor:timer-arm seconds
                                (tcp-connection-timeout-timer connection))
  (values))

(defun disarm-timeout-timer (connection)
  (mezzano.supervisor:timer-disarm (tcp-connection-timeout-timer connection))
  (values))

(defun timeout-timer-handler (connection)
  (when (not (mezzano.supervisor:timer-expired-p
              (tcp-connection-timeout-timer connection)))
    (return-from timeout-timer-handler))
  (mezzano.supervisor:with-mutex ((tcp-connection-lock connection))
    (mezzano.supervisor:timer-disarm (tcp-connection-timeout-timer connection))
    (setf (tcp-connection-pending-error connection)
          (make-condition 'connection-timed-out
                          :host (tcp-connection-remote-ip connection)
                          :port (tcp-connection-remote-port connection)))
    ;; Wake blocked readers and writers immediately on idle timeout.
    (setf (sync:event-state (tcp-connection-receive-event connection)) t)
    (update-send-event connection)
    (case (tcp-connection-state connection)
      (:syn-sent
       (detach-tcp-connection connection))
      (:closed)
      (t
       (close-connection connection :errors-escape nil)))))

(defmethod initialize-instance :after ((instance tcp-connection) &key)
  (setf (slot-value instance '%lock) (mezzano.supervisor:make-mutex instance)
        (slot-value instance '%connect-complete-event) (sync:make-event
                                                        :name `(:connect-complete ,instance))
        (slot-value instance '%receive-event) (sync:make-event
                                               :name `(:data-available ,instance))
        (slot-value instance '%send-event) (sync:make-event
                                            :name `(:send-ready ,instance)
                                            :state t)
        (slot-value instance '%retransmit-timer) (mezzano.supervisor:make-timer
                                                  :name `(:tcp-retransmit ,instance))
        (slot-value instance '%timeout-timer) (mezzano.supervisor:make-timer
                                               :name `(:tcp-timeout ,instance)))
  (setf (slot-value instance '%retransmit-source)
        (mezzano.sync.dispatch:make-source (tcp-connection-retransmit-timer instance)
                                           (lambda ()
                                             (retransmit-timer-handler instance))
                                           :target net::*network-serial-queue*))
  (setf (slot-value instance '%timeout-source)
        (mezzano.sync.dispatch:make-source (tcp-connection-timeout-timer instance)
                                           (lambda ()
                                             (timeout-timer-handler instance))
                                           :target net::*network-serial-queue*)))

(defmethod print-object ((instance tcp-connection) stream)
  (print-unreadable-object (instance stream :type t :identity t)
    (format stream "~A :local ~A:~A :remote ~A:~A"
            (tcp-connection-state instance)
            (tcp-connection-local-ip instance)
            (tcp-connection-local-port instance)
            (tcp-connection-remote-ip instance)
            (tcp-connection-remote-port instance))))

(defmacro with-tcp-connection-locked (connection &body body)
  `(mezzano.supervisor:with-mutex ((tcp-connection-lock ,connection) :resignal-errors t)
     ,@body))

(defun get-tcp-connection (remote-ip remote-port local-ip local-port)
  (let ((remote-int (mezzano.network.ip::ipv4-address-address remote-ip))
        (local-int (mezzano.network.ip::ipv4-address-address local-ip)))
    (mezzano.supervisor:with-mutex (*tcp-connection-lock*)
      (dolist (connection *tcp-connections*)
        (when (and (eql (tcp-connection-remote-port connection) remote-port)
                   (eql (tcp-connection-local-port connection) local-port)
                   (eql (mezzano.network.ip::ipv4-address-address (tcp-connection-remote-ip connection))
                        remote-int)
                   (eql (mezzano.network.ip::ipv4-address-address (tcp-connection-local-ip connection))
                        local-int))
          (return connection))))))

;;; Batched ACK flushing (runs on *network-serial-queue* at end of RX drain batch).

(defun schedule-deferred-ack (connection)
  (when (not (tcp-connection-ack-pending-p connection))
    (setf (tcp-connection-ack-pending-p connection) t)
    (push connection *pending-ack-connections*)))

(defun flush-pending-acks ()
  (let ((conns *pending-ack-connections*))
    (when conns
      (setf *pending-ack-connections* '())
      (dolist (connection conns)
        (mezzano.supervisor:with-mutex ((tcp-connection-lock connection))
          (when (and (tcp-connection-ack-pending-p connection)
                     (not (eql (tcp-connection-state connection) :closed)))
            (setf (tcp-connection-ack-pending-p connection) nil
                  (tcp-connection-unacked-segments connection) 0)
            (tcp4-send-packet connection
                              (tcp-connection-snd.nxt connection)
                              (tcp-connection-rcv.nxt connection)
                              nil
                              :ack-p t)))))))

;;; IPv4 -> TCP dispatch.

(defun valid-tcp-remote-ip-p (ip-int)
  (let ((top (ash ip-int -24)))
    (and (not (eql top 0))
         (< top 224)
         (not (eql ip-int #xFFFFFFFF)))))

(defmethod mezzano.network.ip:ipv4-receive ((protocol (eql mezzano.network.ip:+ip-protocol-tcp+)) packet local-ip remote-ip start end)
  (let ((seg-len (- end start))
        (local-int (mezzano.network.ip::ipv4-address-address local-ip))
        (remote-int (mezzano.network.ip::ipv4-address-address remote-ip)))
    (when (or (< seg-len 20)
              ;; RFC 1122 / RFC 9293: TCP is strictly unicast-to-unicast.
              (not (mezzano.network.ip::ipv4-unicast-local-address-p local-int))
              (not (valid-tcp-remote-ip-p remote-int)))
      (return-from mezzano.network.ip:ipv4-receive nil))
    (let ((header-length (tcp-packet-header-length packet start end)))
      (when (or (< header-length 20)
                (> header-length seg-len))
        (return-from mezzano.network.ip:ipv4-receive nil))
      ;; Verify TCP checksum.
      (let* ((pseudo (compute-ip-pseudo-header-partial-checksum
                      remote-int
                      local-int
                      mezzano.network.ip:+ip-protocol-tcp+
                      seg-len))
             (csum (mezzano.network.ip:compute-ip-checksum packet start end pseudo)))
        (when (not (zerop csum))
          (incf *tcp-bad-checksum-count*)
          (return-from mezzano.network.ip:ipv4-receive nil)))
      (let* ((remote-port (ub16ref/be packet (+ start +tcp4-header-source-port+)))
             (local-port (ub16ref/be packet (+ start +tcp4-header-destination-port+)))
             (flags (ldb (byte 12 0)
                         (ub16ref/be packet (+ start +tcp4-header-flags-and-data-offset+))))
             (connection (get-tcp-connection remote-ip remote-port local-ip local-port))
             (listener (and (not connection) (get-tcp-listener local-ip local-port))))
        (cond (connection
               (tcp4-connection-receive connection packet start end
                                        (tcp-connection-listener connection)))
              ;; Passive open on matching listener.
              ((and listener
                    (logtest flags +tcp4-flag-syn+)
                    (not (logtest flags (logior +tcp4-flag-ack+ +tcp4-flag-rst+))))
               (multiple-value-bind (peer-mss peer-wscale)
                   (parse-tcp-options packet start header-length)
                 (let* ((irs (ub32ref/be packet (+ start +tcp4-header-sequence-number+)))
                        (iss (or *netmangler-iss*
                                 (random #x100000000)))
                        (mss (if peer-mss
                                 (max +tcp-min-mss+ (min +tcp-default-mss+ peer-mss))
                                 +tcp-omitted-mss+))
                        (peer-wnd (ub16ref/be packet (+ start +tcp4-header-window-size+)))
                        (init-rcv-wnd (if peer-wscale *initial-window-size* (min 65535 *initial-window-size*)))
                        (connection (make-instance 'tcp-connection
                                                   :state :syn-received
                                                   :local-port local-port
                                                   :local-ip local-ip
                                                   :remote-port remote-port
                                                   :remote-ip remote-ip
                                                   :snd.nxt (+u32 iss 1)
                                                   :snd.una iss
                                                   :snd.wnd peer-wnd
                                                   :rcv.nxt (+u32 irs 1)
                                                   :rcv.wnd init-rcv-wnd
                                                   :max-seg-size mss
                                                   :cwnd (* 10 mss)
                                                   :listener listener
                                                   :boot-id (mezzano.supervisor:current-boot-id)))
                        (accepted-p nil))
                   (when peer-wscale
                     (setf (tcp-connection-wscale-enabled-p connection) t
                           (tcp-connection-snd.wscale connection) peer-wscale
                           (tcp-connection-rcv.wscale connection) +tcp-rcv-wscale+))
                   (setf (tcp-connection-rcv.adv connection)
                         (+u32 (+u32 irs 1) (min 65535 *initial-window-size*))
                         (tcp-connection-snd.wl1 connection) irs
                         (tcp-connection-snd.wl2 connection) iss)
                   (mezzano.supervisor:with-mutex ((tcp-connection-lock connection))
                     (mezzano.supervisor:with-mutex ((tcp-listener-lock listener))
                       (when (and (not (tcp-listener-closed-p listener))
                                  (or (not (tcp-listener-backlog listener))
                                      (< (tcp-listener-n-pending-connections listener)
                                         (tcp-listener-backlog listener))))
                         (when (tcp-listener-backlog listener)
                           (incf (tcp-listener-n-pending-connections listener)))
                         (setf (gethash connection (tcp-listener-pending-connections listener))
                               connection)
                         (mezzano.supervisor:with-mutex (*tcp-connection-lock*)
                           (push connection *tcp-connections*))
                         (setf accepted-p t)))
                     (cond (accepted-p
                            (setf (sync:event-state (tcp-connection-connected-event connection)) t
                                  (tcp-connection-last-ack-time connection) (get-internal-run-time)
                                  (tcp-connection-rtt-seq connection) (+u32 iss 1))
                            (when (not *netmangler-force-local-retransmit*)
                              (tcp4-send-packet connection iss (+u32 irs 1) nil
                                                :ack-p t :syn-p t
                                                :options (make-syn-options +tcp-default-mss+
                                                                           (not (null peer-wscale))
                                                                           +tcp-rcv-wscale+)))
                            (when (not (eql (tcp-connection-state connection) :closed))
                              (arm-retransmit-timer connection)))
                           (t
                            (setf (tcp-connection-listener connection) nil)
                            (detach-tcp-connection connection)))))))
              ((logtest flags +tcp4-flag-rst+)) ; Do nothing for resets addressed to nobody.
              (t
               (let* ((seq (if (logtest flags +tcp4-flag-ack+)
                               (tcp-packet-acknowledgment-number packet start end)
                               0))
                      (ack (+u32 (tcp-packet-sequence-number packet start end)
                                 (+ (tcp-packet-data-length packet start end)
                                    (if (logtest flags +tcp4-flag-syn+) 1 0)
                                    (if (logtest flags +tcp4-flag-fin+) 1 0))))
                      (rst-pkt (assemble-tcp4-packet local-ip local-port
                                                     remote-ip remote-port
                                                     seq ack
                                                     0
                                                     nil
                                                     :ack-p (not (logtest flags +tcp4-flag-ack+))
                                                     :rst-p t)))
                 (mezzano.network.ip:transmit-ipv4-packet
                  local-ip remote-ip
                  mezzano.network.ip:+ip-protocol-tcp+ rst-pkt))))))))

(defun tcp4-accept-connection (connection &key element-type external-format)
  (cond ((or (not element-type)
             (sys.int::type-equal element-type 'character))
         (make-instance 'tcp-stream
                        :connection connection
                        :external-format (sys.int::make-external-format
                                          (or element-type 'character)
                                          (or external-format :default)
                                          :eol-style :crlf)))
        ((sys.int::type-equal element-type '(unsigned-byte 8))
         (assert (or (not external-format)
                     (eql external-format :default)))
         (make-instance 'tcp-octet-stream
                        :connection connection))
        (t
         (error "Unsupported element type ~S" element-type))))

;; Note - must be called with connection lock held.
;; Lock hierarchy: tcp-connection-lock -> tcp-listener-lock -> *tcp-connection-lock*.
(defun detach-tcp-connection (connection)
  (let ((listener (tcp-connection-listener connection)))
    (setf (tcp-connection-state connection) :closed
          (tcp-connection-ack-pending-p connection) nil
          (tcp-connection-persist-mode-p connection) nil
          (tcp-connection-in-fast-recovery-p connection) nil
          (tcp-connection-listener connection) nil
          (tcp-connection-retransmit-queue connection) nil
          (tcp-connection-retransmit-queue-tail connection) nil)
    (clrhash (tcp-connection-rx-data-unordered connection))
    (mezzano.supervisor:timer-disarm (tcp-connection-retransmit-timer connection))
    (mezzano.supervisor:timer-disarm (tcp-connection-timeout-timer connection))
    (mezzano.sync.dispatch:cancel (tcp-connection-retransmit-source connection))
    (mezzano.sync.dispatch:cancel (tcp-connection-timeout-source connection))
    (when listener
      (mezzano.supervisor:with-mutex ((tcp-listener-lock listener))
        (when (remhash connection (tcp-listener-pending-connections listener))
          (when (and (tcp-listener-backlog listener)
                     (plusp (tcp-listener-n-pending-connections listener)))
            (decf (tcp-listener-n-pending-connections listener))))))
    (setf (sync:event-state (tcp-connection-connected-event connection)) t)
    (setf (sync:event-state (tcp-connection-receive-event connection)) t)
    (setf (sync:event-state (tcp-connection-send-event connection)) t)
    (mezzano.supervisor:with-mutex (*tcp-connection-lock*)
      (setf *tcp-connections* (remove connection *tcp-connections*)))))

(defun update-unordered-data (connection)
  "Drain any contiguous out-of-order segments in CONNECTION that are now in-order."
  (let ((table (tcp-connection-rx-data-unordered connection)))
    (when (zerop (hash-table-count table))
      (return-from update-unordered-data nil))
    (loop
      (let* ((rcv.nxt (tcp-connection-rcv.nxt connection))
             (entry (gethash rcv.nxt table)))
        (cond (entry
               (remhash rcv.nxt table)
               (destructuring-bind (packet start end data-length) entry
                 (enqueue-rx-data connection (list packet start end) data-length)
                 (setf (tcp-connection-rcv.nxt connection)
                       (+u32 rcv.nxt data-length))))
              (t
               ;; Check if any cached segment overlaps rcv.nxt (partial overlap on retransmit).
               (let ((overlap-key nil))
                 (maphash (lambda (k v)
                            (let ((seg-end (+u32 k (fourth v))))
                              (cond ((seq<= seg-end rcv.nxt)
                                     (remhash k table))
                                    ((and (seq< k rcv.nxt) (seq< rcv.nxt seg-end))
                                     (setf overlap-key k)))))
                          table)
                 (when (not overlap-key)
                   (return))
                 (let ((ov (gethash overlap-key table)))
                   (remhash overlap-key table)
                   (let* ((skip (-u32 rcv.nxt overlap-key))
                          (pkt (first ov))
                          (st (+ (second ov) skip))
                          (en (third ov))
                          (len (- en st)))
                     (when (plusp len)
                       (enqueue-rx-data connection (list pkt st en) len)
                       (setf (tcp-connection-rcv.nxt connection) (+u32 rcv.nxt len))))))))))))

(defun tcp4-receive-data (connection data-length end header-length packet seq start psh-p)
  (declare (ignore psh-p))
  (let ((rcv.nxt (tcp-connection-rcv.nxt connection))
        (data-start (+ start header-length))
        (immediate-ack nil))
    ;; Trim any already-received prefix if segment partially overlaps rcv.nxt.
    (when (seq< seq rcv.nxt)
      (let ((skip (-u32 rcv.nxt seq)))
        (cond ((>= skip data-length)
               ;; Pure duplicate segment: send immediate ACK so peer knows our rcv.nxt.
               (setf (tcp-connection-ack-pending-p connection) nil
                     (tcp-connection-unacked-segments connection) 0)
               (tcp4-send-packet connection
                                 (tcp-connection-snd.nxt connection)
                                 rcv.nxt
                                 nil
                                 :ack-p t)
               (return-from tcp4-receive-data))
              (t
               (incf data-start skip)
               (decf data-length skip)
               (setf seq rcv.nxt)))))
    ;; Trim any bytes exceeding our non-shrinking accept window (RCV.ADV).
    (let* ((accept-wnd (tcp-accept-window connection))
           (seq-offset (-u32 seq rcv.nxt)))
      (when (>= seq-offset accept-wnd)
        (setf (tcp-connection-ack-pending-p connection) nil
              (tcp-connection-unacked-segments connection) 0)
        (tcp4-send-packet connection
                          (tcp-connection-snd.nxt connection)
                          rcv.nxt
                          nil
                          :ack-p t)
        (return-from tcp4-receive-data))
      (let ((max-fit (- accept-wnd seq-offset)))
        (when (> data-length max-fit)
          (setf end (+ data-start max-fit)
                data-length max-fit))))
    (cond ((eql seq rcv.nxt)
           (enqueue-rx-data connection (list packet data-start end) data-length)
           (setf (tcp-connection-rcv.nxt connection) (+u32 rcv.nxt data-length))
           (update-unordered-data connection)
           (setf (mezzano.supervisor:event-state
                  (tcp-connection-receive-event connection))
                 t)
           (incf (tcp-connection-unacked-segments connection))
           (when (or (>= (tcp-connection-unacked-segments connection) +tcp-ack-coalesce-segments+)
                     (plusp (hash-table-count (tcp-connection-rx-data-unordered connection))))
             (setf immediate-ack t)))
          ((seq> seq rcv.nxt)
           ;; Out-of-order segment: buffer (bounded) and send immediate dup ACK for Fast Retransmit.
           (let ((table (tcp-connection-rx-data-unordered connection)))
             (when (and (< (hash-table-count table) +tcp-max-unordered+)
                        (not (gethash seq table)))
               (setf (gethash seq table)
                     (list packet data-start end data-length))))
           (setf immediate-ack t)))
    (cond (immediate-ack
           (setf (tcp-connection-ack-pending-p connection) nil
                 (tcp-connection-unacked-segments connection) 0)
           (tcp4-send-packet connection
                             (tcp-connection-snd.nxt connection)
                             (tcp-connection-rcv.nxt connection)
                             nil
                             :ack-p t))
          (t
           (schedule-deferred-ack connection)))))

(declaim (inline tcp-packet-sequence-number tcp-packet-acknowledgment-number
                 tcp-packet-flags tcp-packet-header-length tcp-packet-data-length
                 tcp-packet-window))
(defun tcp-packet-sequence-number (packet start end)
  (declare (ignore end))
  (ub32ref/be packet (+ start +tcp4-header-sequence-number+)))

(defun tcp-packet-acknowledgment-number (packet start end)
  (declare (ignore end))
  (ub32ref/be packet (+ start +tcp4-header-acknowledgment-number+)))

(defun tcp-packet-flags (packet start end)
  (declare (ignore end))
  (ldb (byte 12 0) (ub16ref/be packet (+ start +tcp4-header-flags-and-data-offset+))))

(defun tcp-packet-header-length (packet start end)
  (declare (ignore end))
  (* (ldb (byte 4 12) (ub16ref/be packet (+ start +tcp4-header-flags-and-data-offset+))) 4))

(defun tcp-packet-data-length (packet start end)
  (- end (+ start (tcp-packet-header-length packet start end))))

(defun tcp-packet-window (packet start end)
  (declare (ignore end))
  (ub16ref/be packet (+ start +tcp4-header-window-size+)))

(defun acceptable-segment-p (connection packet start end)
  (let* ((rcv.wnd (tcp-accept-window connection))
         (rcv.nxt (tcp-connection-rcv.nxt connection))
         (seg.seq (tcp-packet-sequence-number packet start end))
         (seg.len (tcp-packet-data-length packet start end))
         (wnd-end (+u32 rcv.nxt rcv.wnd)))
    (cond ((eql rcv.wnd 0)
           (and (eql seg.len 0)
                (eql seg.seq rcv.nxt)))
          ((eql seg.len 0)
           (and (seq<= rcv.nxt seg.seq)
                (seq< seg.seq wnd-end)))
          (t
           ;; Accept any segment overlapping [rcv.nxt, wnd-end), including straddling retransmits.
           (let ((seg-last (+u32 seg.seq (1- seg.len))))
             (and (seq< seg.seq wnd-end)
                  (seq<= rcv.nxt seg-last)))))))

(defun update-timeout-timer (connection)
  (when (not (eql (tcp-connection-state connection) :syn-sent))
    (disarm-timeout-timer connection)
    (let ((timeout (tcp-connection-timeout connection)))
      (when (and timeout
                 (not (member (tcp-connection-state connection)
                              '(:fin-wait-1 :fin-wait-2 :closing :last-ack :closed))))
        (arm-timeout-timer timeout connection)))))

(defun initial-rtt-measurement (connection)
  (when (tcp-connection-last-ack-time connection)
    (let ((delta-time (max 0.001
                           (float (/ (- (get-internal-run-time) (tcp-connection-last-ack-time connection))
                                     internal-time-units-per-second)))))
      (setf (tcp-connection-srtt connection) delta-time
            (tcp-connection-rttvar connection) (/ delta-time 2.0)
            (tcp-connection-rto connection)
            (min *maximum-rto*
                 (max *minimum-rto*
                      (+ delta-time (max 0.01 (* 4.0 (/ delta-time 2.0))))))
            (tcp-connection-last-ack-time connection) nil
            (tcp-connection-rtt-seq connection) nil))))

(defun subsequent-rtt-measurement (connection)
  (when (tcp-connection-last-ack-time connection)
    (let ((delta-time (max 0.001
                           (float (/ (- (get-internal-run-time) (tcp-connection-last-ack-time connection))
                                     internal-time-units-per-second)))))
      (cond ((null (tcp-connection-srtt connection))
             (initial-rtt-measurement connection))
            (t
             (setf (tcp-connection-rttvar connection)
                   (+ (* 0.75 (tcp-connection-rttvar connection))
                      (* 0.25 (abs (- (tcp-connection-srtt connection) delta-time))))
                   (tcp-connection-srtt connection)
                   (+ (* 0.875 (tcp-connection-srtt connection))
                      (* 0.125 delta-time))
                   (tcp-connection-rto connection)
                   (min *maximum-rto*
                        (max *minimum-rto*
                             (+ (tcp-connection-srtt connection)
                                (max 0.01 (* 4.0 (tcp-connection-rttvar connection))))))
                   (tcp-connection-last-ack-time connection) nil
                   (tcp-connection-rtt-seq connection) nil))))))

(defun maybe-update-send-window (connection seq ack new-wnd)
  "RFC 9293 §3.10.7.4 SND.WL1/SND.WL2 guarded send window update."
  (let ((wl1 (tcp-connection-snd.wl1 connection))
        (wl2 (tcp-connection-snd.wl2 connection)))
    (when (or (null wl1)
              (seq< wl1 seq)
              (and (eql wl1 seq)
                   (or (null wl2)
                       (seq< wl2 ack)
                       (and (eql wl2 ack)
                            (> new-wnd (tcp-connection-snd.wnd connection))))))
      (setf (tcp-connection-snd.wnd connection) new-wnd
            (tcp-connection-snd.wl1 connection) seq
            (tcp-connection-snd.wl2 connection) ack)
      t)))

(defun sync-persist-and-rtx-timer (connection)
  "Maintain retransmit/persist timer invariant after ACK processing."
  (cond ((not (endp (tcp-connection-retransmit-queue connection)))
         (setf (tcp-connection-persist-mode-p connection) nil)
         (arm-retransmit-timer connection))
        ((and (zerop (tcp-connection-snd.wnd connection))
              (member (tcp-connection-state connection) '(:established :close-wait)))
         (when (not (tcp-connection-persist-mode-p connection))
           (setf (tcp-connection-persist-mode-p connection) t)
           (arm-retransmit-timer connection)))
        (t
         (setf (tcp-connection-persist-mode-p connection) nil)
         (disarm-retransmit-timer connection))))

(defun tcp-process-ack (connection seq ack raw-wnd data-length flags)
  "Process an incoming ACK in ESTABLISHED / CLOSE-WAIT / FIN-WAIT / CLOSING / LAST-ACK.
Returns T if segment processing should continue, or :DROP if ACK is for unsent data (> SND.NXT)."
  (let* ((snd.una (tcp-connection-snd.una connection))
         (snd.nxt (tcp-connection-snd.nxt connection))
         (new-wnd (if (tcp-connection-wscale-enabled-p connection)
                      (ash raw-wnd (tcp-connection-snd.wscale connection))
                      raw-wnd))
         (old-wnd (tcp-connection-snd.wnd connection))
         (mss (tcp-connection-max-seg-size connection)))
    (cond ((and (seq< snd.una ack) (seq<= ack snd.nxt))
           ;; Fresh ACK advancing SND.UNA.
           (let ((bytes-acked (-u32 ack snd.una)))
             (when (and (tcp-connection-last-ack-time connection)
                        (tcp-connection-rtt-seq connection)
                        (seq<= (tcp-connection-rtt-seq connection) ack))
               (subsequent-rtt-measurement connection))
             (maybe-update-send-window connection seq ack new-wnd)
             (setf (tcp-connection-rtx-count connection) 0)
             ;; Prune fully acknowledged segments from the retransmit queue.
             (loop
               (let ((entry (first (tcp-connection-retransmit-queue connection))))
                 (when (not entry)
                   (return))
                 (let* ((rtx-start (first entry))
                        (rtx-data (second entry))
                        (rtx-fin (fourth entry))
                        (rtx-len (+ (if rtx-data (length rtx-data) 0)
                                    (if rtx-fin 1 0)))
                        (rtx-end (+u32 rtx-start rtx-len)))
                   (when (not (seq<= rtx-end ack))
                     (return)))
                 (pop-retransmit connection)))
             (setf (tcp-connection-snd.una connection) ack)
             ;; TCP NewReno congestion window update (RFC 5681 / RFC 6582).
             (cond ((tcp-connection-in-fast-recovery-p connection)
                    (cond ((seq>= ack (tcp-connection-recover-seq connection))
                           ;; Full recovery ACK: deflate cwnd to ssthresh and exit fast recovery.
                           (setf (tcp-connection-in-fast-recovery-p connection) nil
                                 (tcp-connection-dup-ack-count connection) 0
                                 (tcp-connection-cwnd connection)
                                 (max mss (tcp-connection-ssthresh connection))))
                          (t
                           ;; Partial ACK in Fast Recovery (NewReno): deflate by bytes acked and retransmit head.
                           (let ((cwnd (- (tcp-connection-cwnd connection) bytes-acked)))
                             (when (>= bytes-acked mss)
                               (incf cwnd mss))
                             (setf (tcp-connection-cwnd connection) (max mss (min cwnd +tcp-max-cwnd+))))
                           (let ((entry (first (tcp-connection-retransmit-queue connection))))
                             (when entry
                               (setf (tcp-connection-last-ack-time connection) nil)
                               (tcp4-send-packet connection
                                                 (first entry)
                                                 (tcp-connection-rcv.nxt connection)
                                                 (second entry)
                                                 :psh-p (third entry)
                                                 :fin-p (fourth entry)))))))
                   (t
                    (setf (tcp-connection-dup-ack-count connection) 0)
                    (let ((cwnd (tcp-connection-cwnd connection))
                          (ssthresh (tcp-connection-ssthresh connection)))
                      (if (< cwnd ssthresh)
                          (incf cwnd (min bytes-acked (* 2 mss)))
                          (incf cwnd (max 1 (truncate (* mss mss) cwnd))))
                      (setf (tcp-connection-cwnd connection) (min cwnd +tcp-max-cwnd+)))))
             (when (not (eql (tcp-connection-state connection) :closed))
               (sync-persist-and-rtx-timer connection)
               (update-send-event connection))
             t))
          ((eql snd.una ack)
           ;; Duplicate ACK or pure window update.
           (let ((wnd-changed (and (maybe-update-send-window connection seq ack new-wnd)
                                   (not (eql (tcp-connection-snd.wnd connection) old-wnd)))))
             (when (and (zerop data-length)
                        (not (logtest flags (logior +tcp4-flag-syn+ +tcp4-flag-fin+)))
                        (not wnd-changed)
                        (not (endp (tcp-connection-retransmit-queue connection))))
               (let ((dups (incf (tcp-connection-dup-ack-count connection))))
                 (cond ((and (eql dups 3)
                             (not (tcp-connection-in-fast-recovery-p connection)))
                        ;; Fast Retransmit & Fast Recovery entry (RFC 5681).
                        (let* ((in-flight (tcp-in-flight-bytes connection))
                               (ssthresh (max (* 2 mss) (truncate in-flight 2)))
                               (entry (first (tcp-connection-retransmit-queue connection))))
                          (setf (tcp-connection-ssthresh connection) ssthresh
                                (tcp-connection-cwnd connection) (min (+ ssthresh (* 3 mss)) +tcp-max-cwnd+)
                                (tcp-connection-in-fast-recovery-p connection) t
                                (tcp-connection-recover-seq connection) snd.nxt)
                          (when entry
                            (setf (tcp-connection-last-ack-time connection) nil)
                            (tcp4-send-packet connection
                                              (first entry)
                                              (tcp-connection-rcv.nxt connection)
                                              (second entry)
                                              :psh-p (third entry)
                                              :fin-p (fourth entry))
                            (when (not (eql (tcp-connection-state connection) :closed))
                              (arm-retransmit-timer connection)))))
                       ((and (> dups 3) (tcp-connection-in-fast-recovery-p connection))
                        (setf (tcp-connection-cwnd connection)
                              (min (+ (tcp-connection-cwnd connection) mss) +tcp-max-cwnd+))))))
             (when (not (eql (tcp-connection-state connection) :closed))
               (sync-persist-and-rtx-timer connection)
               (update-send-event connection)))
           t)
          ((seq> ack snd.nxt)
           ;; RFC 9293 §3.10.7.4: ACK for unsent data — reply with ACK and drop segment.
           (tcp4-send-packet connection
                             snd.nxt
                             (tcp-connection-rcv.nxt connection)
                             nil
                             :ack-p t)
           :drop)
          (t
           ;; Old duplicate ACK (ack < snd.una): ignore ACK field, still process data/FIN.
           t))))

(defun record-rx-fin (connection seq data-length)
  "Record FIN sequence number if unset and within receive window.
Sends an immediate dup-ACK if a pure FIN arrives out-of-order."
  (when (eql (tcp-connection-state connection) :closed)
    (return-from record-rx-fin))
  (let* ((fin-seq (+u32 seq data-length))
         (rcv.nxt (tcp-connection-rcv.nxt connection))
         (wnd-end (+u32 rcv.nxt (tcp-accept-window connection))))
    (when (and (null (tcp-connection-rx-fin-seq connection))
               (seq<= rcv.nxt fin-seq)
               (seq<= fin-seq wnd-end))
      (setf (tcp-connection-rx-fin-seq connection) fin-seq))
    (when (and (zerop data-length)
               (seq> fin-seq rcv.nxt))
      (setf (tcp-connection-ack-pending-p connection) nil
            (tcp-connection-unacked-segments connection) 0)
      (tcp4-send-packet connection
                        (tcp-connection-snd.nxt connection)
                        rcv.nxt
                        nil
                        :ack-p t))))

(defun maybe-process-rx-fin (connection)
  "If a FIN has been received and all preceding data has arrived, advance state and ACK it."
  (when (eql (tcp-connection-state connection) :closed)
    (return-from maybe-process-rx-fin))
  (let ((fin-seq (tcp-connection-rx-fin-seq connection)))
    (when (and fin-seq
               (eql (tcp-connection-rcv.nxt connection) fin-seq))
      (setf (tcp-connection-rx-fin-seq connection) nil
            (tcp-connection-rcv.nxt connection) (+u32 fin-seq 1)
            (tcp-connection-ack-pending-p connection) nil
            (tcp-connection-unacked-segments connection) 0)
      (setf (mezzano.supervisor:event-state
             (tcp-connection-receive-event connection))
            t)
      (tcp4-send-packet connection
                        (tcp-connection-snd.nxt connection)
                        (tcp-connection-rcv.nxt connection)
                        nil
                        :ack-p t)
      (when (eql (tcp-connection-state connection) :closed)
        (return-from maybe-process-rx-fin))
      (ecase (tcp-connection-state connection)
        (:established
         (setf (tcp-connection-state connection) :close-wait))
        (:fin-wait-1
         (if (eql (tcp-connection-snd.una connection)
                  (tcp-connection-snd.nxt connection))
             (detach-tcp-connection connection)
             (setf (tcp-connection-state connection) :closing)))
        (:fin-wait-2
         (detach-tcp-connection connection))))))

(defun tcp4-connection-receive (connection packet start end listener)
  (mezzano.supervisor:with-mutex ((tcp-connection-lock connection))
    (when (eql (tcp-connection-state connection) :closed)
      (return-from tcp4-connection-receive))
    (let* ((seq (tcp-packet-sequence-number packet start end))
           (ack (tcp-packet-acknowledgment-number packet start end))
           (flags (tcp-packet-flags packet start end))
           (header-length (tcp-packet-header-length packet start end))
           (data-length (tcp-packet-data-length packet start end))
           (raw-wnd (tcp-packet-window packet start end)))
      (ecase (tcp-connection-state connection)
        (:syn-sent
         ;; Active open (RFC 9293 §3.10.7.3).
         (cond ((logtest flags +tcp4-flag-ack+)
                (cond ((or (seq<= ack (tcp-connection-snd.una connection))
                           (seq> ack (tcp-connection-snd.nxt connection)))
                       ;; Unacceptable ACK in SYN-SENT: send stateless RST (if not RST), stay in SYN-SENT.
                       (when (not (logtest flags +tcp4-flag-rst+))
                         (tcp4-send-packet connection ack 0 nil :ack-p nil :rst-p t)))
                      ((logtest flags +tcp4-flag-rst+)
                       (setf (tcp-connection-pending-error connection)
                             (make-condition 'connection-reset
                                             :host (tcp-connection-remote-ip connection)
                                             :port (tcp-connection-remote-port connection)))
                       (detach-tcp-connection connection))
                      ((logtest flags +tcp4-flag-syn+)
                       ;; Valid SYN+ACK: parse MSS and WSCALE options.
                       (multiple-value-bind (peer-mss peer-wscale)
                           (parse-tcp-options packet start header-length)
                         (let ((mss (if peer-mss
                                        (max +tcp-min-mss+ (min +tcp-default-mss+ peer-mss))
                                        +tcp-omitted-mss+)))
                           (setf (tcp-connection-max-seg-size connection) mss
                                 (tcp-connection-cwnd connection) (* 10 mss)))
                         (when peer-wscale
                           (setf (tcp-connection-wscale-enabled-p connection) t
                                 (tcp-connection-snd.wscale connection) peer-wscale
                                 (tcp-connection-rcv.wscale connection) +tcp-rcv-wscale+)))
                       (initial-rtt-measurement connection)
                       (setf (tcp-connection-state connection) :established
                             (tcp-connection-rcv.nxt connection) (+u32 seq 1)
                             (tcp-connection-rcv.adv connection) (+u32 (+u32 seq 1) (min 65535 *initial-window-size*))
                             (tcp-connection-snd.una connection) ack
                             (tcp-connection-snd.wnd connection) raw-wnd
                             (tcp-connection-snd.wl1 connection) seq
                             (tcp-connection-snd.wl2 connection) ack
                             (tcp-connection-rtx-count connection) 0)
                       (when (not *netmangler-force-local-retransmit*)
                         (tcp4-send-packet connection ack (tcp-connection-rcv.nxt connection) nil))
                       (when (not (eql (tcp-connection-state connection) :closed))
                         (disarm-retransmit-timer connection)
                         (disarm-timeout-timer connection)
                         (update-send-event connection)
                         (setf (sync:event-state (tcp-connection-connected-event connection)) t)))))
               ((logtest flags +tcp4-flag-rst+)) ; Ignore RST without ACK in SYN-SENT.
               ((logtest flags +tcp4-flag-syn+)
                ;; Simultaneous open: parse options, stay in SYN-RECEIVED with retransmit armed.
                (multiple-value-bind (peer-mss peer-wscale)
                    (parse-tcp-options packet start header-length)
                  (let ((mss (if peer-mss
                                 (max +tcp-min-mss+ (min +tcp-default-mss+ peer-mss))
                                 +tcp-omitted-mss+)))
                    (setf (tcp-connection-max-seg-size connection) mss
                          (tcp-connection-cwnd connection) (* 10 mss)))
                  (when peer-wscale
                    (setf (tcp-connection-wscale-enabled-p connection) t
                          (tcp-connection-snd.wscale connection) peer-wscale
                          (tcp-connection-rcv.wscale connection) +tcp-rcv-wscale+)))
                (setf (tcp-connection-state connection) :syn-received
                      (tcp-connection-rcv.nxt connection) (+u32 seq 1)
                      (tcp-connection-rcv.adv connection) (+u32 (+u32 seq 1) (min 65535 *initial-window-size*))
                      (tcp-connection-snd.wnd connection) raw-wnd
                      (tcp-connection-snd.wl1 connection) seq
                      (tcp-connection-snd.wl2 connection) (tcp-connection-snd.una connection))
                (when (not *netmangler-force-local-retransmit*)
                  (tcp4-send-packet connection (tcp-connection-snd.una connection)
                                    (tcp-connection-rcv.nxt connection) nil
                                    :ack-p t :syn-p t
                                    :options (make-syn-options +tcp-default-mss+
                                                               (tcp-connection-wscale-enabled-p connection)
                                                               +tcp-rcv-wscale+)))
                (when (not (eql (tcp-connection-state connection) :closed))
                  (arm-retransmit-timer connection)))))
        (:syn-received
         ;; Passive open or simultaneous open (RFC 9293 §3.10.7.4).
         (cond ((and (logtest flags +tcp4-flag-syn+)
                     (not (logtest flags +tcp4-flag-ack+))
                     (eql seq (-u32 (tcp-connection-rcv.nxt connection) 1)))
                ;; Duplicate SYN: retransmit SYN-ACK.
                (tcp4-send-packet connection
                                  (tcp-connection-snd.una connection)
                                  (tcp-connection-rcv.nxt connection)
                                  nil
                                  :ack-p t :syn-p t
                                  :options (make-syn-options +tcp-default-mss+
                                                             (tcp-connection-wscale-enabled-p connection)
                                                             +tcp-rcv-wscale+)))
               ((not (acceptable-segment-p connection packet start end))
                (when (not (logtest flags +tcp4-flag-rst+))
                  (tcp4-send-packet connection
                                    (tcp-connection-snd.nxt connection)
                                    (tcp-connection-rcv.nxt connection)
                                    nil
                                    :ack-p t)))
               ((logtest flags +tcp4-flag-rst+)
                (setf (tcp-connection-pending-error connection)
                      (make-condition 'connection-reset
                                      :host (tcp-connection-remote-ip connection)
                                      :port (tcp-connection-remote-port connection)))
                (detach-tcp-connection connection))
               ((logtest flags +tcp4-flag-syn+)
                (let ((snd-nxt (tcp-connection-snd.nxt connection)))
                  (setf (tcp-connection-pending-error connection)
                        (make-condition 'connection-reset
                                        :host (tcp-connection-remote-ip connection)
                                        :port (tcp-connection-remote-port connection)))
                  (detach-tcp-connection connection)
                  (tcp4-send-packet connection snd-nxt 0 nil :ack-p nil :rst-p t)))
               ((not (logtest flags +tcp4-flag-ack+))) ; Ignore segments without ACK.
               ((not (eql ack (tcp-connection-snd.nxt connection)))
                ;; Unacceptable ACK in SYN-RECEIVED: send stateless RST and stay in SYN-RECEIVED.
                (tcp4-send-packet connection ack 0 nil :ack-p nil :rst-p t))
               (t
                (initial-rtt-measurement connection)
                (disarm-retransmit-timer connection)
                (disarm-timeout-timer connection)
                (setf (tcp-connection-state connection) :established
                      (tcp-connection-snd.una connection) ack
                      (tcp-connection-rtx-count connection) 0
                      (tcp-connection-snd.wl1 connection) seq
                      (tcp-connection-snd.wl2 connection) ack
                      (tcp-connection-snd.wnd connection)
                      (if (tcp-connection-wscale-enabled-p connection)
                          (ash raw-wnd (tcp-connection-snd.wscale connection))
                          raw-wnd))
                (update-send-event connection)
                (setf (sync:event-state (tcp-connection-connected-event connection)) t)
                (when listener
                  (let ((closed-p nil))
                    (mezzano.supervisor:with-mutex ((tcp-listener-lock listener))
                      (setf closed-p (tcp-listener-closed-p listener))
                      (when (not closed-p)
                        (remhash connection (tcp-listener-pending-connections listener))
                        (setf (tcp-connection-listener connection) nil)
                        (mezzano.sync:mailbox-send connection (tcp-listener-connections listener))))
                    (when closed-p
                      (tcp4-send-packet connection
                                        (tcp-connection-snd.nxt connection)
                                        (tcp-connection-rcv.nxt connection)
                                        nil
                                        :rst-p t)
                      (detach-tcp-connection connection)
                      (return-from tcp4-connection-receive))))
                ;; Handle piggybacked data or FIN on the 3rd handshake ACK.
                (when (plusp data-length)
                  (tcp4-receive-data connection data-length end header-length packet seq start
                                     (logtest flags +tcp4-flag-psh+)))
                (when (logtest flags +tcp4-flag-fin+)
                  (record-rx-fin connection seq data-length))
                (maybe-process-rx-fin connection))))
        (:established
         (cond ((not (acceptable-segment-p connection packet start end))
                (when (not (logtest flags +tcp4-flag-rst+))
                  (setf (tcp-connection-ack-pending-p connection) nil
                        (tcp-connection-unacked-segments connection) 0)
                  (tcp4-send-packet connection
                                    (tcp-connection-snd.nxt connection)
                                    (tcp-connection-rcv.nxt connection)
                                    nil
                                    :ack-p t)))
               ((logtest flags +tcp4-flag-rst+)
                (setf (tcp-connection-pending-error connection)
                      (make-condition 'connection-reset
                                      :host (tcp-connection-remote-ip connection)
                                      :port (tcp-connection-remote-port connection)))
                (detach-tcp-connection connection))
               ((logtest flags +tcp4-flag-syn+)
                (let ((snd-nxt (tcp-connection-snd.nxt connection)))
                  (setf (tcp-connection-pending-error connection)
                        (make-condition 'connection-reset
                                        :host (tcp-connection-remote-ip connection)
                                        :port (tcp-connection-remote-port connection)))
                  (detach-tcp-connection connection)
                  (tcp4-send-packet connection snd-nxt 0 nil :ack-p nil :rst-p t)))
               ((not (logtest flags +tcp4-flag-ack+))) ; Ignore segments without ACK.
               (t
                (when (not (eql (tcp-process-ack connection seq ack raw-wnd data-length flags) :drop))
                  (when (and (not (eql (tcp-connection-state connection) :closed))
                             (plusp data-length))
                    (tcp4-receive-data connection data-length end header-length packet seq start
                                       (logtest flags +tcp4-flag-psh+)))
                  (when (logtest flags +tcp4-flag-fin+)
                    (record-rx-fin connection seq data-length))
                  (maybe-process-rx-fin connection)))))
        (:close-wait
         (cond ((not (acceptable-segment-p connection packet start end))
                (when (not (logtest flags +tcp4-flag-rst+))
                  (tcp4-send-packet connection
                                    (tcp-connection-snd.nxt connection)
                                    (tcp-connection-rcv.nxt connection)
                                    nil
                                    :ack-p t)))
               ((logtest flags +tcp4-flag-rst+)
                (setf (tcp-connection-pending-error connection)
                      (make-condition 'connection-reset
                                      :host (tcp-connection-remote-ip connection)
                                      :port (tcp-connection-remote-port connection)))
                (detach-tcp-connection connection))
               ((logtest flags +tcp4-flag-ack+)
                (tcp-process-ack connection seq ack raw-wnd 0 flags))))
        (:last-ack
         (cond ((not (acceptable-segment-p connection packet start end))
                (when (not (logtest flags +tcp4-flag-rst+))
                  (tcp4-send-packet connection
                                    (tcp-connection-snd.nxt connection)
                                    (tcp-connection-rcv.nxt connection)
                                    nil
                                    :ack-p t)))
               ((logtest flags +tcp4-flag-rst+)
                (detach-tcp-connection connection))
               ((logtest flags +tcp4-flag-ack+)
                (when (not (eql (tcp-process-ack connection seq ack raw-wnd 0 flags) :drop))
                  (when (and (not (eql (tcp-connection-state connection) :closed))
                             (eql (tcp-connection-snd.una connection)
                                  (tcp-connection-snd.nxt connection)))
                    (detach-tcp-connection connection))))))
        (:fin-wait-1
         (cond ((not (acceptable-segment-p connection packet start end))
                (when (not (logtest flags +tcp4-flag-rst+))
                  (tcp4-send-packet connection
                                    (tcp-connection-snd.nxt connection)
                                    (tcp-connection-rcv.nxt connection)
                                    nil
                                    :ack-p t)))
               ((logtest flags +tcp4-flag-rst+)
                (detach-tcp-connection connection))
               ((not (logtest flags +tcp4-flag-ack+)))
               (t
                (when (not (eql (tcp-process-ack connection seq ack raw-wnd data-length flags) :drop))
                  (when (and (not (eql (tcp-connection-state connection) :closed))
                             (eql (tcp-connection-snd.una connection)
                                  (tcp-connection-snd.nxt connection)))
                    (setf (tcp-connection-state connection) :fin-wait-2))
                  (when (and (not (eql (tcp-connection-state connection) :closed))
                             (plusp data-length))
                    (tcp4-receive-data connection data-length end header-length packet seq start
                                       (logtest flags +tcp4-flag-psh+)))
                  (when (logtest flags +tcp4-flag-fin+)
                    (record-rx-fin connection seq data-length))
                  (maybe-process-rx-fin connection)))))
        (:fin-wait-2
         (cond ((not (acceptable-segment-p connection packet start end))
                (when (not (logtest flags +tcp4-flag-rst+))
                  (tcp4-send-packet connection
                                    (tcp-connection-snd.nxt connection)
                                    (tcp-connection-rcv.nxt connection)
                                    nil
                                    :ack-p t)))
               ((logtest flags +tcp4-flag-rst+)
                (detach-tcp-connection connection))
               ((not (logtest flags +tcp4-flag-ack+)))
               (t
                (when (not (eql (tcp-process-ack connection seq ack raw-wnd data-length flags) :drop))
                  (when (and (not (eql (tcp-connection-state connection) :closed))
                             (plusp data-length))
                    (tcp4-receive-data connection data-length end header-length packet seq start
                                       (logtest flags +tcp4-flag-psh+)))
                  (when (logtest flags +tcp4-flag-fin+)
                    (record-rx-fin connection seq data-length))
                  (maybe-process-rx-fin connection)))))
        (:closing
         (cond ((not (acceptable-segment-p connection packet start end))
                (when (not (logtest flags +tcp4-flag-rst+))
                  (tcp4-send-packet connection
                                    (tcp-connection-snd.nxt connection)
                                    (tcp-connection-rcv.nxt connection)
                                    nil
                                    :ack-p t)))
               ((logtest flags +tcp4-flag-rst+)
                (detach-tcp-connection connection))
               ((logtest flags +tcp4-flag-ack+)
                (when (not (eql (tcp-process-ack connection seq ack raw-wnd 0 flags) :drop))
                  (when (and (not (eql (tcp-connection-state connection) :closed))
                             (eql (tcp-connection-snd.una connection)
                                  (tcp-connection-snd.nxt connection)))
                    (detach-tcp-connection connection))))))))
    (update-timeout-timer connection)))

(defun tcp4-send-packet (connection seq ack data &key cwr-p ece-p urg-p (ack-p t) psh-p rst-p syn-p fin-p options errors-escape)
  (multiple-value-bind (hdr-wnd actual-wnd)
      (cond (syn-p
             ;; RFC 7323: window in SYN / SYN-ACK is always unscaled.
             (let ((w (min 65535 (tcp-connection-max-rcv-buf connection))))
               (values w w)))
            (t
             (tcp-compute-advertised-window connection)))
    (setf (tcp-connection-last-advertised-wnd connection) actual-wnd
          (tcp-connection-rcv.wnd connection) actual-wnd)
    (when (and (not rst-p) (not syn-p))
      (let ((new-adv (+u32 ack actual-wnd))
            (old-adv (tcp-connection-rcv.adv connection)))
        (when (or (null old-adv) (seq> new-adv old-adv))
          (setf (tcp-connection-rcv.adv connection) new-adv))))
    (let* ((source (tcp-connection-local-ip connection))
           (source-port (tcp-connection-local-port connection))
           (packet (assemble-tcp4-packet source source-port
                                         (tcp-connection-remote-ip connection)
                                         (tcp-connection-remote-port connection)
                                         seq ack
                                         hdr-wnd
                                         data
                                         :cwr-p cwr-p
                                         :ece-p ece-p
                                         :urg-p urg-p
                                         :ack-p ack-p
                                         :psh-p psh-p
                                         :rst-p rst-p
                                         :syn-p syn-p
                                         :fin-p fin-p
                                         :options options)))
      (handler-case
          (mezzano.network.ip:transmit-ipv4-packet
           source (tcp-connection-remote-ip connection)
           mezzano.network.ip:+ip-protocol-tcp+ packet)
        (mezzano.network.ip:no-route-to-host (c)
          ;; Set pending-error BEFORE detaching (which wakes waiters on connected/receive/send events).
          (setf (tcp-connection-pending-error connection) c)
          (detach-tcp-connection connection)
          (when errors-escape
            (error c)))))))

(declaim (inline compute-ip-pseudo-header-partial-checksum))
(defun compute-ip-pseudo-header-partial-checksum (src-ip dst-ip protocol length)
  (+ (logand src-ip #xFFFF)
     (logand (ash src-ip -16) #xFFFF)
     (logand dst-ip #xFFFF)
     (logand (ash dst-ip -16) #xFFFF)
     protocol
     length))

(defun assemble-tcp4-packet (src-ip src-port dst-ip dst-port seq-num ack-num window payload
                             &key cwr-p ece-p urg-p (ack-p t) psh-p rst-p syn-p fin-p options)
  "Build a TCP header (with 4-byte-padded optional TCP options) + payload packet list."
  (let* ((opt-len (if options (length options) 0))
         (padded-opt-len (logand (+ opt-len 3) (lognot 3)))
         (hdr-len (+ 20 padded-opt-len))
         (payload-size (if payload (length payload) 0))
         (header (make-array hdr-len :element-type '(unsigned-byte 8) :initial-element 0))
         (packet (if (and payload (plusp payload-size))
                     (list header payload)
                     (list header))))
    (setf (ub16ref/be header +tcp4-header-source-port+) src-port
          (ub16ref/be header +tcp4-header-destination-port+) dst-port
          (ub32ref/be header +tcp4-header-sequence-number+) seq-num
          (ub32ref/be header +tcp4-header-acknowledgment-number+) ack-num
          (ub16ref/be header +tcp4-header-flags-and-data-offset+)
          (logior (ash (ash hdr-len -2) 12)
                  (if fin-p +tcp4-flag-fin+ 0)
                  (if syn-p +tcp4-flag-syn+ 0)
                  (if rst-p +tcp4-flag-rst+ 0)
                  (if psh-p +tcp4-flag-psh+ 0)
                  (if ack-p +tcp4-flag-ack+ 0)
                  (if urg-p +tcp4-flag-urg+ 0)
                  (if ece-p +tcp4-flag-ece+ 0)
                  (if cwr-p +tcp4-flag-cwr+ 0))
          (ub16ref/be header +tcp4-header-window-size+) window
          (ub16ref/be header +tcp4-header-checksum+) 0
          (ub16ref/be header +tcp4-header-urgent-pointer+) 0)
    (when (plusp opt-len)
      (replace header options :start1 20))
    (let ((checksum (compute-ip-pseudo-header-partial-checksum
                     (mezzano.network.ip::ipv4-address-address src-ip)
                     (mezzano.network.ip::ipv4-address-address dst-ip)
                     mezzano.network.ip:+ip-protocol-tcp+
                     (+ hdr-len payload-size))))
      (setf checksum (mezzano.network.ip:compute-ip-partial-checksum header 0 hdr-len checksum))
      (when (and payload (plusp payload-size))
        (setf checksum (mezzano.network.ip:compute-ip-partial-checksum payload 0 payload-size checksum)))
      (setf (ub16ref/be header +tcp4-header-checksum+)
            (mezzano.network.ip:finalize-ip-checksum checksum)))
    packet))

(defun tcp-connection-exists-without-lock-p (remote-ip remote-port local-ip local-port)
  (let ((remote-int (mezzano.network.ip::ipv4-address-address remote-ip))
        (local-int (mezzano.network.ip::ipv4-address-address local-ip)))
    (dolist (connection *tcp-connections* nil)
      (when (and (eql (tcp-connection-remote-port connection) remote-port)
                 (eql (tcp-connection-local-port connection) local-port)
                 (eql (mezzano.network.ip::ipv4-address-address (tcp-connection-remote-ip connection))
                      remote-int)
                 (eql (mezzano.network.ip::ipv4-address-address (tcp-connection-local-ip connection))
                      local-int))
        (return t)))))

(defun allocate-local-tcp-port (local-ip ip port)
  (let ((base (+ (random 32768) 32768)))
    (dotimes (i 32768)
      (let ((local-port (+ 32768 (rem (+ (- base 32768) i) 32768))))
        (when (and (not (get-tcp-connection ip port local-ip local-port))
                   (not (get-tcp-listener local-ip local-port)))
          (return-from allocate-local-tcp-port local-port)))))
  (error 'net:network-error))

(defun abort-connection (connection)
  (mezzano.sync.dispatch:dispatch-async
   (lambda ()
     (mezzano.supervisor:with-mutex ((tcp-connection-lock connection))
       (when (not (eql (tcp-connection-state connection) :closed))
         (tcp4-send-packet connection
                           (tcp-connection-snd.nxt connection)
                           (tcp-connection-rcv.nxt connection)
                           nil
                           :rst-p t)
         (detach-tcp-connection connection))))
   net::*network-serial-queue*))

(define-condition connection-error (net:network-error)
  ((host :initarg :host :reader connection-error-host)
   (port :initarg :port :reader connection-error-port)))

(define-condition connection-closed (connection-error)
  ())

(define-condition connection-aborted (connection-error)
  ())

(define-condition connection-reset (connection-error)
  ())

(define-condition connection-timed-out (connection-error)
  ())

(define-condition connection-stale (connection-error)
  ())

(defun flush-stale-connections ()
  ;; Lock ordering: per-connection lock first, then *tcp-connection-lock*.
  (let ((stale-connections
         (mezzano.supervisor:with-mutex (*tcp-connection-lock*)
           (loop
             for connection in *tcp-connections*
             when (and (tcp-connection-boot-id connection)
                       (not (eql (tcp-connection-boot-id connection)
                                 (mezzano.supervisor:current-boot-id))))
               collect connection))))
    (dolist (connection stale-connections)
      (mezzano.supervisor:with-mutex ((tcp-connection-lock connection))
        (setf (tcp-connection-pending-error connection)
              (make-condition 'connection-stale
                              :host (tcp-connection-remote-ip connection)
                              :port (tcp-connection-remote-port connection)))
        (detach-tcp-connection connection)))))

(defun check-connection-error (connection)
  (let ((condition (tcp-connection-pending-error connection)))
    (when condition
      (error condition))))

(defun tcp-connect (ip port &key persist timeout (wait-p t))
  (let* ((interface (nth-value 1 (mezzano.network.ip:ipv4-route ip)))
         (source-address (mezzano.network.ip:ipv4-interface-address interface))
         (iss (or *netmangler-iss*
                  (random #x100000000)))
         (connection nil))
    ;; Atomically allocate an unused ephemeral port and register the connection.
    (mezzano.supervisor:with-mutex (*tcp-listener-lock*)
      (mezzano.supervisor:with-mutex (*tcp-connection-lock*)
        (let* ((base (+ (random 32768) 32768))
               (source-port
                 (loop for i below 32768
                       for candidate = (+ 32768 (rem (+ (- base 32768) i) 32768))
                       when (and (not (tcp-connection-exists-without-lock-p ip port source-address candidate))
                                 (not (get-tcp-listener-without-lock source-address candidate)))
                         return candidate
                       finally (error 'net:network-error))))
          (setf connection (make-instance 'tcp-connection
                                          :state :syn-sent
                                          :local-port source-port
                                          :local-ip source-address
                                          :remote-port port
                                          :remote-ip ip
                                          :snd.nxt (+u32 iss 1)
                                          :snd.una iss
                                          :rcv.nxt 0
                                          :rcv.wnd (min 65535 *initial-window-size*)
                                          :boot-id (if persist nil (mezzano.supervisor:current-boot-id))
                                          :timeout timeout))
          (push connection *tcp-connections*))))
    (mezzano.sync.dispatch:dispatch-async
     (lambda ()
       (mezzano.supervisor:with-mutex ((tcp-connection-lock connection))
         (when (eql (tcp-connection-state connection) :syn-sent)
           (setf (tcp-connection-last-ack-time connection) (get-internal-run-time)
                 (tcp-connection-rtt-seq connection) (+u32 iss 1))
           (when (not *netmangler-force-local-retransmit*)
             (tcp4-send-packet connection iss 0 nil
                               :ack-p nil :syn-p t
                               :options (make-syn-options +tcp-default-mss+ t +tcp-rcv-wscale+)))
           (when (eql (tcp-connection-state connection) :syn-sent)
             (arm-retransmit-timer connection)
             (arm-timeout-timer *tcp-connect-timeout* connection)))))
     net::*network-serial-queue*)
    (when wait-p
      (sync:event-wait (tcp-connection-connected-event connection))
      (with-tcp-connection-locked connection
        (check-connection-error connection)))
    connection))

(defun subseq-ub8 (sequence start &optional end)
  "Like SUBSEQ, but returns a simple UB8 vector."
  (let ((result (make-array (- (or end (length sequence)) start) :element-type '(unsigned-byte 8))))
    (replace result sequence :start2 start :end2 end)
    result))

(defun tcp-send-1 (connection data start end &key psh-p)
  (let* ((snd.nxt (tcp-connection-snd.nxt connection))
         (rcv.nxt (tcp-connection-rcv.nxt connection))
         (len (- end start))
         (was-empty (endp (tcp-connection-retransmit-queue connection)))
         ;; Private copy owned by the retransmit queue until ACKed.
         (seg-data (subseq-ub8 data start end)))
    (setf (tcp-connection-snd.nxt connection) (+u32 snd.nxt len)
          ;; Piggybacking ACK on outgoing data satisfies any pending ACK.
          (tcp-connection-ack-pending-p connection) nil
          (tcp-connection-unacked-segments connection) 0)
    (when (null (tcp-connection-last-ack-time connection))
      (setf (tcp-connection-last-ack-time connection) (get-internal-run-time)
            (tcp-connection-rtt-seq connection) (+u32 snd.nxt len)))
    (enqueue-retransmit connection snd.nxt seg-data :psh-p psh-p)
    (when was-empty
      (arm-retransmit-timer connection))
    (when (not *netmangler-force-local-retransmit*)
      (tcp4-send-packet connection
                        snd.nxt rcv.nxt
                        seg-data
                        :psh-p psh-p
                        :errors-escape t))))

(defun tcp-send (connection data &optional (start 0) end)
  (setf end (or end (length data)))
  (when (>= start end)
    (return-from tcp-send (values)))
  (let ((offset start)
        (send-evt (tcp-connection-send-event connection)))
    (loop while (< offset end) do
      (let ((need-wait nil))
        (with-tcp-connection-locked connection
          (check-connection-error connection)
          (update-timeout-timer connection)
          (when (not (member (tcp-connection-state connection) '(:established :close-wait)))
            (error 'connection-closed
                   :host (tcp-connection-remote-ip connection)
                   :port (tcp-connection-remote-port connection)))
          (let ((mss (tcp-connection-max-seg-size connection))
                (avail (tcp-available-send-window connection))
                (in-flight (tcp-in-flight-bytes connection))
                (burst 0))
            (cond ((or (>= avail mss)
                       (and (plusp avail)
                            (or (< (- end offset) mss)
                                (zerop in-flight))))
                   ;; Send up to 16 segments per lock hold so RX ACKs can run concurrently.
                   ;; Sender SWS avoidance (RFC 1122 §4.2.3.4): don't fragment a full-MSS write
                   ;; into a tiny segment while data is already in flight.
                   (loop while (and (< offset end)
                                    (plusp avail)
                                    (< burst 16)
                                    (or (>= avail mss)
                                        (< (- end offset) mss)
                                        (zerop in-flight)))
                         do (let* ((remaining (- end offset))
                                   (seg-len (min mss remaining avail))
                                   (last-p (= (+ offset seg-len) end)))
                              (tcp-send-1 connection data offset (+ offset seg-len) :psh-p last-p)
                              (incf offset seg-len)
                              (decf avail seg-len)
                              (incf in-flight seg-len)
                              (incf burst)))
                   (update-send-event connection)
                   (when (and (< offset end)
                              (or (zerop avail)
                                  (and (< avail mss) (plusp in-flight))))
                     (setf need-wait t)))
                  (t
                   (setf (sync:event-state send-evt) nil
                         need-wait t)
                   ;; Arm zero-window persist timer if peer window is 0 and nothing is in flight.
                   (when (and (zerop (tcp-connection-snd.wnd connection))
                              (endp (tcp-connection-retransmit-queue connection))
                              (not (tcp-connection-persist-mode-p connection)))
                     (setf (tcp-connection-persist-mode-p connection) t)
                     (arm-retransmit-timer connection))))))
        (when need-wait
          (sync:event-wait send-evt))))))

;;; Gray stream interface.

(defclass tcp-octet-stream (gray:fundamental-binary-input-stream
                            gray:fundamental-binary-output-stream)
  ((connection :initarg :connection :reader tcp-stream-connection)
   (current-packet :initform nil :accessor tcp-stream-packet)))

(defclass tcp-stream (sys.int::external-format-mixin
                      gray:fundamental-character-input-stream
                      gray:fundamental-character-output-stream
                      tcp-octet-stream
                      gray:unread-char-mixin)
  ())

(defmethod mezzano.network:local-endpoint ((object tcp-octet-stream))
  (let ((conn (tcp-stream-connection object)))
    (values (tcp-connection-local-ip conn)
            (tcp-connection-local-port conn))))

(defmethod mezzano.network:remote-endpoint ((object tcp-octet-stream))
  (let ((conn (tcp-stream-connection object)))
    (values (tcp-connection-remote-ip conn)
            (tcp-connection-remote-port conn))))

(defmethod mezzano.sync:get-object-event ((object tcp-octet-stream))
  (tcp-connection-receive-event (tcp-stream-connection object)))

(defmethod print-object ((instance tcp-octet-stream) stream)
  (print-unreadable-object (instance stream :type t :identity t)
    (multiple-value-bind (local-address local-port)
        (mezzano.network:local-endpoint instance)
      (multiple-value-bind (remote-address remote-port)
          (mezzano.network:remote-endpoint instance)
        (format stream "~A :Local ~A:~A :Remote ~A:~A"
                (tcp-connection-state (tcp-stream-connection instance))
                local-address local-port
                remote-address remote-port)))))

(defun connection-may-have-additional-data-p (connection)
  "Returns true if CONNECTION is in a state where it may potentially receive further data."
  (member (tcp-connection-state connection)
          '(:established
            :fin-wait-1
            :fin-wait-2)))

(defun refill-tcp-packet-buffer-no-hang (stream)
  (let ((connection (tcp-stream-connection stream)))
    (when (and (null (tcp-stream-packet stream))
               (tcp-connection-rx-data connection))
      (setf (tcp-stream-packet stream) (dequeue-rx-data connection)))))

(defun maybe-clear-receive-ready-event (stream)
  (let ((connection (tcp-stream-connection stream)))
    (when (and (null (tcp-stream-packet stream))
               (endp (tcp-connection-rx-data connection))
               (connection-may-have-additional-data-p connection))
      (setf (mezzano.supervisor:event-state
             (tcp-connection-receive-event connection))
            nil))))

(defmethod gray:stream-listen-byte ((stream tcp-octet-stream))
  (let ((conn (tcp-stream-connection stream)))
    (with-tcp-connection-locked conn
      (refill-tcp-packet-buffer-no-hang stream)
      (cond ((tcp-stream-packet stream) t)
            (t
             (check-connection-error conn)
             nil)))))

(defmethod gray:stream-listen ((stream tcp-octet-stream))
  (let ((result (gray:stream-listen-byte stream)))
    (and result (not (eql result :eof)))))

(defmethod gray:stream-clear-input ((stream tcp-octet-stream))
  (let ((conn (tcp-stream-connection stream))
        (send-win-update nil))
    (with-tcp-connection-locked conn
      (setf (tcp-stream-packet stream) nil
            (tcp-connection-rx-data conn) '()
            (tcp-connection-rx-data-tail conn) nil
            (tcp-connection-rx-queued-bytes conn) 0
            send-win-update (maybe-need-window-update-p conn))
      (maybe-clear-receive-ready-event stream))
    (when send-win-update
      (with-tcp-connection-locked conn
        (when (connection-may-have-additional-data-p conn)
          (setf (tcp-connection-ack-pending-p conn) nil
                (tcp-connection-unacked-segments conn) 0)
          (tcp4-send-packet conn
                            (tcp-connection-snd.nxt conn)
                            (tcp-connection-rcv.nxt conn)
                            nil
                            :ack-p t))))
    nil))

(defmethod gray:stream-read-byte ((stream tcp-octet-stream))
  (let ((byte (make-array 1 :element-type '(unsigned-byte 8))))
    (declare (dynamic-extent byte))
    (cond ((eql (gray:stream-read-sequence stream byte) 1)
           (aref byte 0))
          (t :eof))))

(defmethod gray:stream-read-byte-no-hang ((stream tcp-octet-stream))
  (let* ((conn (tcp-stream-connection stream))
         (send-win-update nil)
         (result
           (with-tcp-connection-locked conn
             (refill-tcp-packet-buffer-no-hang stream)
             (when (not (tcp-stream-packet stream))
               (check-connection-error conn)
               (return-from gray:stream-read-byte-no-hang
                 (cond ((connection-may-have-additional-data-p conn) nil)
                       (t :eof))))
             (let* ((packet (tcp-stream-packet stream))
                    (byte (aref (first packet) (second packet))))
               (decf (tcp-connection-rx-queued-bytes conn))
               (when (>= (incf (second packet)) (third packet))
                 (setf (tcp-stream-packet stream) nil))
               (setf send-win-update (maybe-need-window-update-p conn))
               (maybe-clear-receive-ready-event stream)
               byte))))
    (when send-win-update
      (with-tcp-connection-locked conn
        (when (connection-may-have-additional-data-p conn)
          (setf (tcp-connection-ack-pending-p conn) nil
                (tcp-connection-unacked-segments conn) 0)
          (tcp4-send-packet conn
                            (tcp-connection-snd.nxt conn)
                            (tcp-connection-rcv.nxt conn)
                            nil
                            :ack-p t))))
    result))

(defmethod gray:stream-read-sequence ((stream tcp-octet-stream) sequence &optional (start 0) end)
  (when (not end)
    (setf end (length sequence)))
  (let* ((position start)
         (conn (tcp-stream-connection stream))
         (evt (tcp-connection-receive-event conn)))
    (loop while (< position end) do
      (sync:event-wait evt)
      (let ((send-win-update nil)
            (eof-p nil))
        (with-tcp-connection-locked conn
          ;; Drain all buffered bytes before surfacing any pending error or EOF.
          (loop while (< position end) do
            (refill-tcp-packet-buffer-no-hang stream)
            (let ((packet (tcp-stream-packet stream)))
              (when (null packet)
                (return))
              (let* ((pkt-data (first packet))
                     (pkt-offset (second packet))
                     (pkt-length (third packet))
                     (bytes-to-copy (min (- end position) (- pkt-length pkt-offset))))
                (replace sequence pkt-data
                         :start1 position
                         :start2 pkt-offset
                         :end2 (+ pkt-offset bytes-to-copy))
                (decf (tcp-connection-rx-queued-bytes conn) bytes-to-copy)
                (when (>= (incf (second packet) bytes-to-copy) pkt-length)
                  (setf (tcp-stream-packet stream) nil))
                (incf position bytes-to-copy))))
          (when (and (null (tcp-stream-packet stream))
                     (null (tcp-connection-rx-data conn)))
            (when (= position start)
              (check-connection-error conn))
            (when (or (tcp-connection-pending-error conn)
                      (not (connection-may-have-additional-data-p conn)))
              (setf eof-p t)))
          (setf send-win-update (maybe-need-window-update-p conn))
          (maybe-clear-receive-ready-event stream))
        (when send-win-update
          (with-tcp-connection-locked conn
            (when (connection-may-have-additional-data-p conn)
              (setf (tcp-connection-ack-pending-p conn) nil
                    (tcp-connection-unacked-segments conn) 0)
              (tcp4-send-packet conn
                                (tcp-connection-snd.nxt conn)
                                (tcp-connection-rcv.nxt conn)
                                nil
                                :ack-p t))))
        (when eof-p
          (return))))
    position))

(defmethod gray:stream-write-byte ((stream tcp-octet-stream) byte)
  (let ((ary (make-array 1 :element-type '(unsigned-byte 8)
                         :initial-element byte)))
    (declare (dynamic-extent ary))
    (tcp-send (tcp-stream-connection stream) ary))
  byte)

(defmethod gray:stream-write-sequence ((stream tcp-octet-stream) sequence &optional (start 0) end)
  (tcp-send (tcp-stream-connection stream) sequence start end)
  sequence)

(defun close-connection (connection &key (errors-escape t))
  (ecase (tcp-connection-state connection)
    (:established
     (let ((fin-seq (tcp-connection-snd.nxt connection)))
       (setf (tcp-connection-state connection) :fin-wait-1
             (tcp-connection-snd.nxt connection) (+u32 fin-seq 1))
       (enqueue-retransmit connection fin-seq nil :fin-p t)
       (arm-retransmit-timer connection)
       (update-send-event connection)
       (when (not *netmangler-force-local-retransmit*)
         (tcp4-send-packet connection
                           fin-seq
                           (tcp-connection-rcv.nxt connection)
                           nil
                           :fin-p t
                           :errors-escape errors-escape))))
    (:close-wait
     (let ((fin-seq (tcp-connection-snd.nxt connection)))
       (setf (tcp-connection-state connection) :last-ack
             (tcp-connection-snd.nxt connection) (+u32 fin-seq 1))
       (enqueue-retransmit connection fin-seq nil :fin-p t)
       (arm-retransmit-timer connection)
       (update-send-event connection)
       (when (not *netmangler-force-local-retransmit*)
         (tcp4-send-packet connection
                           fin-seq
                           (tcp-connection-rcv.nxt connection)
                           nil
                           :fin-p t
                           :errors-escape errors-escape))))
    ((:syn-sent :syn-received)
     (detach-tcp-connection connection))
    ((:last-ack :fin-wait-1 :fin-wait-2 :closing :closed))))

(defmethod close ((stream tcp-octet-stream) &key abort)
  (let ((connection (tcp-stream-connection stream)))
    (with-tcp-connection-locked connection
      (cond (abort
             (when (not (eql (tcp-connection-state connection) :closed))
               (ignore-errors
                 (tcp4-send-packet connection
                                   (tcp-connection-snd.nxt connection)
                                   (tcp-connection-rcv.nxt connection)
                                   nil
                                   :rst-p t))
               (detach-tcp-connection connection)))
            (t
             (close-connection connection)))))
  t)

(defmethod open-stream-p ((stream tcp-octet-stream))
  (with-tcp-connection-locked (tcp-stream-connection stream)
    (let ((connection (tcp-stream-connection stream)))
      (refill-tcp-packet-buffer-no-hang stream)
      (or (tcp-stream-packet stream)
          (connection-may-have-additional-data-p connection)))))

(defmethod stream-element-type ((stream tcp-octet-stream))
  '(unsigned-byte 8))

(defun tcp-stream-connect (address port &key element-type external-format persist timeout)
  (cond ((or (not element-type)
             (sys.int::type-equal element-type 'character))
         (make-instance 'tcp-stream
                        :connection (tcp-connect (net::resolve-address address) port
                                                 :persist persist
                                                 :timeout timeout)
                        :external-format (sys.int::make-external-format
                                          (or element-type 'character)
                                          (or external-format :default)
                                          :eol-style :crlf)))
        ((sys.int::type-equal element-type '(unsigned-byte 8))
         (assert (or (not external-format)
                     (eql external-format :default)))
         (make-instance 'tcp-octet-stream
                        :connection (tcp-connect (net::resolve-address address) port
                                                 :persist persist
                                                 :timeout timeout)))
        (t
         (error "Unsupported element type ~S" element-type))))

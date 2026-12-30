;;;; UDP support

(in-package :mezzano.network.udp)

(defvar *udp-connections* nil)
(defvar *udp-connection-lock* (mezzano.supervisor:make-mutex "UDP connection list"))
(defvar *allocated-udp-ports* nil)

(defconstant +udp-max-queued-packets+ 256)

(defun allocate-local-udp-port ()
  (mezzano.supervisor:with-mutex (*udp-connection-lock*)
    (let ((base (+ (random 32768) 32768)))
      (dotimes (i 32768)
        (let ((port (+ 32768 (rem (+ (- base 32768) i) 32768))))
          (unless (find port *allocated-udp-ports*)
            (push port *allocated-udp-ports*)
            (return-from allocate-local-udp-port port)))))
    (error 'net:network-error)))

(defclass udp4-connection ()
  ((remote-address :initarg :remote-address :reader remote-address)
   (remote-port :initarg :remote-port :reader remote-port)
   (local-address :initarg :local-address :reader local-address)
   (local-port :initarg :local-port :reader local-port)
   (packets :initarg :packets :accessor udp-connection-packets)
   (packets-tail :initform nil :accessor udp-connection-packets-tail)
   (packet-count :initform 0 :accessor udp-connection-packet-count)
   (lock :reader udp-connection-lock)
   (cvar :reader udp-connection-cvar))
  (:default-initargs :packets '()))

(defmethod initialize-instance :after ((instance udp4-connection) &key)
  (setf (slot-value instance 'lock) (mezzano.supervisor:make-mutex instance)
        (slot-value instance 'cvar) (mezzano.supervisor:make-condition-variable instance)))

(defmacro with-udp-connection-locked ((connection) &body body)
  `(mezzano.supervisor:with-mutex ((udp-connection-lock ,connection))
     ,@body))

(defun get-matching-udp-connections (remote-ip remote-port local-ip local-port)
  "Return matching UDP connections: either a single exact 4-tuple match,
or all matching wildcard/broadcast listeners (supporting multi-NIC DHCP on port 68)."
  (mezzano.supervisor:with-mutex (*udp-connection-lock*)
    ;; First pass: exact 4-tuple match.
    (dolist (connection *udp-connections*)
      (when (and (mezzano.network.ip:address-equal (remote-address connection) remote-ip)
                 (eql (remote-port connection) remote-port)
                 (mezzano.network.ip:address-equal (local-address connection) local-ip)
                 (eql (local-port connection) local-port))
        (return-from get-matching-udp-connections (list connection))))
    ;; Second pass: sockets explicitly configured for wildcard/broadcast local or remote.
    (let ((matches '()))
      (dolist (connection *udp-connections* matches)
        (when (and (eql (local-port connection) local-port)
                   (or (eql (remote-port connection) 0)
                       (eql (remote-port connection) remote-port))
                   (or (mezzano.network.ip:address-equal
                        (local-address connection)
                        mezzano.network.ip:+ipv4-broadcast-local-network+)
                       (mezzano.network.ip:address-equal
                        (remote-address connection)
                        mezzano.network.ip:+ipv4-broadcast-source+)))
          (push connection matches))))))

(defun get-udp-connection (remote-ip remote-port local-ip local-port)
  (first (get-matching-udp-connections remote-ip remote-port local-ip local-port)))

(defmacro with-udp-connection ((connection remote-host remote-port) &body body)
  `(call-with-udp-connection ,remote-host ,remote-port (lambda (,connection) ,@body)))

(defun call-with-udp-connection (remote-host remote-port fn)
  (let ((connection nil))
    (unwind-protect
         (progn (setf connection (udp4-connect remote-host remote-port))
                (funcall fn connection))
      (when connection
        (disconnect connection)))))

(defun udp4-connect (remote-host remote-port)
  (let ((remote-address (net:resolve-address remote-host)))
    (multiple-value-bind (host interface)
        (mezzano.network.ip:ipv4-route remote-address)
      (declare (ignore host))
      (let* ((source-port (allocate-local-udp-port))
             (source-address (mezzano.network.ip:ipv4-interface-address interface))
             (connection (make-instance 'udp4-connection
                                        :remote-address remote-address
                                        :remote-port remote-port
                                        :local-address source-address
                                        :local-port source-port)))
        (mezzano.supervisor:with-mutex (*udp-connection-lock*)
          (push connection *udp-connections*))
        connection))))

(defmethod disconnect ((connection udp4-connection))
  (mezzano.supervisor:with-mutex (*udp-connection-lock*)
    (setf *udp-connections* (remove connection *udp-connections*))
    (setf *allocated-udp-ports* (remove (local-port connection) *allocated-udp-ports*))))

(defun compute-udp-checksum (src-ip dst-ip header payload start end)
  (let* ((src-int (mezzano.network.ip::ipv4-address-address src-ip))
         (dst-int (mezzano.network.ip::ipv4-address-address dst-ip))
         (udp-len (+ 8 (- end start)))
         (sum (+ (logand src-int #xFFFF)
                 (logand (ash src-int -16) #xFFFF)
                 (logand dst-int #xFFFF)
                 (logand (ash dst-int -16) #xFFFF)
                 mezzano.network.ip:+ip-protocol-udp+
                 udp-len)))
    (setf sum (mezzano.network.ip:compute-ip-partial-checksum header 0 8 sum))
    (when (> end start)
      (setf sum (mezzano.network.ip:compute-ip-partial-checksum payload start end sum)))
    (let ((final (mezzano.network.ip:finalize-ip-checksum sum)))
      ;; RFC 768: transmitted checksum of 0 is encoded as #xFFFF.
      (if (zerop final) #xFFFF final))))

(defmethod send (sequence (connection udp4-connection) &key (start 0) end)
  (let* ((seq-len (length sequence))
         (end (or end seq-len))
         (payload-len (- end start)))
    (assert (and (<= 0 start end seq-len)
                 (<= payload-len 65507))
            ()
            "Invalid UDP payload bounds [~D, ~D) for length ~D." start end seq-len)
    (let* ((payload (make-array payload-len :element-type '(unsigned-byte 8)))
           (source (local-address connection))
           (source-port (local-port connection))
           (destination (remote-address connection))
           (destination-port (remote-port connection))
           (header (make-array 8 :element-type '(unsigned-byte 8)))
           (packet (list header payload)))
      (replace payload sequence :start2 start :end2 end)
      (setf (ub16ref/be header 0) source-port
            (ub16ref/be header 2) destination-port
            (ub16ref/be header 4) (+ 8 payload-len)
            (ub16ref/be header 6) 0)
      (setf (ub16ref/be header 6)
            (compute-udp-checksum source destination header payload 0 payload-len))
      (mezzano.network.ip:transmit-ipv4-packet source destination
                                               mezzano.network.ip:+ip-protocol-udp+
                                               packet))))

(defmethod receive ((connection udp4-connection) &key timeout)
  (with-udp-connection-locked (connection)
    (mezzano.supervisor:condition-wait-for ((udp-connection-cvar connection)
                                            (udp-connection-lock connection)
                                            timeout)
      (when (udp-connection-packets connection)
        (let ((pkt (pop (udp-connection-packets connection))))
          (when (null (udp-connection-packets connection))
            (setf (udp-connection-packets-tail connection) nil))
          (decf (udp-connection-packet-count connection))
          pkt)))))

(defun enqueue-udp-packet (connection payload)
  (when (< (udp-connection-packet-count connection) +udp-max-queued-packets+)
    (let ((node (list payload)))
      (cond ((udp-connection-packets-tail connection)
             (setf (cdr (udp-connection-packets-tail connection)) node
                   (udp-connection-packets-tail connection) node))
            (t
             (setf (udp-connection-packets connection) node
                   (udp-connection-packets-tail connection) node)))
      (incf (udp-connection-packet-count connection)))))

(defmethod mezzano.network.ip:ipv4-receive ((protocol (eql mezzano.network.ip:+ip-protocol-udp+)) packet local-ip remote-ip start end)
  (when (< (- end start) 8)
    (return-from mezzano.network.ip:ipv4-receive nil))
  (let* ((remote-port (ub16ref/be packet start))
         (local-port (ub16ref/be packet (+ start 2)))
         (udp-length (ub16ref/be packet (+ start 4)))
         (checksum (ub16ref/be packet (+ start 6))))
    (when (or (< udp-length 8)
              (> (+ start udp-length) end))
      (return-from mezzano.network.ip:ipv4-receive nil))
    (let ((udp-end (+ start udp-length)))
      ;; Verify non-zero UDP checksum (0 means checksum omitted per RFC 768).
      (when (not (zerop checksum))
        (let* ((src-int (mezzano.network.ip::ipv4-address-address remote-ip))
               (dst-int (mezzano.network.ip::ipv4-address-address local-ip))
               (sum (+ (logand src-int #xFFFF)
                       (logand (ash src-int -16) #xFFFF)
                       (logand dst-int #xFFFF)
                       (logand (ash dst-int -16) #xFFFF)
                       mezzano.network.ip:+ip-protocol-udp+
                       udp-length))
               (computed (mezzano.network.ip:compute-ip-checksum packet start udp-end sum)))
          (when (not (zerop computed))
            (return-from mezzano.network.ip:ipv4-receive nil))))
      (let ((connections (get-matching-udp-connections remote-ip remote-port local-ip local-port)))
        (when connections
          (let ((payload (make-array (- udp-end (+ start 8))
                                     :element-type '(unsigned-byte 8)
                                     :displaced-to packet
                                     :displaced-index-offset (+ start 8))))
            (dolist (connection connections)
              (with-udp-connection-locked (connection)
                (enqueue-udp-packet connection payload)
                (mezzano.supervisor:condition-notify (udp-connection-cvar connection) t)))))))))

(defmethod mezzano.network:local-endpoint ((object udp4-connection))
  (values (local-address object)
          (local-port object)))

(defmethod mezzano.network:remote-endpoint ((object udp4-connection))
  (values (remote-address object)
          (remote-port object)))

(defmethod print-object ((instance udp4-connection) stream)
  (print-unreadable-object (instance stream :type t :identity t)
    (multiple-value-bind (local-address local-port)
        (mezzano.network:local-endpoint instance)
      (multiple-value-bind (remote-address remote-port)
          (mezzano.network:remote-endpoint instance)
        (format stream ":Local ~A:~A :Remote ~A:~A"
                local-address local-port
                remote-address remote-port)))))

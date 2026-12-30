;;;; IPv4 stack

(in-package :mezzano.network.ip)

(defconstant +ip-protocol-icmp+ 1)
(defconstant +ip-protocol-igmp+ 2)
(defconstant +ip-protocol-tcp+ 6)
(defconstant +ip-protocol-udp+ 17)

(defconstant +icmp-echo-reply+ 0)
(defconstant +icmp-echo-request+ 8)
(defconstant +icmp-destination-unreachable+ 3)
(defconstant +icmp-time-exceeded+ 11)
(defconstant +icmp-parameter-problem+ 12)

;;; Destination unreachable codes.
(defconstant +icmp-code-net-unreachable+ 0)
(defconstant +icmp-code-host-unreachable+ 1)
(defconstant +icmp-code-protocol-unreachable+ 2)
(defconstant +icmp-code-port-unreachable+ 3)
(defconstant +icmp-code-fragmentation-needed+ 4)
(defconstant +icmp-code-source-route-failed+ 5)

;; Time exceeded codes.
(defconstant +icmp-code-ttl-exceeded+ 0)
(defconstant +icmp-code-fragment-timeout+ 1)

;;; Routing.

;; Routes and the list of routes are immutable; *ROUTING-TABLE* is replaced
;; atomically under *ROUTING-TABLE-LOCK* so IPV4-ROUTE can scan lock-free.
(defvar *routing-table-lock* (mezzano.supervisor:make-mutex "IPv4 routing table."))
;; Sorted from longest prefix to shortest. Default route has prefix 0.
(defvar *routing-table* nil)

(defclass ipv4-route ()
  ((%network :initarg :network :reader route-network)
   (%network-int :initarg :network-int :reader route-network-int)
   (%mask :initarg :mask :reader route-mask)
   (%prefix-length :initarg :prefix-length :reader route-prefix-length)
   (%gateway :initarg :gateway :reader route-gateway)
   (%tag :initarg :tag :reader route-tag)))

(defun prefix-length-to-mask (prefix-length)
  (check-type prefix-length (integer 0 32))
  (if (zerop prefix-length)
      0
      (logand #xFFFFFFFF (ash (1- (ash 1 prefix-length)) (- 32 prefix-length)))))

(defun add-route (network prefix-length gateway &optional tag)
  (setf network (make-ipv4-address network))
  (if prefix-length
      (assert (eql (ipv4-address-address (address-host network prefix-length)) 0))
      (setf prefix-length 32))
  ;; Never allow non-loopback routes to hijack 127.0.0.0/8.
  (let ((net-int (ipv4-address-address network)))
    (when (and (eql (ash net-int -24) 127)
               (plusp prefix-length)
               (not (typep gateway 'net::loopback-interface)))
      (return-from add-route nil))
    (let ((route (make-instance 'ipv4-route
                                :network network
                                :network-int net-int
                                :mask (prefix-length-to-mask prefix-length)
                                :prefix-length prefix-length
                                :gateway gateway
                                :tag tag)))
      (mezzano.supervisor:with-mutex (*routing-table-lock*)
        (let ((filtered (copy-list
                         (remove-if (lambda (x)
                                      (and (address-equal network (route-network x))
                                           (eql prefix-length (route-prefix-length x))
                                           (eql tag (route-tag x))))
                                    *routing-table*))))
          (setf *routing-table*
                (merge 'list filtered (list route) #'> :key #'route-prefix-length)))
        route))))

(defun remove-route (network prefix-length &optional tag)
  (setf network (make-ipv4-address network))
  (if prefix-length
      (assert (eql (ipv4-address-address (address-host network prefix-length)) 0))
      (setf prefix-length 32))
  (mezzano.supervisor:with-mutex (*routing-table-lock*)
    (setf *routing-table*
          (remove-if (lambda (x)
                       (and (address-equal network (route-network x))
                            (eql prefix-length (route-prefix-length x))
                            (or (eql tag t)
                                (eql tag (route-tag x)))))
                     *routing-table*))))

(define-condition no-route-to-host (net:network-error)
  ((host :initarg :host :reader no-route-to-host-host))
  (:report (lambda (condition stream)
             (format stream "No route to host ~A"
                     (no-route-to-host-host condition)))))

(defun ipv4-route (destination &optional gateway-lookup)
  "Return the next-hop IP and interface for the destination IP address."
  (let ((dest-int (ipv4-address-address destination)))
    (declare (type (unsigned-byte 32) dest-int))
    (dolist (route *routing-table*
             (error 'no-route-to-host :host destination))
      (when (eql (logand dest-int (the (unsigned-byte 32) (route-mask route)))
                 (the (unsigned-byte 32) (route-network-int route)))
        (return
          (cond ((ipv4-address-p (route-gateway route))
                 (when gateway-lookup
                   (error "Gateway lookup failed."))
                 ;; Route to this host is via a gateway.
                 (values (route-gateway route)
                         (nth-value 1 (ipv4-route (route-gateway route) t))))
                (t ;; Local host on this network.
                 (values destination
                         (route-gateway route)))))))))

;;; Interfaces.
;;; Each entry in *IPV4-INTERFACES* is (nic ipv4-address prefix-length addr-int bcast-int).

(defvar *ipv4-interfaces-lock* (mezzano.supervisor:make-mutex "IPv4 interfaces."))
(defvar *ipv4-interfaces* '())

(defun ifup (nic address prefix-length)
  "Set NIC's IPv4 address to ADDRESS.
ADDRESS must be an ipv4-address designator."
  (setf address (make-ipv4-address address))
  (let* ((addr-int (ipv4-address-address address))
         (mask (prefix-length-to-mask prefix-length))
         ;; /31 (RFC 3021) and /32 point-to-point/host routes have no subnet broadcast.
         (bcast-int (if (< prefix-length 31)
                        (logior (logand addr-int mask) (logxor #xFFFFFFFF mask))
                        nil))
         (entry (list nic address prefix-length addr-int bcast-int)))
    (mezzano.supervisor:with-mutex (*ipv4-interfaces-lock*)
      (setf *ipv4-interfaces*
            (cons entry (remove nic *ipv4-interfaces* :key #'first))))))

(defun ifdown (nic)
  (mezzano.supervisor:with-mutex (*outstanding-sends-lock*)
    (setf *outstanding-sends*
          (remove nic *outstanding-sends*
                  :key #'second)))
  (mezzano.network.arp::flush-arp-cache nic)
  (mezzano.supervisor:with-mutex (*ipv4-interfaces-lock*)
    (setf *ipv4-interfaces* (remove nic *ipv4-interfaces* :key #'first))))

(defun ipv4-interface-address (nic &optional (errorp t))
  "Return the IP address and prefix-length of the given interface."
  (let ((entry (find nic *ipv4-interfaces* :key #'first)))
    (cond (entry
           (values (second entry) (third entry)))
          (errorp
           (error "No IPv4 address for interface ~S." nic))
          (t
           (values nil nil)))))

(defun ipv4-address-interface (address &optional (errorp t))
  "Return the interface with the given IP address."
  (let ((addr-int (ipv4-address-address address)))
    (dolist (entry *ipv4-interfaces*)
      (when (eql (fourth entry) addr-int)
        (return-from ipv4-address-interface (first entry))))
    (when errorp
      (error "No interface for IPv4 address ~A." address))))

(defun ipv4-unicast-local-address-p (dest-int)
  "Return T if DEST-INT matches the unicast IPv4 address of a configured interface."
  (declare (type (unsigned-byte 32) dest-int))
  (when (or (zerop dest-int)
            (eql dest-int #xFFFFFFFF)
            (eql (logand dest-int #xF0000000) #xE0000000))
    (return-from ipv4-unicast-local-address-p nil))
  (dolist (entry *ipv4-interfaces* nil)
    (when (eql (fourth entry) dest-int)
      (return t))))

(defun ipv4-local-address-p (interface dest-int)
  "Check without consing whether DEST-INT is addressed to this host or broadcast/multicast."
  (declare (type (unsigned-byte 32) dest-int))
  (when (or (eql dest-int #xFFFFFFFF)
            (eql (logand dest-int #xF0000000) #xE0000000)) ; 224.0.0.0/4 multicast
    (return-from ipv4-local-address-p t))
  (dolist (entry *ipv4-interfaces* nil)
    (when (or (eql (fourth entry) dest-int)
              (and (eql (first entry) interface)
                   (fifth entry)
                   (eql (fifth entry) dest-int)))
      (return t))))

;;; Checksums.

(defun compute-ip-partial-checksum (buffer &optional (start 0) end (initial 0))
  ;; From RFC 1071, accumulating 32-bit big-endian words into a 62-bit fixnum.
  (check-type buffer (simple-array (unsigned-byte 8) (*)))
  (check-type initial (unsigned-byte 32))
  (check-type start fixnum)
  (check-type end (or null fixnum))
  (let ((true-end (or end (length buffer))))
    (declare (type fixnum start true-end))
    (assert (and (<= 0 start) (<= start true-end) (<= true-end (length buffer))))
    (locally (declare (type (simple-array (unsigned-byte 8) (*)) buffer)
                      (type fixnum start true-end)
                      (optimize (speed 3) (safety 0) (debug 0)))
      (let ((total initial)
            (i start))
        (declare (type fixnum total i))
        ;; Process in <= 65536-byte chunks so TOTAL can never overflow a 63-bit fixnum.
        (loop while (< i true-end) do
          (let ((chunk-end (min true-end (the fixnum (+ i 65536)))))
            (declare (type fixnum chunk-end))
            (loop while (<= (the fixnum (+ i 8)) chunk-end) do
              (setf total (the fixnum (+ total (sys.int::ub32ref/be buffer i))))
              (setf total (the fixnum (+ total (sys.int::ub32ref/be buffer (the fixnum (+ i 4))))))
              (setf i (the fixnum (+ i 8))))
            (loop while (<= (the fixnum (+ i 4)) chunk-end) do
              (setf total (the fixnum (+ total (sys.int::ub32ref/be buffer i))))
              (setf i (the fixnum (+ i 4))))
            (when (<= (the fixnum (+ i 2)) chunk-end)
              (setf total (the fixnum (+ total (sys.int::ub16ref/be buffer i))))
              (setf i (the fixnum (+ i 2))))
            (when (< i chunk-end)
              (setf total (the fixnum (+ total (the fixnum (ash (aref buffer i) 8)))))
              (setf i (the fixnum (1+ i))))
            ;; Fold 62-bit accumulator down to <= 17 bits (fits in (unsigned-byte 32)).
            (setf total (the fixnum (+ (logand total #xFFFFFFFF) (ash total -32))))
            (setf total (the fixnum (+ (logand total #xFFFF) (ash total -16))))
            (setf total (the fixnum (+ (logand total #xFFFF) (ash total -16))))))
        total))))

(defun finalize-ip-checksum (checksum)
  (check-type checksum (unsigned-byte 32))
  (let ((total checksum))
    (declare (type (unsigned-byte 32) total)
             (optimize speed (safety 0) (debug 0)))
    (do ()
        ((not (logtest total #xFFFF0000)))
      (setf total (+ (the (unsigned-byte 16) (logand total #xFFFF))
                     (the (unsigned-byte 16) (ash total -16)))))
    (logand (the (signed-byte 32) (lognot total)) #xFFFF)))

(defun compute-ip-checksum (buffer &optional (start 0) end (initial 0))
  (finalize-ip-checksum (compute-ip-partial-checksum buffer start end initial)))

;;; Other.

(defconstant +ipv4-header-version-and-ihl+ 0)
(defconstant +ipv4-header-version-size+ 4)
(defconstant +ipv4-header-version-position+ 4)
(defconstant +ipv4-header-ihl-size+ 4)
(defconstant +ipv4-header-ihl-position+ 0)
(defconstant +ipv4-header-dsf+ 1)
(defconstant +ipv4-header-total-length+ 2)
(defconstant +ipv4-header-identification+ 4)
(defconstant +ipv4-header-fragmentation-control+ 6)
(defconstant +ipv4-header-fragment-offset-size+ 13)
(defconstant +ipv4-header-fragment-offset-position+ 0)
(defconstant +ipv4-header-flag-more-fragments+ 13)
(defconstant +ipv4-header-flag-do-not-fragment+ 14)
(defconstant +ipv4-header-flag-reserved+ 15)
(defconstant +ipv4-header-ttl+ 8)
(defconstant +ipv4-header-protocol+ 9)
(defconstant +ipv4-header-checksum+ 10)
(defconstant +ipv4-header-source-ip+ 12)
(defconstant +ipv4-header-destination-ip+ 16)

(defgeneric transmit-ipv4-packet-on-interface (destination-host interface packet))

(defvar *outstanding-sends-lock* (mezzano.supervisor:make-mutex "IPv4 outstanding sends."))
(defvar *outstanding-sends* '()
  "Packets due to be transmitted, waiting for ARP resolution.")
(defconstant +max-outstanding-sends+ 64)

(defun outstanding-send-timeout ()
  (* 5 internal-time-units-per-second))

(defun flush-outstanding-sends ()
  (mezzano.supervisor:with-mutex (*outstanding-sends-lock*)
    (setf *outstanding-sends* '())))

(sys.int::defglobal *ipv4-packet-id* 0)

(defun try-ethernet-transmit (destination-host interface packet)
  (let* ((dest-int (ipv4-address-address destination-host))
         (arp-result
           (cond ((eql dest-int #xFFFFFFFF)
                  mezzano.network.ethernet:*ethernet-broadcast*)
                 ((eql (logand dest-int #xF0000000) #xE0000000)
                  ;; RFC 1112 IPv4 multicast MAC mapping: 01:00:5E + low 23 bits of IP.
                  (let ((mac (make-array 6 :element-type '(unsigned-byte 8))))
                    (setf (aref mac 0) #x01
                          (aref mac 1) #x00
                          (aref mac 2) #x5E
                          (aref mac 3) (ldb (byte 7 16) dest-int)
                          (aref mac 4) (ldb (byte 8 8) dest-int)
                          (aref mac 5) (ldb (byte 8 0) dest-int))
                    mac))
                 (t
                  ;; Check interface subnet broadcast too (nil for /31 and /32).
                  (let ((entry (find interface *ipv4-interfaces* :key #'first)))
                    (if (and entry (fifth entry) (eql dest-int (fifth entry)))
                        mezzano.network.ethernet:*ethernet-broadcast*
                        (mezzano.network.arp:arp-lookup
                         interface
                         mezzano.network.ethernet:+ethertype-ipv4+
                         dest-int)))))))
    (cond (arp-result
           (mezzano.network.ethernet:transmit-ethernet-packet
            interface
            arp-result
            mezzano.network.ethernet:+ethertype-ipv4+
            packet)
           t)
          (t
           nil))))

(defun outstanding-send-fresh-p (timestamp now timeout)
  (and (>= now timestamp)
       (< (- now timestamp) timeout)))

(defun arp-table-updated ()
  (let ((now (get-internal-run-time))
        (timeout (outstanding-send-timeout))
        (to-try nil))
    (mezzano.supervisor:with-mutex (*outstanding-sends-lock*)
      (setf to-try (nreverse *outstanding-sends*)
            *outstanding-sends* nil))
    (let ((remaining '()))
      (dolist (item to-try)
        (destructuring-bind (destination-host interface packet timestamp) item
          (when (and (outstanding-send-fresh-p timestamp now timeout)
                     (find interface *ipv4-interfaces* :key #'first))
            (when (not (try-ethernet-transmit destination-host interface packet))
              (push item remaining)))))
      (when remaining
        (mezzano.supervisor:with-mutex (*outstanding-sends-lock*)
          (dolist (item remaining)
            (when (and (< (length *outstanding-sends*) +max-outstanding-sends+)
                       (find (second item) *ipv4-interfaces* :key #'first))
              (push item *outstanding-sends*))))))))

(defmethod transmit-ipv4-packet-on-interface (destination-host (interface mezzano.driver.network-card:network-card) packet)
  (when (not (try-ethernet-transmit destination-host interface packet))
    (let ((now (get-internal-run-time))
          (timeout (outstanding-send-timeout)))
      (mezzano.supervisor:with-mutex (*outstanding-sends-lock*)
        (when (>= (length *outstanding-sends*) +max-outstanding-sends+)
          ;; Prune expired or downed-interface entries before rejecting new packets.
          (setf *outstanding-sends*
                (remove-if-not (lambda (item)
                                 (and (outstanding-send-fresh-p (fourth item) now timeout)
                                      (find (second item) *ipv4-interfaces* :key #'first)))
                               *outstanding-sends*)))
        (when (< (length *outstanding-sends*) +max-outstanding-sends+)
          (push (list destination-host interface packet now)
                *outstanding-sends*))))))

(defmethod transmit-ipv4-packet-on-interface (destination-host (interface net::loopback-interface) packet)
  (declare (ignore destination-host))
  ;; Keep loopback strictly local (do not leak onto physical NICs).
  (let ((loopback-packet (make-array (+ 14 (net::packet-length packet))
                                     :element-type '(unsigned-byte 8))))
    (setf (ub16ref/be loopback-packet 12) mezzano.network.ethernet:+ethertype-ipv4+)
    (net::copy-packet loopback-packet packet 14)
    (net::enqueue-loopback-packet interface loopback-packet)
    loopback-packet))

(defun assemble-ipv4-packet (source destination protocol payload)
  (let* ((ip-header (make-array 20 :element-type '(unsigned-byte 8)))
         (packet (cons ip-header payload))
         (id (logand (sys.int::atomic-incf *ipv4-packet-id*) #xFFFF)))
    (setf
     ;; Version (4) and header length (5 32-bit words).
     (aref ip-header +ipv4-header-version-and-ihl+) #x45
     ;; Differentiated Services Field, normal packet.
     (aref ip-header +ipv4-header-dsf+) #x00
     ;; Total length.
     (ub16ref/be ip-header +ipv4-header-total-length+) (net:packet-length packet)
     ;; Packet ID.
     (ub16ref/be ip-header +ipv4-header-identification+) id
     ;; Flags & fragment offset (DF set).
     (ub16ref/be ip-header +ipv4-header-fragmentation-control+) (ash 1 +ipv4-header-flag-do-not-fragment+)
     ;; Time-to-Live. Specified in RFC1122.
     (aref ip-header +ipv4-header-ttl+) 64
     ;; Protocol.
     (aref ip-header +ipv4-header-protocol+) protocol
     ;; Source address.
     (ub32ref/be ip-header +ipv4-header-source-ip+) (ipv4-address-address source)
     ;; Destination address.
     (ub32ref/be ip-header +ipv4-header-destination-ip+) (ipv4-address-address destination)
     ;; Header checksum.
     (ub16ref/be ip-header +ipv4-header-checksum+) 0
     (ub16ref/be ip-header +ipv4-header-checksum+) (compute-ip-checksum ip-header))
    packet))

(defun transmit-ipv4-packet (source destination protocol payload)
  (multiple-value-bind (host interface)
      (ipv4-route destination)
    (when (and host interface)
      ;; Limited broadcast 255.255.255.255 must go to Ethernet broadcast, not gateway MAC.
      (let ((next-hop (if (eql (ipv4-address-address destination) #xFFFFFFFF)
                          destination
                          host)))
        (transmit-ipv4-packet-on-interface
         next-hop interface
         (assemble-ipv4-packet (or source (ipv4-interface-address interface nil) +ipv4-broadcast-source+)
                               destination
                               protocol
                               payload))))))

(defun multicast-address-p (address)
  (address-equal +ipv4-multicast-network+ (address-network address 4)))

(defgeneric ipv4-receive (protocol packet dest-ip source-ip start end))

(defmethod ipv4-receive (protocol packet dest-ip source-ip start end)
  nil)

(defparameter *print-discarded-packets* nil)
(defparameter *discarded-packet-count* 0)

(defmethod mezzano.network.ethernet:ethernet-receive
    ((ethertype (eql mezzano.network.ethernet:+ethertype-ipv4+))
     interface packet start end)
  (let ((actual-length (- end start)))
    (when (< actual-length 20)
      (when *print-discarded-packets*
        (format t "Discarding runt IPv4 packet (~D bytes).~%" actual-length))
      (incf *discarded-packet-count*)
      (return-from mezzano.network.ethernet:ethernet-receive))
    (let* ((version-and-ihl (aref packet (+ start +ipv4-header-version-and-ihl+)))
           (version (ldb (byte +ipv4-header-version-size+ +ipv4-header-version-position+)
                         version-and-ihl))
           (header-length (* (ldb (byte +ipv4-header-ihl-size+ +ipv4-header-ihl-position+)
                                  version-and-ihl)
                             4))
           (total-length (ub16ref/be packet (+ start +ipv4-header-total-length+)))
           (frag-control (ub16ref/be packet (+ start +ipv4-header-fragmentation-control+)))
           (frag-offset (ldb (byte +ipv4-header-fragment-offset-size+ +ipv4-header-fragment-offset-position+)
                             frag-control))
           (protocol (aref packet (+ start +ipv4-header-protocol+)))
           (source-int (ub32ref/be packet (+ start +ipv4-header-source-ip+)))
           (dest-int (ub32ref/be packet (+ start +ipv4-header-destination-ip+))))
      (when (not (eql version 4))
        (when *print-discarded-packets*
          (format t "Discarding IPv4 packet with bad version ~D.~%" version))
        (incf *discarded-packet-count*)
        (return-from mezzano.network.ethernet:ethernet-receive))
      (when (or (< header-length 20)
                (> header-length actual-length)
                (> header-length total-length)
                (> total-length actual-length))
        (when *print-discarded-packets*
          (format t "Discarding IPv4 packet with invalid length (hdr ~D, total ~D, actual ~D).~%"
                  header-length total-length actual-length))
        (incf *discarded-packet-count*)
        (return-from mezzano.network.ethernet:ethernet-receive))
      (when (logbitp +ipv4-header-flag-reserved+ frag-control)
        (when *print-discarded-packets*
          (format t "Discarding IPv4 packet with reserved flag set.~%"))
        (incf *discarded-packet-count*)
        (return-from mezzano.network.ethernet:ethernet-receive))
      (when (not (eql (compute-ip-checksum packet start (+ start header-length)) 0))
        (when *print-discarded-packets*
          (format t "Discarding IPv4 packet with bad header checksum.~%"))
        (incf *discarded-packet-count*)
        (return-from mezzano.network.ethernet:ethernet-receive))
      (when (or (not (eql frag-offset 0))
                (logbitp +ipv4-header-flag-more-fragments+ frag-control))
        (when *print-discarded-packets*
          (format t "Discarding fragmented IPv4 packet (not supported). ~X~%" frag-control))
        (incf *discarded-packet-count*)
        (return-from mezzano.network.ethernet:ethernet-receive))
      ;; Accept packets addressed to our interfaces, broadcast, multicast, or DHCP client replies (UDP dst port 68) while unconfigured.
      (when (not (or (ipv4-local-address-p interface dest-int)
                     (and (eql protocol +ip-protocol-udp+)
                          (>= (- total-length header-length) 4)
                          (eql (ub16ref/be packet (+ start header-length 2)) 68))))
        (when *print-discarded-packets*
          (format t "Discarding IPv4 packet addressed to someone else: ~X~%" dest-int))
        (incf *discarded-packet-count*)
        (return-from mezzano.network.ethernet:ethernet-receive))
      (ipv4-receive protocol packet
                    (%make-ipv4-address dest-int)
                    (%make-ipv4-address source-int)
                    (+ start header-length) (+ start total-length)))))

;;; IP addresses.

(defstruct (ipv4-address
             (:constructor %make-ipv4-address (address)))
  (address 0 :read-only t :type (unsigned-byte 32)))

(defun make-ipv4-address (address)
  "Turn ADDRESS into an IPv4 address object.
ADDRESS can be a string containing an IP address in dotted-decimal notation,
A sequence of 4 octets, with element 0 being the MSB and element 3 the LSB,
an (UNSIGNED-BYTE 32) or an IPV4-ADDRESS."
  (etypecase address
    (ipv4-address
     address)
    ((unsigned-byte 32)
     (%make-ipv4-address address))
    (string
     (make-ipv4-address (parse-ipv4-address address)))
    (sequence
     (assert (eql (length address) 4))
     (assert (every (lambda (x) (typep x 'octet)) address))
     (make-ipv4-address (logior (ash (elt address 0) 24)
                                (ash (elt address 1) 16)
                                (ash (elt address 2) 8)
                                (elt address 3))))))

(defun format-ipv4-address (stream argument &optional colon-p at-sign-p)
  "Print the (UNSIGNED-BYTE 32) argument in dotted-decimal notation."
  (check-type argument (unsigned-byte 32))
  (assert (and (not colon-p)
               (not at-sign-p)))
  (format stream "~D.~D.~D.~D"
          (ldb (byte 8 24) argument)
          (ldb (byte 8 16) argument)
          (ldb (byte 8 8) argument)
          (ldb (byte 8 0) argument)))

(defun ipv4-address-to-string (ipv4-address)
  (format-ipv4-address nil (ipv4-address-address ipv4-address)))

(defmethod print-object ((object ipv4-address) stream)
  (if (or *print-readably*
          *print-escape*)
      (call-next-method)
      (format-ipv4-address stream (ipv4-address-address object))))

(define-condition invalid-ipv4-address (simple-error)
  ((address :initarg :address
            :reader invalid-ipv4-address-address)))

(defun parse-ipv4-address (address &key (start 0) end)
  "Interpret the string ADDRESS as an IPv4 address in dotted-decimal notation,
 returning the parsed address as an (UNSIGNED-BYTE 32).
If ADDRESS is not a valid IPv4 address, an error of type INVALID-IPV4-ADDRESS is signalled."
  (setf address (string address))
  (unless end (setf end (length address)))
  (let ((value 0)
        (octet 0)
        (seen-dots 0))
    (dotimes (i (- end start))
      (let* ((c (char address (+ start i)))
             (weight (digit-char-p c)))
        (cond ((char= c #\.)
               (incf seen-dots)
               (when (>= seen-dots 4)
                 (error 'invalid-ipv4-address
                        :address address
                        :format-control "Too many dots in address ~S."
                        :format-arguments (list address)))
               (when (>= octet 256)
                 (error 'invalid-ipv4-address
                        :address address
                        :format-control "Part ~D too large in address ~S."
                        :format-arguments (list (1- seen-dots) address)))
               (setf value (+ (ash value 8)
                              octet)
                     octet 0))
              (weight
               (setf octet (+ (* octet 10)
                              weight)))
              (t (error 'invalid-ipv4-address
                        :address address
                        :format-control "Invalid character ~:C in address ~S."
                        :format-arguments (list c address))))))
    (when (>= octet (ash 1 (* (- 4 seen-dots) 8)))
      (error 'invalid-ipv4-address
             :address address
             :format-control "Final part too large in address ~S."
             :format-arguments (list address)))
    (setf value (+ (ash value (* (- 4 seen-dots) 8))
                   octet))
    (check-type value (unsigned-byte 32))
    value))

;; DEFPARAMETER, not DEFCONSTANT, due to cross-compiler constraints.
(defparameter +ipv4-broadcast-source+ (make-ipv4-address #x00000000))
(defparameter +ipv4-broadcast-local-network+ (make-ipv4-address #xFFFFFFFF))
(defparameter +ipv4-multicast-network+ (make-ipv4-address "224.0.0.0"))

(defgeneric address-equal (x y))

(defgeneric address-network (local-ip prefix-length)
  (:documentation "Return the address of LOCAL-IP's network, based on PREFIX-LENGTH."))

(defgeneric address-network-broadcast (local-ip prefix-length)
  (:documentation "Return the network broadcast address of LOCAL-IP, based on PREFIX-LENGTH."))

(defgeneric address-host (local-ip prefix-length)
  (:documentation "Return the address of LOCAL-IP's host, based on PREFIX-LENGTH."))

(defmethod address-equal ((x ipv4-address) (y ipv4-address))
  (eql (ipv4-address-address x) (ipv4-address-address y)))

(defmethod address-network ((local-ip ipv4-address) prefix-length)
  (let ((mask (prefix-length-to-mask prefix-length)))
    (make-ipv4-address (logand (ipv4-address-address local-ip) mask))))

(defmethod address-network-broadcast ((local-ip ipv4-address) prefix-length)
  (let ((mask (prefix-length-to-mask prefix-length)))
    (make-ipv4-address (logior (logand (ipv4-address-address local-ip) mask)
                               (logxor #xFFFFFFFF mask)))))

(defmethod address-host ((local-ip ipv4-address) prefix-length)
  (let ((mask (prefix-length-to-mask prefix-length)))
    (make-ipv4-address (logand (ipv4-address-address local-ip)
                               (lognot mask)))))

;;; ICMP.

(defconstant +icmp4-header-size+ 8)
(defconstant +icmp4-type+ 0)
(defconstant +icmp4-code+ 1)
(defconstant +icmp4-checksum+ 2)
(defconstant +icmp4-identifier+ 4)
(defconstant +icmp4-sequence-number+ 6)

(defvar *icmp-listeners* '())
(defvar *icmp-listener-lock* (mezzano.supervisor:make-mutex "ICMP listener list"))

(defmethod ipv4-receive ((protocol (eql +ip-protocol-icmp+)) packet dest-ip source-ip start end)
  (let ((length (- end start)))
    (when (< length +icmp4-header-size+)
      (when *print-discarded-packets*
        (format t "Discarding runt ICMPv4 packet from ~A.~%" source-ip))
      (return-from ipv4-receive))
    (let ((type (aref packet (+ start +icmp4-type+)))
          (code (aref packet (+ start +icmp4-code+)))
          (identifier (ub16ref/be packet (+ start +icmp4-identifier+)))
          (sequence-number (ub16ref/be packet (+ start +icmp4-sequence-number+))))
      (when (not (eql (compute-ip-checksum packet start end) 0))
        (when *print-discarded-packets*
          (format t "Discarding ICMPv4 packet with bad header checksum.~%"))
        (return-from ipv4-receive))
      (let ((listeners (mezzano.supervisor:with-mutex (*icmp-listener-lock*)
                         (copy-list *icmp-listeners*))))
        (dolist (l listeners)
          (funcall (first l) packet source-ip start end)))
      (case type
        (#.+icmp-echo-request+
         ;; RFC 1122 §3.2.2.6: ignore broadcast/multicast Echo Requests (Smurf mitigation).
         (when (ipv4-unicast-local-address-p (ipv4-address-address dest-ip))
           (transmit-icmp-packet source-ip
                                 +icmp-echo-reply+ 0
                                 identifier sequence-number
                                 (subseq packet (+ start +icmp4-header-size+) end))))
        (#.+icmp-echo-reply+)
        (t
         (when *print-discarded-packets*
           (format t "Ignoring ICMP packet with unknown type/code ~D/~D.~%"
                   type code)))))))

(defun transmit-icmp-packet (destination type code &optional (identifier 0) (sequence-number 0) payload)
  (let ((packet (make-array (+ +icmp4-header-size+ (if payload (length payload) 0))
                            :element-type '(unsigned-byte 8))))
    (setf (aref packet +icmp4-type+) type
          (aref packet +icmp4-code+) code
          (ub16ref/be packet +icmp4-checksum+) 0
          (ub16ref/be packet +icmp4-identifier+) identifier
          (ub16ref/be packet +icmp4-sequence-number+) sequence-number)
    (when payload
      (replace packet payload :start1 +icmp4-header-size+))
    (setf (ub16ref/be packet +icmp4-checksum+) (mezzano.network.ip:compute-ip-checksum packet))
    (transmit-ipv4-packet nil destination +ip-protocol-icmp+ (list packet))))

(defun send-ping (destination &optional (identifier 0) (sequence-number 0) payload)
  (when (not payload)
    (setf payload (make-array 56 :element-type '(unsigned-byte 8)))
    (dotimes (i 56)
      (setf (aref payload i) i)))
  (transmit-icmp-packet destination +icmp-echo-request+ 0 identifier sequence-number payload))

(defmacro with-icmp-listener (listener &body body)
  `(call-with-icmp-listener ,listener (lambda () ,@body)))

(defun call-with-icmp-listener (listener fn)
  (setf listener (cons listener nil))
  (unwind-protect
       (progn
         (mezzano.supervisor:with-mutex (*icmp-listener-lock*)
           (push listener *icmp-listeners*))
         (funcall fn))
    (mezzano.supervisor:with-mutex (*icmp-listener-lock*)
      (setf *icmp-listeners* (remove listener *icmp-listeners*)))))

(defun ping-host (host &key (count 4) quiet)
  (let ((in-flight-pings nil)
        (received-packets '())
        (identifier (logand (random 65536) #xFFFF))
        (host-ip (net::resolve-address host))
        (rx-lock (mezzano.supervisor:make-mutex "ping lock")))
    (with-icmp-listener
        (lambda (packet source-ip start end)
          (mezzano.supervisor:with-mutex (rx-lock)
            (push (list packet source-ip start end) received-packets)))
      (dotimes (i count)
        (push i in-flight-pings)
        (send-ping host-ip identifier i))
      (let ((timeout-absolute (+ (get-universal-time) 10)))
        (loop
          (let ((packets (mezzano.supervisor:with-mutex (rx-lock)
                           (prog1 received-packets
                             (setf received-packets '())))))
            (loop
              for (packet source-ip start end) in packets
              do (when (and (address-equal source-ip host-ip)
                            (eql (aref packet (+ start +icmp4-type+)) +icmp-echo-reply+)
                            (eql (ub16ref/be packet (+ start +icmp4-identifier+)) identifier))
                   (let ((seq (ub16ref/be packet (+ start +icmp4-sequence-number+))))
                     (when (find seq in-flight-pings)
                       (setf in-flight-pings (remove seq in-flight-pings))
                       (when (not quiet)
                         (format t "Pong ~S.~%" seq)))))))
          (when (or (> (get-universal-time) timeout-absolute)
                    (null in-flight-pings))
            (return))
          (sleep 0.01)))
      (when (and in-flight-pings
                 (not quiet))
        (format t "~S pings still in-flight.~%" (length in-flight-pings)))
      (values (not (eql count (length in-flight-pings)))
              (length in-flight-pings)))))

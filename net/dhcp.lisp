;;;; Copyright (c) 2017 Eugene Zaikonnikov <eugene@funcall.org>
;;;; This code is licensed under the MIT license.

(in-package :mezzano.network.dhcp)

(defconstant +magic-cookie+ #x63825363)

(defconstant +dhcp-client-port+ 68)
(defconstant +dhcp-server-port+ 67)

(defconstant +bootp-request+ 1)
(defconstant +bootp-reply+ 2)

(defconstant +dhcp-discover+ 1)
(defconstant +dhcp-offer+ 2)
(defconstant +dhcp-request+ 3)
(defconstant +dhcp-decline+ 4)
(defconstant +dhcp-ack+ 5)
(defconstant +dhcp-nak+ 6)
(defconstant +dhcp-release+ 7)
(defconstant +dhcp-inform+ 8)

(defconstant +opt-netmask+ 1)
(defconstant +opt-router+ 3)
(defconstant +opt-ntp-servers+ 42)
(defconstant +opt-dns-servers+ 6)
(defconstant +opt-host-name+ 12)
(defconstant +opt-domain-name+ 15)
(defconstant +opt-ip-address+ 50)
(defconstant +opt-lease-time+ 51)
(defconstant +opt-dhcp-message-type+ 53)
(defconstant +opt-dhcp-server+ 54)
(defconstant +opt-parameter-request-list+ 55)
(defconstant +opt-tftp-server+ 66)
(defconstant +opt-custom-mezzano-server+ 212)
(defconstant +opt-end+ 255)

(defconstant +default-lease-time+ 3600)

(define-condition dhcp-error (net:network-error)
  ())

(define-condition dhcp-invalid-option (dhcp-error)
  ((type :reader option-type :initarg :type)
   (value :reader option-value :initarg :value))
  (:report (lambda (condition stream)
             (format stream "Invalid DHCP option: ~A ~A"
                     (option-type condition) (option-value condition)))))

(defclass dhcp-lease ()
  ((ip-address :reader ip-address :initarg :ip-address)
   (netmask :reader netmask :initarg :netmask)
   (gateway :reader gateway :initarg :gateway)
   (interface :reader interface :initarg :interface)
   (ntp-servers :reader ntp-servers :initarg :ntp-servers)
   (dns-servers :reader dns-servers :initarg :dns-servers)
   (dhcp-server :reader dhcp-server :initarg :dhcp-server)
   (mezzano-server :reader mezzano-server :initarg :mezzano-server)
   (lease-timeout :accessor lease-timeout :initarg :lease-timeout)
   (lease-timestamp :accessor lease-timestamp :initarg :lease-timestamp)
   (xid :reader xid :initarg :xid)))

(defun convert-to-ipv4-address (vector &optional (offset 0))
  (mezzano.network.ip:make-ipv4-address (ub32ref/be vector offset)))

(defun ipv4-octets (u32)
  (let ((vec (make-array 4 :element-type '(unsigned-byte 8))))
    (setf (ub32ref/be vec 0) u32)
    vec))

(defun build-dhcp-packet (&key xid mac-address options (siaddr 0) (ciaddr 0) (broadcast t))
  (assert (typep mac-address '(simple-array (unsigned-byte 8) (6))))
  (let ((packet (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref packet 0) +bootp-request+ ; OP
          (aref packet 1) #x01            ; HTYPE (Ethernet)
          (aref packet 2) #x06            ; HLEN
          (aref packet 3) #x00            ; HOPS
          (ub32ref/be packet 4) xid
          (ub16ref/be packet 8) #x0000    ; SECS
          (ub16ref/be packet 10) (if broadcast #x8000 0) ; FLAGS
          (ub32ref/be packet 12) ciaddr
          (ub32ref/be packet 16) #x00000000 ; YIADDR
          (ub32ref/be packet 20) siaddr
          (ub32ref/be packet 24) #x00000000 ; GIADDR
          (ub32ref/be packet 236) +magic-cookie+)
    (replace packet mac-address :start1 28)
    (let ((pos 240)
          (limit (1- (length packet))))
      (dolist (option options)
        (let ((olen (length option)))
          (when (< (+ pos olen) limit)
            (replace packet option :start1 pos)
            (incf pos olen))))
      (setf (aref packet (min pos limit)) +opt-end+))
    packet))

(defun decode-dhcp-xid (buffer)
  (ub32ref/be buffer 4))

(defun valid-dhcp-reply-p (buffer xid mac)
  (and (>= (length buffer) 240)
       (eql (aref buffer 0) +bootp-reply+)
       (eql (decode-dhcp-xid buffer) xid)
       (eql (ub32ref/be buffer 236) +magic-cookie+)
       (dotimes (i 6 t)
         (when (not (eql (aref buffer (+ 28 i)) (aref mac i)))
           (return nil)))))

(defun decode-dhcp-option (buffer position)
  "Returns (VALUES type value next-option-position)."
  (let ((len (length buffer)))
    (cond ((>= position len)
           (values +opt-end+ nil len))
          ((zerop (aref buffer position))
           (values 0 nil (1+ position)))
          ((eql (aref buffer position) +opt-end+)
           (values +opt-end+ nil (1+ position)))
          ((>= (1+ position) len)
           (values +opt-end+ nil len))
          (t
           (let* ((opt-type (aref buffer position))
                  (opt-len (aref buffer (1+ position)))
                  (val-start (+ position 2))
                  (val-end (+ val-start opt-len)))
             (cond ((> val-end len)
                    (values +opt-end+ nil len))
                   (t
                    (values opt-type
                            (subseq buffer val-start val-end)
                            val-end))))))))

(defun decode-all-options (buffer)
  (let ((len (length buffer)))
    (when (< len 240)
      (return-from decode-all-options nil))
    (loop with pos = 240
          with padcount = 0
          while (and (< pos len)
                     (not (eql (aref buffer pos) +opt-end+))
                     (< padcount 16))
          appending (multiple-value-bind (type value newpos)
                        (decode-dhcp-option buffer pos)
                      (setf pos newpos)
                      (cond ((eql type +opt-end+)
                             (setf pos len)
                             nil)
                            ((zerop type)
                             (incf padcount)
                             nil)
                            (t
                             (setf padcount 0)
                             (list (cons type value))))))))

(defun make-dhcp-option (type value)
  (let* ((size (cond ((zerop type) -1)
                     ((stringp value) (length value))
                     ((arrayp value) (length value))
                     ((typep value '(unsigned-byte 8)) 1)
                     ((typep value '(unsigned-byte 16)) 2)
                     ((typep value '(unsigned-byte 32)) 4)
                     (t (error 'dhcp-invalid-option :type type :value value))))
         (option (make-array (+ 2 size) :element-type '(unsigned-byte 8) :initial-element 0)))
    (when (minusp size)
      (return-from make-dhcp-option option))
    (when (> size 255)
      (error 'dhcp-invalid-option :type type :value value))
    (setf (aref option 0) type
          (aref option 1) size)
    (cond ((stringp value)
           (dotimes (i size)
             (setf (aref option (+ 2 i)) (logand (char-code (char value i)) #xFF))))
          ((arrayp value)
           (dotimes (i size)
             (setf (aref option (+ 2 i)) (aref value i))))
          ((= 1 size)
           (setf (aref option 2) value))
          ((= 2 size)
           (setf (ub16ref/be option 2) value))
          ((= 4 size)
           (setf (ub32ref/be option 2) value))
          (t
           (error 'dhcp-invalid-option :type type :value value)))
    option))

(defun send-broadcast-dhcp-packet (sequence interface)
  (let* ((header (make-array 8 :element-type '(unsigned-byte 8)))
         (packet (list header sequence)))
    (setf (ub16ref/be header 0) +dhcp-client-port+
          (ub16ref/be header 2) +dhcp-server-port+
          (ub16ref/be header 4) (net:packet-length packet)
          (ub16ref/be header 6) 0)
    (setf (ub16ref/be header 6)
          (mezzano.network.udp::compute-udp-checksum
           mezzano.network.ip:+ipv4-broadcast-source+
           mezzano.network.ip:+ipv4-broadcast-local-network+
           header sequence 0 (length sequence)))
    (mezzano.network.ethernet:transmit-ethernet-packet
     interface mezzano.network.ethernet:*ethernet-broadcast* mezzano.network.ethernet:+ethertype-ipv4+
     (mezzano.network.ip::assemble-ipv4-packet mezzano.network.ip:+ipv4-broadcast-source+
                                               mezzano.network.ip:+ipv4-broadcast-local-network+
                                               mezzano.network.ip:+ip-protocol-udp+
                                               packet))))

(defun dhcp-send (iface options xid &key (siaddr 0) (ciaddr 0) (broadcast t))
  (let ((packet (build-dhcp-packet :xid xid
                                   :mac-address (mezzano.network.ethernet:ethernet-mac iface)
                                   :options options
                                   :siaddr siaddr
                                   :ciaddr ciaddr
                                   :broadcast broadcast)))
    (send-broadcast-dhcp-packet packet iface)))

(defun get-option (alist option)
  (cdr (find option alist :key #'car)))

(defun get-option-msg-type (alist)
  (let ((opt (get-option alist +opt-dhcp-message-type+)))
    (when (and opt (plusp (length opt)))
      (aref opt 0))))

(defun parse-lease-time (opt)
  (cond ((and opt (>= (length opt) 4))
         (max 60 (ub32ref/be opt 0)))
        (t
         +default-lease-time+)))

(defun valid-dhcp-ip-p (ip-u32)
  "Reject bogon/non-unicast lease IPs (0/8, 127/8, 224/4, 255.255.255.255)."
  (let ((top (ash ip-u32 -24)))
    (and (not (eql top 0))
         (not (eql top 127))
         (< top 224)
         (not (eql ip-u32 #xFFFFFFFF)))))

(defun mask-vector-to-u32 (mask-vec)
  (logior (ash (aref mask-vec 0) 24)
          (ash (aref mask-vec 1) 16)
          (ash (aref mask-vec 2) 8)
          (aref mask-vec 3)))

(defun valid-dhcp-netmask-p (mask-vec)
  "Return T if MASK-VEC is a 4-byte contiguous non-zero IPv4 netmask."
  (when (and (vectorp mask-vec) (>= (length mask-vec) 4))
    (let* ((m (mask-vector-to-u32 mask-vec))
           (inv (logxor #xFFFFFFFF m)))
      ;; Non-zero and inverted bits form (2^k - 1), i.e. contiguous 1s followed by 0s.
      (and (not (zerop m))
           (zerop (logand inv (1+ inv)))))))

(defun make-xid ()
  (logand #xFFFFFFFF (+ #x10000000 (random #xEFFFFFFF))))

(defun dhcp-parameter-request-option ()
  (make-dhcp-option +opt-parameter-request-list+
                    #(#.+opt-netmask+ #.+opt-router+ #.+opt-dns-servers+
                      #.+opt-domain-name+ #.+opt-ntp-servers+
                      #.+opt-custom-mezzano-server+)))

(defun dhcp-receive-reply (connection xid mac deadline)
  "Wait until DEADLINE for a valid DHCP reply matching XID and MAC.
Returns (VALUES reply-packet decoded-options msg-type) or NIL on timeout."
  (loop
    (let ((remaining (- deadline (get-universal-time))))
      (when (<= remaining 0)
        (return nil))
      (let ((pkt (net:receive connection :timeout remaining)))
        (when (not pkt)
          (return nil))
        (when (valid-dhcp-reply-p pkt xid mac)
          (let ((opts (decode-all-options pkt)))
            (return (values pkt opts (get-option-msg-type opts)))))))))

(defun make-lease-from-ack (interface xid yiaddr offer-options ack ack-options fallback-server)
  (let* ((final-yiaddr (let ((a (ub32ref/be ack 16)))
                         (if (zerop a) yiaddr a)))
         (raw-netmask (or (get-option ack-options +opt-netmask+)
                          (get-option offer-options +opt-netmask+)))
         (netmask (if (valid-dhcp-netmask-p raw-netmask)
                      raw-netmask
                      (make-array 4 :element-type '(unsigned-byte 8)
                                    :initial-contents '(255 255 255 0))))
         (gateway (or (get-option ack-options +opt-router+)
                      (get-option offer-options +opt-router+)))
         (dns (or (get-option ack-options +opt-dns-servers+)
                  (get-option offer-options +opt-dns-servers+)))
         (server (or (get-option ack-options +opt-dhcp-server+)
                     fallback-server))
         (ntp (or (get-option ack-options +opt-ntp-servers+)
                  (get-option offer-options +opt-ntp-servers+)))
         (mez (or (get-option ack-options +opt-custom-mezzano-server+)
                  (get-option offer-options +opt-custom-mezzano-server+)))
         (lease-opt (or (get-option ack-options +opt-lease-time+)
                        (get-option offer-options +opt-lease-time+))))
    (when (not (valid-dhcp-ip-p final-yiaddr))
      (return-from make-lease-from-ack nil))
    (make-instance 'dhcp-lease
                   :ip-address (ipv4-octets final-yiaddr)
                   :netmask netmask
                   :gateway gateway
                   :dns-servers dns
                   :dhcp-server server
                   :interface interface
                   :ntp-servers ntp
                   :mezzano-server mez
                   :lease-timestamp (get-universal-time)
                   :lease-timeout (parse-lease-time lease-opt)
                   :xid xid)))

(defun acquire-lease (interface)
  (when (not (mezzano.driver.network-card:link-up-p interface))
    (return-from acquire-lease nil))
  (let ((connection (make-instance 'mezzano.network.udp::udp4-connection
                                   :remote-address mezzano.network.ip:+ipv4-broadcast-source+
                                   :remote-port +dhcp-server-port+
                                   :local-address mezzano.network.ip:+ipv4-broadcast-local-network+
                                   :local-port +dhcp-client-port+))
        (mac (mezzano.network.ethernet:ethernet-mac interface))
        (xid (make-xid)))
    (mezzano.supervisor:with-mutex (mezzano.network.udp::*udp-connection-lock*)
      (push connection mezzano.network.udp::*udp-connections*))
    (unwind-protect
         (progn
           (dhcp-send interface
                      (list (make-dhcp-option +opt-dhcp-message-type+ +dhcp-discover+)
                            (make-dhcp-option +opt-host-name+ "mezzano")
                            (dhcp-parameter-request-option))
                      xid)
           (let ((offer-deadline (+ (get-universal-time) 4)))
             (loop
               (multiple-value-bind (offer options msg-type)
                   (dhcp-receive-reply connection xid mac offer-deadline)
                 (when (not offer)
                   (return-from acquire-lease nil))
                 (let* ((siaddr (ub32ref/be offer 20))
                        (yiaddr (ub32ref/be offer 16))
                        (dhcpserver (or (get-option options +opt-dhcp-server+)
                                        (and (not (zerop siaddr)) (ipv4-octets siaddr)))))
                   (when (and (eql msg-type +dhcp-offer+)
                              (valid-dhcp-ip-p yiaddr))
                     (let* ((oaddr (ipv4-octets yiaddr))
                            (req-options
                              (remove nil
                                      (list (make-dhcp-option +opt-dhcp-message-type+ +dhcp-request+)
                                            (make-dhcp-option +opt-ip-address+ oaddr)
                                            (when (and dhcpserver (= (length dhcpserver) 4))
                                              (make-dhcp-option +opt-dhcp-server+ dhcpserver))
                                            (make-dhcp-option +opt-host-name+ "mezzano")
                                            (dhcp-parameter-request-option)))))
                       (dhcp-send interface req-options xid)
                       (let ((ack-deadline (+ (get-universal-time) 4)))
                         (loop
                           (multiple-value-bind (ack ack-options confirmation)
                               (dhcp-receive-reply connection xid mac ack-deadline)
                             (when (not ack)
                               (return-from acquire-lease nil))
                             (cond ((eql confirmation +dhcp-nak+)
                                    (return-from acquire-lease nil))
                                   ((eql confirmation +dhcp-ack+)
                                    (return-from acquire-lease
                                      (make-lease-from-ack interface xid yiaddr options
                                                           ack ack-options dhcpserver))))))))))))))
      (net:disconnect connection))))

(defun apply-ack-to-lease (lease reply reply-options)
  "Update LEASE from a renewal/rebind DHCPACK. Returns (VALUES lease changed-p)."
  (let ((changed nil)
        (new-yiaddr (ub32ref/be reply 16))
        (new-mask (get-option reply-options +opt-netmask+))
        (new-gw (get-option reply-options +opt-router+))
        (new-dns (get-option reply-options +opt-dns-servers+))
        (new-srv (get-option reply-options +opt-dhcp-server+)))
    (when (and (valid-dhcp-ip-p new-yiaddr)
               (not (eql new-yiaddr (ub32ref/be (ip-address lease) 0))))
      (setf (slot-value lease 'ip-address) (ipv4-octets new-yiaddr)
            changed t))
    (when (and (valid-dhcp-netmask-p new-mask)
               (not (equalp new-mask (netmask lease))))
      (setf (slot-value lease 'netmask) new-mask
            changed t))
    (when (and new-gw (>= (length new-gw) 4)
               (not (equalp new-gw (gateway lease))))
      (setf (slot-value lease 'gateway) new-gw
            changed t))
    (when (and new-dns (>= (length new-dns) 4)
               (not (equalp new-dns (dns-servers lease))))
      (setf (slot-value lease 'dns-servers) new-dns
            changed t))
    (when (and new-srv (>= (length new-srv) 4))
      (setf (slot-value lease 'dhcp-server) new-srv))
    (setf (lease-timestamp lease) (get-universal-time)
          (lease-timeout lease)
          (parse-lease-time (get-option reply-options +opt-lease-time+)))
    (values lease changed)))

(defmethod renew-lease ((lease dhcp-lease) &key (rebind nil))
  "Attempt to renew (unicast, or broadcast if REBIND is true) LEASE.
Returns (VALUES lease-or-nil nak-p changed-p)."
  (let* ((iface (interface lease))
         (mac (mezzano.network.ethernet:ethernet-mac iface))
         (xid (make-xid))
         (ciaddr (ub32ref/be (ip-address lease) 0))
         (options (list (make-dhcp-option +opt-dhcp-message-type+ +dhcp-request+)
                        (dhcp-parameter-request-option)))
         (server-opt (dhcp-server lease))
         (can-unicast (and (not rebind) server-opt (>= (length server-opt) 4)))
         ;; Always listen on wildcard remote/local port 68 so broadcast REBIND replies
         ;; from backup or relayed DHCP servers are received (validated by XID + MAC).
         (rx-conn (make-instance 'mezzano.network.udp::udp4-connection
                                 :remote-address mezzano.network.ip:+ipv4-broadcast-source+
                                 :remote-port +dhcp-server-port+
                                 :local-address mezzano.network.ip:+ipv4-broadcast-local-network+
                                 :local-port +dhcp-client-port+))
         (tx-conn (when can-unicast
                    (make-instance 'mezzano.network.udp::udp4-connection
                                   :remote-address (convert-to-ipv4-address server-opt)
                                   :remote-port +dhcp-server-port+
                                   :local-address (convert-to-ipv4-address (ip-address lease))
                                   :local-port +dhcp-client-port+))))
    (mezzano.supervisor:with-mutex (mezzano.network.udp::*udp-connection-lock*)
      (push rx-conn mezzano.network.udp::*udp-connections*))
    (unwind-protect
         (progn
           (cond (can-unicast
                  (let ((packet (build-dhcp-packet :xid xid
                                                   :mac-address mac
                                                   :options options
                                                   :ciaddr ciaddr
                                                   :broadcast nil)))
                    (ignore-errors (net:send packet tx-conn))))
                 (t
                  (dhcp-send iface options xid :ciaddr ciaddr :broadcast t)))
           (let ((deadline (+ (get-universal-time) 4)))
             (loop
               (multiple-value-bind (reply reply-options msg-type)
                   (dhcp-receive-reply rx-conn xid mac deadline)
                 (when (not reply)
                   (return (values nil nil nil)))
                 (cond ((eql msg-type +dhcp-nak+)
                        (return (values nil t nil)))
                       ((eql msg-type +dhcp-ack+)
                        (multiple-value-bind (updated changed)
                            (apply-ack-to-lease lease reply reply-options)
                          (return (values updated nil changed)))))))))
      (net:disconnect rx-conn))))

(defclass interaction ()
  ((%thread :initarg :thread :reader thread)
   (%lease :initarg :lease :accessor lease)))

;; This hash table is only modified from the network serial queue,
;; so can safely be left unsynchronized.
(defvar *dhcp-interactions* (make-hash-table))

(defun netmask-to-prefix-length (netmask)
  (cond ((valid-dhcp-netmask-p netmask)
         (- 32 (integer-length (logxor #xFFFFFFFF (mask-vector-to-u32 netmask)))))
        (t 24)))

(defun configure-interface-1 (interface lease)
  (let ((interaction (gethash interface *dhcp-interactions*))
        (local-ip (convert-to-ipv4-address (ip-address lease)))
        (prefix-length (netmask-to-prefix-length (netmask lease))))
    (when (not interaction)
      (return-from configure-interface-1 nil))
    (setf (lease interaction) lease)
    (format t "DHCP lease acquired for ~A~%" interface)
    (format t "  ip: ~A/~D~%" local-ip prefix-length)
    ;; Bring interface up.
    (mezzano.network.ip::ifup interface local-ip prefix-length)
    ;; Add routes: local network + optional default gateway.
    (mezzano.network.ip:add-route
     (mezzano.network.ip:address-network local-ip prefix-length)
     prefix-length
     interface
     interface)
    (let ((gateway (gateway lease)))
      (when (and gateway (>= (length gateway) 4))
        (let ((gw-addr (convert-to-ipv4-address gateway)))
          (format t "  gateway: ~A~%" gw-addr)
          (mezzano.network.ip:add-route "0.0.0.0" 0 gw-addr interface))))
    ;; Register all DNS servers provided in option 6 (4 bytes each).
    (mezzano.network.dns::remove-dns-servers-for-tag interface)
    (let ((dns-opt (dns-servers lease)))
      (when (and dns-opt (>= (length dns-opt) 4))
        (loop for off from 0 below (- (length dns-opt) 3) by 4
              for dns-addr = (convert-to-ipv4-address dns-opt off)
              do (format t "  dns: ~A~%" dns-addr)
                 (mezzano.network.dns:add-dns-server dns-addr interface))))
    ;; Announce our MAC/IP on the local switch immediately.
    (ignore-errors
      (mezzano.network.arp::send-gratuitous-arp interface))))

(defun deconfigure-interface-1 (interface)
  (let* ((interaction (gethash interface *dhcp-interactions*))
         (lease (and interaction (lease interaction))))
    (when lease
      (let ((local-ip (convert-to-ipv4-address (ip-address lease)))
            (prefix-length (netmask-to-prefix-length (netmask lease))))
        (mezzano.network.ip:remove-route
         (mezzano.network.ip:address-network local-ip prefix-length)
         prefix-length
         interface)
        (let ((gateway (gateway lease)))
          (when (and gateway (>= (length gateway) 4))
            (mezzano.network.ip:remove-route "0.0.0.0" 0 interface)))
        (mezzano.network.dns::remove-dns-servers-for-tag interface))
      (setf (lease interaction) nil))
    ;; Always tear down IPv4 interface state so stale NICs never leak across reboots/detach.
    (mezzano.network.ip::ifdown interface)))

(defun wait-for-link-or-timeout (interface seconds &optional (expected-link :any))
  "Wait up to SECONDS for a link-change event on INTERFACE.
If EXPECTED-LINK is :UP or :DOWN and the link already differs after clearing the
event latch, return T immediately so carrier transitions are never swallowed."
  (let ((evt (mezzano.driver.network-card:link-change-event interface)))
    (setf (mezzano.sync:event-state evt) nil)
    (let ((up (mezzano.driver.network-card:link-up-p interface)))
      (when (or (and (eql expected-link :up) (not up))
                (and (eql expected-link :down) up))
        (return-from wait-for-link-or-timeout t)))
    (let ((ready (mezzano.sync:wait-for-objects-with-timeout (max 0 seconds) evt)))
      (when ready
        (setf (mezzano.sync:event-state evt) nil)
        t))))

(defun wait-for-link-up (interface)
  (loop while (not (mezzano.driver.network-card:link-up-p interface)) do
    (wait-for-link-or-timeout interface 1.0 :down)))

(defun start-dhcp-interaction (interface)
  (mezzano.supervisor:make-thread
   #'(lambda ()
       (loop with lease do
         (mezzano.sync.dispatch:dispatch-sync
          (lambda ()
            (deconfigure-interface-1 interface))
          net::*network-serial-queue*)
         ;; Acquire lease with exponential backoff (1s, 2s, 4s, 8s, 16s, 30s),
         ;; waking immediately if the physical Ethernet link comes up.
         (loop for pause = 1 then (min 30 (* 2 pause))
               until lease do
                 (wait-for-link-up interface)
                 (setf lease (acquire-lease interface))
                 (when (not lease)
                   (when (wait-for-link-or-timeout interface pause :up)
                     (setf pause 1))))
         (when (and (mezzano-server lease)
                    (>= (length (mezzano-server lease)) 4))
           (setf sys.int::*file-server-host-ip*
                 (convert-to-ipv4-address (mezzano-server lease))))
         (mezzano.sync.dispatch:dispatch-sync
          (lambda ()
            (configure-interface-1 interface lease))
          net::*network-serial-queue*)
         ;; RFC 2131 §4.4.5 lease lifecycle: BOUND -> RENEWING (T1=50%) -> REBINDING (T2=87.5%) -> EXPIRED.
         ;; Never tear down an active lease at T1 on a transient renewal timeout.
         (loop while lease do
           (let* ((start-time (lease-timestamp lease))
                  (duration (lease-timeout lease))
                  (t1-time (+ start-time (max 30 (truncate duration 2))))
                  (t2-time (+ start-time (max 45 (truncate (* duration 7) 8))))
                  (exp-time (+ start-time duration))
                  (now (get-universal-time)))
             (cond ((not (mezzano.driver.network-card:link-up-p interface))
                    ;; Carrier lost; drop lease and wait for link up.
                    (setf lease nil))
                   ((>= now exp-time)
                    ;; Lease truly expired at 100%; drop and re-acquire.
                    (setf lease nil))
                   ((< now t1-time)
                    ;; BOUND: wait until T1 or carrier change.
                    (let ((link-changed (wait-for-link-or-timeout interface (- t1-time now) :up)))
                      (when (and link-changed
                                 (not (mezzano.driver.network-card:link-up-p interface)))
                        (setf lease nil))))
                   (t
                    ;; RENEWING (T1..T2, unicast) or REBINDING (T2..EXP, broadcast).
                    (let ((rebind-p (>= now t2-time)))
                      (multiple-value-bind (renewed nak-p changed-p)
                          (renew-lease lease :rebind rebind-p)
                        (cond (nak-p
                               ;; Explicit DHCPNAK: immediately drop and re-acquire.
                               (setf lease nil))
                              (renewed
                               (setf lease renewed)
                               (when changed-p
                                 (mezzano.sync.dispatch:dispatch-sync
                                  (lambda ()
                                    (deconfigure-interface-1 interface)
                                    (configure-interface-1 interface lease))
                                  net::*network-serial-queue*)))
                              (t
                               ;; Transient timeout: keep lease active, wait half remaining time (min 10s, max 60s).
                               (let* ((target (if rebind-p exp-time t2-time))
                                      (rem (max 1 (- target (get-universal-time))))
                                      (delay (min rem (max 10 (min 60 (truncate rem 2))))))
                                 (when (and (wait-for-link-or-timeout interface delay :up)
                                            (not (mezzano.driver.network-card:link-up-p interface)))
                                   (setf lease nil)))))))))))))
   :name (format nil "DHCP interaction thread on interface ~A" interface)))

(defmethod net::configure-interface (interface (configuration-type (eql :dhcp)) &key)
  (setf (gethash interface *dhcp-interactions*)
        (make-instance 'interaction
                       :lease nil
                       :thread (start-dhcp-interaction interface))))

(defmethod net::deconfigure-interface (interface (configuration-type (eql :dhcp)) &key)
  (deconfigure-interface-1 interface)
  (let ((interaction (gethash interface *dhcp-interactions*)))
    (when interaction
      (mezzano.supervisor:terminate-thread (thread interaction))
      (remhash interface *dhcp-interactions*))))

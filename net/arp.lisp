;;;; ARP

(in-package :mezzano.network.arp)

(defconstant +arp-op-request+ 1)
(defconstant +arp-op-reply+ 2)

(defconstant +arp-hrd-ethernet+ 1)

(defvar *arp-expiration-time* 600)
(defvar *arp-expiration-timer* nil)
(defconstant +arp-max-entries+ 256)

(defun arp-request-min-interval ()
  (truncate internal-time-units-per-second 2))

;;; The ARP table is an immutable list of entries replaced under *ARP-LOCK*,
;;; allowing lock-free scans on the hot TX path.
;;; Each entry is (interface protocol-type protocol-address network-address expiration-time).
(defvar *arp-table* '())
(defvar *arp-lock* (mezzano.supervisor:make-mutex "ARP table."))
(defvar *arp-last-request* (make-hash-table :test 'equal))

(defun update-arp-expiration-timer ()
  (when *arp-expiration-timer*
    (let ((table *arp-table*))
      (cond (table
             (let* ((now (get-internal-run-time))
                    (min-time (loop for arp in table
                                    minimize (fifth arp)))
                    (delta-sec (ceiling (- min-time now) internal-time-units-per-second)))
               (mezzano.supervisor:timer-arm
                (max 1 delta-sec)
                *arp-expiration-timer*)))
            (t
             (mezzano.supervisor:timer-disarm *arp-expiration-timer*))))))

(defun flush-arp-cache (&optional interface)
  "Clear ARP entries and request rate-limit state for INTERFACE (or all interfaces if NIL)."
  (mezzano.supervisor:with-mutex (*arp-lock*)
    (cond (interface
           (setf *arp-table* (remove interface *arp-table* :key #'first))
           (let ((to-rem '()))
             (maphash (lambda (k v)
                        (declare (ignore v))
                        (when (eql (first k) interface)
                          (push k to-rem)))
                      *arp-last-request*)
             (dolist (k to-rem)
               (remhash k *arp-last-request*))))
          (t
           (setf *arp-table* '())
           (clrhash *arp-last-request*))))
  (update-arp-expiration-timer))

(defun arp-table-update (interface ptype address mac)
  (let* ((now (get-internal-run-time))
         (expiry (+ now (* *arp-expiration-time* internal-time-units-per-second)))
         (updated nil))
    (mezzano.supervisor:with-mutex (*arp-lock*)
      (let ((new-table
              (loop for entry in *arp-table*
                    when (< now (fifth entry))
                      collect (cond ((and (eql (first entry) interface)
                                          (eql (second entry) ptype)
                                          (eql (third entry) address))
                                     (setf updated t)
                                     (list interface ptype address mac expiry))
                                    (t entry)))))
        (when (not updated)
          (when (>= (length new-table) +arp-max-entries+)
            ;; Evict the entry with the earliest expiration timestamp.
            (let ((oldest (first new-table)))
              (dolist (e (rest new-table))
                (when (< (fifth e) (fifth oldest))
                  (setf oldest e)))
              (setf new-table (remove oldest new-table :count 1))))
          (push (list interface ptype address mac expiry) new-table))
        (setf *arp-table* new-table)
        (remhash (list interface ptype address) *arp-last-request*)))
    (update-arp-expiration-timer)
    updated))

(defun arp-valid-mac-p (packet start)
  (and (zerop (logand (aref packet start) 1)) ; reject multicast/broadcast
       (dotimes (i 6 nil)                     ; reject all-zero MAC
         (when (not (zerop (aref packet (+ start i))))
           (return t)))))

(defun arp-valid-sender-p (packet sha-start spa)
  ;; Reject invalid sender IPs (0/8, 127/8, 224/4, 255.255.255.255) and zero/multicast MACs.
  (let ((top-octet (ash spa -24)))
    (and (not (eql top-octet 0))
         (not (eql top-octet 127))
         (< top-octet 224)
         (not (eql spa #xFFFFFFFF))
         (arp-valid-mac-p packet sha-start))))

(defun arp-pending-request-p (interface ptype address)
  (mezzano.supervisor:with-mutex (*arp-lock*)
    (not (null (gethash (list interface ptype address) *arp-last-request*)))))

(defmethod mezzano.network.ethernet:ethernet-receive
    ((ethertype (eql mezzano.network.ethernet:+ethertype-arp+))
     interface packet start end)
  (when (< (- end start) 28)
    (return-from mezzano.network.ethernet:ethernet-receive nil))
  (let* ((htype (ub16ref/be packet (+ start 0)))
         (ptype (ub16ref/be packet (+ start 2)))
         (hlen (aref packet (+ start 4)))
         (plen (aref packet (+ start 5)))
         (oper (ub16ref/be packet (+ start 6)))
         (sha-start (+ start 8))
         (spa-start (+ sha-start hlen))
         (tha-start (+ spa-start plen))
         (tpa-start (+ tha-start hlen))
         (interface-address (mezzano.network.ip:ipv4-interface-address interface nil))
         (address (and interface-address
                       (mezzano.network.ip::ipv4-address-address interface-address))))
    ;; Ethernet hardware type and IPv4.
    (when (and (eql htype +arp-hrd-ethernet+) (eql hlen 6)
               (eql ptype mezzano.network.ethernet:+ethertype-ipv4+) (eql plen 4))
      (let ((spa (ub32ref/be packet spa-start))
            (tpa (ub32ref/be packet tpa-start)))
        (when (arp-valid-sender-p packet sha-start spa)
          (let ((existing (find-if (lambda (e)
                                     (and (eql (first e) interface)
                                          (eql (second e) ptype)
                                          (eql (third e) spa)))
                                   *arp-table*)))
            ;; Cache only existing updates, packets targeting our IP, or solicited replies.
            (when (or existing
                      (and address (eql tpa address))
                      (and (eql oper +arp-op-reply+)
                           (arp-pending-request-p interface ptype spa)))
              (let ((sender-mac (subseq packet sha-start spa-start)))
                (arp-table-update interface ptype spa sender-mac)
                (mezzano.network.ip::arp-table-updated)))))
        (when (and address
                   (eql tpa address)
                   (eql oper +arp-op-request+)
                   (arp-valid-mac-p packet sha-start))
          (let ((mac (mezzano.network.ethernet:ethernet-mac interface)))
            ;; Avoid replying to our own MAC (loop/reflection).
            (when (not (dotimes (i 6 t)
                         (when (not (eql (aref packet (+ sha-start i)) (aref mac i)))
                           (return nil))))
              ;; Build an exact 42-byte Ethernet + ARP reply frame.
              (let ((reply (make-array 42 :element-type '(unsigned-byte 8))))
                (dotimes (i 6)
                  ;; Ethernet dst = requester SHA, src = our MAC
                  (setf (aref reply i) (aref packet (+ sha-start i))
                        (aref reply (+ 6 i)) (aref mac i)
                        ;; ARP SHA = our MAC, THA = requester SHA
                        (aref reply (+ 22 i)) (aref mac i)
                        (aref reply (+ 32 i)) (aref packet (+ sha-start i))))
                (setf (ub16ref/be reply 12) mezzano.network.ethernet:+ethertype-arp+
                      (ub16ref/be reply 14) +arp-hrd-ethernet+
                      (ub16ref/be reply 16) mezzano.network.ethernet:+ethertype-ipv4+
                      (aref reply 18) 6
                      (aref reply 19) 4
                      (ub16ref/be reply 20) +arp-op-reply+
                      (ub32ref/be reply 28) address
                      (ub32ref/be reply 38) spa)
                (mezzano.network.ethernet:transmit-packet interface (list reply))))))))))

(defun send-arp-frame (interface op source-ip target-ip)
  (let ((packet (make-array 42 :element-type '(unsigned-byte 8) :initial-element 0))
        (mac (mezzano.network.ethernet:ethernet-mac interface)))
    (dotimes (i 6)
      (setf (aref packet i) #xFF
            (aref packet (+ 6 i)) (aref mac i)
            (aref packet (+ 22 i)) (aref mac i)))
    (setf (ub32ref/be packet 28) source-ip
          (ub32ref/be packet 38) target-ip
          (ub16ref/be packet 12) mezzano.network.ethernet:+ethertype-arp+
          (ub16ref/be packet 14) +arp-hrd-ethernet+
          (ub16ref/be packet 16) mezzano.network.ethernet:+ethertype-ipv4+
          (aref packet 18) 6
          (aref packet 19) 4
          (ub16ref/be packet 20) op)
    (mezzano.network.ethernet:transmit-packet interface (list packet))))

(defun send-arp (interface ptype address)
  "Send an ARP request packet out onto the wire."
  (unless (eql ptype mezzano.network.ethernet:+ethertype-ipv4+)
    (error "Unsupported protocol type ~S" ptype))
  (let ((if-addr (mezzano.network.ip:ipv4-interface-address interface nil)))
    (when if-addr
      (send-arp-frame interface +arp-op-request+
                      (mezzano.network.ip::ipv4-address-address if-addr)
                      address))))

(defun send-gratuitous-arp (interface)
  "Broadcast a gratuitous ARP announcement for INTERFACE's current IPv4 address."
  (let ((if-addr (mezzano.network.ip:ipv4-interface-address interface nil)))
    (when if-addr
      (let ((ip-int (mezzano.network.ip::ipv4-address-address if-addr)))
        (send-arp-frame interface +arp-op-request+ ip-int ip-int)))))

(defun arp-lookup (interface ptype address)
  "Convert ADDRESS to an Ethernet address.
Returns NIL if there is no fresh entry in the cache, triggering a rate-limited ARP request."
  (let ((if-addr (mezzano.network.ip:ipv4-interface-address interface nil)))
    (when (and if-addr
               (eql (mezzano.network.ip::ipv4-address-address if-addr) address))
      (return-from arp-lookup (mezzano.network.ethernet:ethernet-mac interface))))
  ;; Lock-free scan of immutable *ARP-TABLE*, checking interface and expiration.
  ;; Uses GET-INTERNAL-RUN-TIME (monotonic memory read) instead of GET-UNIVERSAL-TIME (CMOS RTC I/O).
  (let ((now (get-internal-run-time)))
    (dolist (e *arp-table*)
      (when (and (eql (first e) interface)
                 (eql (second e) ptype)
                 (eql (third e) address)
                 (< now (fifth e)))
        (return-from arp-lookup (fourth e)))))
  ;; Rate-limit outbound ARP requests per (interface, destination).
  (let ((now (get-internal-run-time))
        (key (list interface ptype address))
        (min-interval (arp-request-min-interval))
        (should-send nil))
    (mezzano.supervisor:with-mutex (*arp-lock*)
      (when (> (hash-table-count *arp-last-request*) 256)
        (clrhash *arp-last-request*))
      (let ((last (gethash key *arp-last-request*)))
        (when (or (not last)
                  (< now last)
                  (>= (- now last) min-interval))
          (setf (gethash key *arp-last-request*) now
                should-send t))))
    (when should-send
      (send-arp interface ptype address)))
  nil)

(defun arp-expiration ()
  (let ((now (get-internal-run-time)))
    (mezzano.supervisor:with-mutex (*arp-lock*)
      (setf *arp-table*
            (remove-if (lambda (arp)
                         (>= now (fifth arp)))
                       *arp-table*)))
    (update-arp-expiration-timer)))

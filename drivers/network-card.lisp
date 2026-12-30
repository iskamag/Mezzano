;;;; The interface that all network card drivers must conform to.

(defpackage :mezzano.driver.network-card
  (:use :cl)
  (:local-nicknames (:sup :mezzano.supervisor)
                    (:sync :mezzano.sync)
                    (:sys.int :mezzano.internals))
  (:export #:network-card
           #:register-network-card
           #:unregister-network-card
           #:mac-address
           #:mac-address-octets
           #:statistics
           #:mtu
           #:transmit-packet
           #:receive-mailbox
           #:device-received-packet
           #:link-up-p
           #:link-change-event
           #:notify-link-change
           #:rx-dropped
           #:pulse-network-light
           #:packet-length
           #:copy-from-dma
           #:copy-to-dma
           #:copy-packet-to-dma

           #:add-nic-watchers))

(in-package :mezzano.driver.network-card)

(sys.int::defglobal *nics* (sync:make-watchable-set :name "NICs")
  "List of registered NICs.")
(sys.int::defglobal *nic-receive-buffer-capacity* 512
  "The number of received packets that can be buffered by a NIC by default.")

(sys.int::defglobal *last-network-light-time* 0)
(defconstant +network-light-min-interval+ (truncate internal-time-units-per-second 20))

(defun pulse-network-light ()
  "Pulse the supervisor network activity indicator without exceeding 20 Hz."
  (let ((now (get-internal-run-time)))
    (when (or (< now *last-network-light-time*)
              (>= (- now *last-network-light-time*) +network-light-min-interval+))
      (setf *last-network-light-time* now)
      ;; Setting state NIL lights the LED and arms its automatic decay timer.
      (mezzano.supervisor::set-network-light nil))))

(defun packet-length (packet)
  "Return the total byte length of a scatter-gather packet list."
  (let ((total 0))
    (declare (type fixnum total))
    (dolist (elt packet total)
      (incf total (length elt)))))

(defun copy-from-dma (dest dest-start dma-addr count)
  "Copy COUNT octets from DMA virtual address DMA-ADDR into DEST starting at DEST-START."
  (check-type dest (simple-array (unsigned-byte 8) (*)))
  (check-type dest-start fixnum)
  (check-type dma-addr fixnum)
  (check-type count fixnum)
  (assert (and (<= 0 count)
               (<= 0 dest-start)
               (<= (+ dest-start count) (length dest))))
  (locally (declare (optimize (speed 3) (safety 0))
                    (type (simple-array (unsigned-byte 8) (*)) dest)
                    (type fixnum dest-start dma-addr count))
    (let ((words (ash count -3)))
      (declare (type fixnum words))
      (dotimes (w words)
        (declare (type fixnum w))
        (setf (sys.int::ub64ref/le dest (the fixnum (+ dest-start (the fixnum (ash w 3)))))
              (sys.int::memref-unsigned-byte-64 dma-addr w)))
      (loop for i fixnum from (the fixnum (ash words 3)) below count
            do (setf (aref dest (the fixnum (+ dest-start i)))
                     (sys.int::memref-unsigned-byte-8 dma-addr i)))))
  dest)

(defun copy-to-dma (dma-addr src src-start count)
  "Copy COUNT octets from SRC starting at SRC-START into DMA virtual address DMA-ADDR."
  (check-type src (simple-array (unsigned-byte 8) (*)))
  (check-type src-start fixnum)
  (check-type dma-addr fixnum)
  (check-type count fixnum)
  (assert (and (<= 0 count)
               (<= 0 src-start)
               (<= (+ src-start count) (length src))))
  (locally (declare (optimize (speed 3) (safety 0))
                    (type (simple-array (unsigned-byte 8) (*)) src)
                    (type fixnum src-start dma-addr count))
    (let ((words (ash count -3)))
      (declare (type fixnum words))
      (dotimes (w words)
        (declare (type fixnum w))
        (setf (sys.int::memref-unsigned-byte-64 dma-addr w)
              (sys.int::ub64ref/le src (the fixnum (+ src-start (the fixnum (ash w 3)))))))
      (loop for i fixnum from (the fixnum (ash words 3)) below count
            do (setf (sys.int::memref-unsigned-byte-8 dma-addr i)
                     (aref src (the fixnum (+ src-start i)))))))
  count)

(defun copy-packet-to-dma (dma-addr packet)
  "Copy a scatter-gather packet list directly into DMA virtual address DMA-ADDR.
Returns the total number of bytes copied."
  (let ((offset 0))
    (declare (type fixnum offset))
    (dolist (part packet offset)
      (when part
        (let ((part-len (length part)))
          (declare (type fixnum part-len))
          (cond ((zerop part-len))
                ((typep part '(simple-array (unsigned-byte 8) (*)))
                 (copy-to-dma (the fixnum (+ (the fixnum dma-addr) offset)) part 0 part-len)
                 (incf offset part-len))
                (t
                 (dotimes (i part-len)
                   (setf (sys.int::memref-unsigned-byte-8 dma-addr offset) (aref part i))
                   (incf offset)))))))))

(sys.int::defglobal *netmangler-receive-duplicate* nil
  "If true, then received packets will be duplicated.")
(sys.int::defglobal *netmangler-receive-drop-probability* nil
  "Probability that the network stack will drop a received packet.
Should be NIL to disable dropping or a (REAL 0 1) to enable, with higher values
corresponding to higher chances of a packet being dropped.")
(sys.int::defglobal *netmangler-receive-drop-count* 0)
(sys.int::defglobal *netmangler-transmit-duplicate* nil
  "If true, then transmitted packets will be duplicated.")
(sys.int::defglobal *netmangler-transmit-drop-probability* nil
  "Probability that the network stack will drop a transmitted packet.")
(sys.int::defglobal *netmangler-transmit-drop-count* 0)
(declaim (type fixnum
               *netmangler-receive-drop-count*
               *netmangler-transmit-drop-count*)
         (type (or null (real 0 1))
               *netmangler-receive-drop-probability*
               *netmangler-transmit-drop-probability*))

(defclass network-card ()
  ((%received-packets :reader receive-mailbox)
   (%link-change-event :reader link-change-event)
   (%mac-octets :initform nil :accessor %mac-octets)
   (%rx-dropped :initform 0 :accessor rx-dropped))
  (:documentation "Base class of all network cards."))

(defgeneric link-up-p (nic)
  (:documentation "Return true if NIC currently has Ethernet carrier/link up.")
  (:method ((nic network-card)) t))

(defun notify-link-change (nic)
  "Signal listeners (such as DHCP) that NIC's physical link state changed."
  (setf (sync:event-state (link-change-event nic)) t))

(defun mac-address-octets (nic)
  "Return a cached 6-octet vector for NIC's MAC address."
  (or (%mac-octets nic)
      (let ((octets (make-array 6 :element-type '(unsigned-byte 8)))
            (mac-int (mac-address nic)))
        (dotimes (i 6)
          (setf (aref octets i) (ldb (byte 8 (* i 8)) mac-int)))
        (setf (%mac-octets nic) octets))))

(defmethod initialize-instance :after ((nic network-card) &key)
  (setf (slot-value nic '%received-packets)
        (sync:make-mailbox :name `(receive-mailbox ,nic)
                           :capacity *nic-receive-buffer-capacity*)
        (slot-value nic '%link-change-event)
        (sync:make-event :name `(link-change-event ,nic)
                         :state nil)))

(defmethod print-object ((object network-card) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (format stream "~/mezzano.network.ethernet:format-mac-address/"
            (mac-address object))))

(defun register-network-card (device)
  "Register a new NIC."
  (check-type device network-card)
  (sup:debug-print-line "Registered NIC " device " with MAC " (mac-address device))
  (sync:watchable-set-add-item device *nics*))

(defun unregister-network-card (device)
  "Unregister a NIC."
  (sup:debug-print-line "Unregistered NIC " device " with MAC " (mac-address device))
  (sync:watchable-set-rem-item device *nics*))

(defun add-nic-watchers (add-mbox rem-mbox)
  "Add mailboxes to watch for NIC registration & unregistration.
All currently registered NICs will immediately be sent to ADD-MBOX."
  (sync:watchable-set-add-watcher add-mbox rem-mbox *nics*))

(defgeneric mac-address (nic)
  (:documentation "Return the MAC address of NIC."))
(defgeneric statistics (nic)
  (:documentation "Return various bits of information about NIC.
1st value: total number of octets received.
2nd value: total number of packets received.
3rd value: total number of receive errors.
4th value: total number of octets transmitted.
5th value: total number of packets transmitted.
6th value: total number of transmit errors.
7th value: total number of collisions detected."))
(defgeneric mtu (nic)
  (:documentation "Return the MTU of the NIC."))

(defgeneric transmit-packet (nic packet)
  (:documentation "Transmit a packet on NIC."))

(defmethod transmit-packet :around (nic packet)
  (let ((prob *netmangler-transmit-drop-probability*))
    (when (and prob (< (random 1.0) prob))
      (sys.int::atomic-incf *netmangler-transmit-drop-count*)
      (return-from transmit-packet)))
  (pulse-network-light)
  (call-next-method)
  (when *netmangler-transmit-duplicate*
    (call-next-method)))

(defun device-received-packet (nic packet)
  "Helper function that should be called by NIC's driver when a packet is received."
  (pulse-network-light)
  (let ((prob *netmangler-receive-drop-probability*))
    (when (and prob (< (random 1.0) prob))
      (sys.int::atomic-incf *netmangler-receive-drop-count*)
      (return-from device-received-packet)))
  (when (not (sync:mailbox-send packet (receive-mailbox nic) :wait-p nil))
    (incf (rx-dropped nic)))
  (when *netmangler-receive-duplicate*
    (sync:mailbox-send packet (receive-mailbox nic) :wait-p nil)))

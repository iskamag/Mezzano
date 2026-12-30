;;;; Ethernet packet handling

(in-package :mezzano.network.ethernet)

(defconstant +ethertype-ipv4+ #x0800)
(defconstant +ethertype-arp+  #x0806)
(defconstant +ethertype-ipv6+ #x86DD)

(defparameter *ethernet-broadcast* (make-array 6 :element-type '(unsigned-byte 8)
                                               :initial-element #xFF))

(defun ethernet-mac (nic)
  (mezzano.driver.network-card:mac-address-octets nic))

(declaim (inline mac-equal-p))
(defun mac-equal-p (a b)
  (declare (type (simple-array (unsigned-byte 8) (*)) a b)
           (optimize (speed 3) (safety 0)))
  (and (eql (aref a 0) (aref b 0))
       (eql (aref a 1) (aref b 1))
       (eql (aref a 2) (aref b 2))
       (eql (aref a 3) (aref b 3))
       (eql (aref a 4) (aref b 4))
       (eql (aref a 5) (aref b 5))))

(defun format-mac-address (stream mac &optional colon-p at-sign-p)
  (declare (ignore colon-p at-sign-p))
  (format stream "~2,'0X:~2,'0X:~2,'0X:~2,'0X:~2,'0X:~2,'0X"
          (ldb (byte 8 0) mac)
          (ldb (byte 8 8) mac)
          (ldb (byte 8 16) mac)
          (ldb (byte 8 24) mac)
          (ldb (byte 8 32) mac)
          (ldb (byte 8 40) mac)))

(defgeneric ethernet-receive (ethertype interface packet start end))

(defmethod ethernet-receive (ethertype interface packet start end)
  nil)

(defun receive-ethernet-packet (interface packet)
  (let ((len (length packet)))
    (when (< len 14)
      (return-from receive-ethernet-packet nil))
    (ethernet-receive (ub16ref/be packet 12) interface packet 14 len)))

(defun ethernet-loopback (interface packet)
  (let ((loopback-packet (make-array (net::packet-length packet)
                                     :element-type '(unsigned-byte 8))))
    (net::copy-packet loopback-packet packet)
    ;; Route through bounded loopback mailbox so deferred TCP ACKs are flushed at batch end.
    (net::enqueue-loopback-packet interface loopback-packet)))

(defun transmit-ethernet-packet (interface destination ethertype packet)
  (check-type destination (simple-array (unsigned-byte 8) (*)))
  (assert (>= (length destination) 6))
  (let* ((ethernet-header (make-array 14 :element-type '(unsigned-byte 8)))
         (packet (cons ethernet-header packet))
         (source (ethernet-mac interface)))
    (declare (type (simple-array (unsigned-byte 8) (*)) ethernet-header destination source))
    (dotimes (i 6)
      (setf (aref ethernet-header i) (aref destination i)
            (aref ethernet-header (+ i 6)) (aref source i)))
    (setf (ub16ref/be ethernet-header 12) ethertype)
    (cond ((mac-equal-p destination source)
           ;; Loopback, don't hit the wire.
           (ethernet-loopback interface packet))
          ((mac-equal-p destination *ethernet-broadcast*)
           ;; Broadcast, loopback and send over the wire.
           (ethernet-loopback interface packet)
           (transmit-packet interface packet))
          (t ;; Somewhere else.
           (transmit-packet interface packet)))))

(defun transmit-packet (nic packet)
  (mezzano.driver.network-card:transmit-packet nic packet))

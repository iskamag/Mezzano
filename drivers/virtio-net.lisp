;;;; Virtio-net network card driver.

(defpackage :mezzano.driver.virtio-net
  (:use :cl)
  (:local-nicknames (:nic :mezzano.driver.network-card)
                    (:sup :mezzano.supervisor)
                    (:virtio :mezzano.supervisor.virtio)
                    (:sync :mezzano.sync)
                    (:sys.int :mezzano.internals)))

(in-package :mezzano.driver.virtio-net)

;;; Network device feature bits.
(defconstant +virtio-net-f-csum+ 0
  "Device handles packets with partial checksum.")
(defconstant +virtio-net-f-guest-csum+ 1
  "Guest handles packets with partial checksum.")
(defconstant +virtio-net-f-mac+ 5
  "Device has given MAC address.")
(defconstant +virtio-net-f-gso+ 6
  "Device handles packets with any GSO type. (Deprecated)")
(defconstant +virtio-net-f-guest-tso4+ 7
  "Guest can receive TSOv4.")
(defconstant +virtio-net-f-guest-tso6+ 8
  "Guest can receive TSOv6.")
(defconstant +virtio-net-f-guest-ecn+ 9
  "Guest can receive TSO with ECN.")
(defconstant +virtio-net-f-guest-ufo+ 10
  "Guest can receive UFO.")
(defconstant +virtio-net-f-host-tso4+ 11
  "Device can receive TSOv4.")
(defconstant +virtio-net-f-host-tso6+ 12
  "Device can receive TSOv6.")
(defconstant +virtio-net-f-host-ecn+ 13
  "Device can receive TSO with ECN.")
(defconstant +virtio-net-f-host-ufo+ 14
  "Device can receive UFO.")
(defconstant +virtio-net-f-mrg-rxbuf+ 15
  "Guest can merge receive buffers.")
(defconstant +virtio-net-f-status+ 16
  "Configuration status field is available.")
(defconstant +virtio-net-f-ctrl-vq+ 17
  "Control channel is available.")
(defconstant +virtio-net-f-ctrl-rx+ 18
  "Control channel RX mode support.")
(defconstant +virtio-net-f-ctrl-vlan+ 19
  "Control channel VLAN filtering.")
(defconstant +virtio-f-version-1+ 32
  "Virtio 1.0 device compliance.")

(defconstant +virtio-status-features-ok+ #x08)
(defconstant +virtio-ring-used-f-no-notify+ 1)

(defconstant +virtio-net-mac+ 0
  "MAC address field, 6 octets.")
(defconstant +virtio-net-status+ 6
  "Link status field, 2 octets (present when VIRTIO_NET_F_STATUS negotiated).")
(defconstant +virtio-net-s-link-up+ 1)

(defconstant +virtio-net-receiveq+ 0
  "The RX virtqueue index.")
(defconstant +virtio-net-transmitq+ 1
  "The TX virtqueue index.")

(defconstant +virtio-net-mtu+ 1514)

(defconstant +virtio-net-legacy-hdr-size+ 10)
(defconstant +virtio-net-modern-hdr-size+ 12)
(defconstant +virtio-net-rx-buffer-size+ #x600
  "Size of one RX packet buffer. As large as one ethernet
packet (1514 bytes), plus a virtio-net header (10 or 12 bytes)
and alignment.")
(defconstant +virtio-net-n-rx-buffers+ 128)
(defconstant +virtio-net-tx-buffer-size+ #x600
  "Size of one TX packet buffer. As large as one ethernet
packet (1514 bytes), plus a virtio-net header (10 or 12 bytes)
and alignment.")
(defconstant +virtio-net-n-tx-buffers+ 128)
(defconstant +virtio-net-rx-batch-limit+ 64)

(defclass virtio-net (nic:network-card)
  ((%mac :accessor virtio-net-mac :reader nic:mac-address)
   (%virtio-device :accessor virtio-net-virtio-device :initarg :virtio-device)
   (%hdr-size :accessor virtio-net-hdr-size :initform +virtio-net-legacy-hdr-size+)
   (%status-feature-p :accessor virtio-net-status-feature-p :initform nil)
   (%last-link-up :accessor virtio-net-last-link-up :initform nil)
   (%irq-handler :accessor virtio-net-irq-handler :initform nil)
   (%msi-event :accessor virtio-net-msi-event :initform nil)
   (%worker-thread :accessor virtio-net-worker-thread)
   (%kick-lock :accessor virtio-net-kick-lock)
   (%tx-lock :accessor virtio-net-tx-lock)
   (%tx-free-event :accessor virtio-net-tx-free-event)
   (%tx-virt :accessor virtio-net-tx-virt :initform nil)
   (%tx-phys :accessor virtio-net-tx-phys :initform nil)
   (%tx-pages :accessor virtio-net-tx-pages :initform 0)
   (%tx-n-buffers :accessor virtio-net-tx-n-buffers :initform 0)
   (%tx-free-stack :accessor virtio-net-tx-free-stack :initform nil)
   (%tx-free-count :accessor virtio-net-tx-free-count :initform 0)
   (%tx-irq-enabled :accessor virtio-net-tx-irq-enabled :initform nil)
   (%rx-virt :accessor virtio-net-rx-virt :initform nil)
   (%rx-phys :accessor virtio-net-rx-phys :initform nil)
   (%rx-pages :accessor virtio-net-rx-pages :initform 0)
   (%rx-n-buffers :accessor virtio-net-rx-n-buffers :initform 0)
   (%total-rx-bytes :accessor virtio-net-total-rx-bytes :initform 0)
   (%total-tx-bytes :accessor virtio-net-total-tx-bytes :initform 0)
   (%total-rx-packets :accessor virtio-net-total-rx-packets :initform 0)
   (%total-tx-packets :accessor virtio-net-total-tx-packets :initform 0)
   (%total-rx-errors :accessor virtio-net-total-rx-errors :initform 0)
   (%total-tx-errors :accessor virtio-net-total-tx-errors :initform 0)))

(defun virtio-net-boot-id (nic)
  (virtio:virtio-device-boot-id (virtio-net-virtio-device nic)))

(defmacro with-virtio-net-access ((nic &optional (inaccessible-form '(throw 'nic-detached nil))) &body body)
  `(sup:with-device-access ((virtio-net-boot-id ,nic) ,inaccessible-form)
     ,@body))

(declaim (inline virtio-net-memory-barrier))
(defun virtio-net-memory-barrier ()
  ;; Full Store-Load / Load-Load / Store-Store DMA memory barrier.
  ;; On x86-64, sys.int::dma-write-barrier executes MFENCE; on ARM64, DSB OSH.
  #+x86-64 (sys.int::dma-write-barrier)
  #+arm64 (sup::%dsb.osh)
  #-(or x86-64 arm64) (sys.int::dma-write-barrier))

(defun virtio-net-kick (nic dev vq-id)
  ;; Serialize virtio-kick across RX and TX queues because Virtio 1.0
  ;; PCI transport writes the shared common-cfg queue-select register.
  (sup:with-mutex ((virtio-net-kick-lock nic))
    (virtio:virtio-kick dev vq-id)))

(defun virtio-net-maybe-kick (nic dev vq vq-id)
  ;; Full barrier ensures avail->idx store is visible before reading used->flags.
  (virtio-net-memory-barrier)
  (when (zerop (logand (virtio:virtio-ring-used-flags vq)
                       +virtio-ring-used-f-no-notify+))
    (virtio-net-kick nic dev vq-id)))

(defun virtio-net-receive-processing (nic)
  (let* ((dev (virtio-net-virtio-device nic))
         (rx-queue (virtio:virtio-virtqueue dev +virtio-net-receiveq+))
         (rx-virt (virtio-net-rx-virt nic))
         (hdr-size (virtio-net-hdr-size nic))
         (qsize (virtio:virtqueue-size rx-queue))
         (max-id (* (virtio-net-rx-n-buffers nic) 2)))
    (when (not rx-virt)
      (return-from virtio-net-receive-processing))
    (loop
      (let ((done nil))
        (with-virtio-net-access (nic)
          (virtio:virtio-ring-disable-interrupts rx-queue)
          (let ((refilled 0))
            (declare (type fixnum refilled))
            (dotimes (i +virtio-net-rx-batch-limit+)
              (when (eql (virtio:virtio-ring-used-idx rx-queue)
                         (virtio:virtqueue-last-seen-used rx-queue))
                (return))
              ;; Order used->idx load before reading used->ring and DMA payload.
              (virtio-net-memory-barrier)
              (let* ((last-seen (virtio:virtqueue-last-seen-used rx-queue))
                     (ring-entry (rem last-seen qsize))
                     (id (virtio:virtio-ring-used-elem-id rx-queue ring-entry))
                     (len (virtio:virtio-ring-used-elem-len rx-queue ring-entry))
                     (pkt-len (- len hdr-size)))
                (cond ((and (< id max-id)
                            (evenp id)
                            (<= 14 pkt-len +virtio-net-mtu+))
                       (let ((packet (make-array pkt-len :element-type '(unsigned-byte 8)))
                             (rx-addr (+ rx-virt
                                         (* (ash id -1) +virtio-net-rx-buffer-size+)
                                         hdr-size)))
                         (nic:copy-from-dma packet 0 rx-addr pkt-len)
                         (incf (virtio-net-total-rx-bytes nic) pkt-len)
                         (incf (virtio-net-total-rx-packets nic))
                         (virtio:virtio-ring-add-to-avail-ring rx-queue id)
                         (setf (virtio:virtqueue-last-seen-used rx-queue)
                               (ldb (byte 16 0) (1+ last-seen)))
                         (incf refilled)
                         (nic:device-received-packet nic packet)))
                      (t
                       (incf (virtio-net-total-rx-errors nic))
                       (when (and (< id max-id) (evenp id))
                         (virtio:virtio-ring-add-to-avail-ring rx-queue id)
                         (incf refilled))
                       (setf (virtio:virtqueue-last-seen-used rx-queue)
                             (ldb (byte 16 0) (1+ last-seen)))))))
            (when (plusp refilled)
              (virtio-net-maybe-kick nic dev rx-queue +virtio-net-receiveq+))
            (when (eql (virtio:virtio-ring-used-idx rx-queue)
                       (virtio:virtqueue-last-seen-used rx-queue))
              ;; Re-enable interrupts and re-check to close the race window.
              (virtio:virtio-ring-enable-interrupts rx-queue)
              (virtio-net-memory-barrier)
              (when (eql (virtio:virtio-ring-used-idx rx-queue)
                         (virtio:virtqueue-last-seen-used rx-queue))
                (setf done t)))))
        (when done
          (return))))))

(defun virtio-net-reclaim-tx (nic tx-queue)
  "Reclaim all completed TX descriptors. Caller must hold TX lock and device access."
  (let* ((qsize (virtio:virtqueue-size tx-queue))
         (stack (virtio-net-tx-free-stack nic))
         (free-count (virtio-net-tx-free-count nic))
         (max-free (virtio-net-tx-n-buffers nic))
         (max-id (* max-free 2)))
    (declare (type fixnum qsize free-count max-free max-id))
    (loop
      (let ((last-seen (virtio:virtqueue-last-seen-used tx-queue)))
        (when (eql (virtio:virtio-ring-used-idx tx-queue) last-seen)
          (return))
        (virtio-net-memory-barrier)
        (let* ((ring-entry (rem last-seen qsize))
               (id (virtio:virtio-ring-used-elem-id tx-queue ring-entry)))
          (when (and (< id max-id) (evenp id) (< free-count max-free))
            (setf (svref stack free-count) id)
            (incf free-count)))
        (setf (virtio:virtqueue-last-seen-used tx-queue)
              (ldb (byte 16 0) (1+ last-seen)))))
    (setf (virtio-net-tx-free-count nic) free-count)
    free-count))

(defmethod nic:transmit-packet ((nic virtio-net) packet)
  (let ((len (nic:packet-length packet)))
    (when (> len +virtio-net-mtu+)
      (error "Packet exceeds MTU (~D > ~D)." len +virtio-net-mtu+))
    (when (zerop len)
      (return-from nic:transmit-packet))
    (let* ((dev (virtio-net-virtio-device nic))
           (tx-queue (virtio:virtio-virtqueue dev +virtio-net-transmitq+))
           (hdr-size (virtio-net-hdr-size nic))
           (free-event (virtio-net-tx-free-event nic))
           (boot-id (virtio-net-boot-id nic)))
      (loop
        (let ((sent nil)
              (detached nil))
          (sup:with-mutex ((virtio-net-tx-lock nic))
            (with-virtio-net-access (nic (setf detached t))
              (let ((tx-virt (virtio-net-tx-virt nic)))
                (cond ((not tx-virt)
                       (setf detached t))
                      (t
                       (let ((free-count (virtio-net-reclaim-tx nic tx-queue)))
                         (cond ((plusp free-count)
                                (let* ((new-free (1- free-count))
                                       (hdr-desc (svref (virtio-net-tx-free-stack nic) new-free))
                                       (tx-addr (+ tx-virt (* (ash hdr-desc -1) +virtio-net-tx-buffer-size+)))
                                       (pkt-desc (virtio:virtio-ring-desc-next tx-queue hdr-desc)))
                                  (setf (virtio-net-tx-free-count nic) new-free)
                                  ;; Clear the 10- or 12-byte virtio-net header.
                                  (setf (sys.int::memref-unsigned-byte-64 tx-addr 0) 0
                                        (sys.int::memref-unsigned-byte-32 (+ tx-addr 8) 0) 0)
                                  ;; Copy scatter-gather packet directly into DMA bounce buffer.
                                  (nic:copy-packet-to-dma (+ tx-addr hdr-size) packet)
                                  (setf (virtio:virtio-ring-desc-length tx-queue pkt-desc) len)
                                  (incf (virtio-net-total-tx-bytes nic) len)
                                  (incf (virtio-net-total-tx-packets nic))
                                  ;; Keep TX IRQs suppressed while ample ring headroom remains.
                                  (cond ((and (<= new-free 16)
                                              (not (virtio-net-tx-irq-enabled nic)))
                                         (virtio:virtio-ring-enable-interrupts tx-queue)
                                         (setf (virtio-net-tx-irq-enabled nic) t))
                                        ((and (>= new-free 32)
                                              (virtio-net-tx-irq-enabled nic))
                                         (virtio:virtio-ring-disable-interrupts tx-queue)
                                         (setf (virtio-net-tx-irq-enabled nic) nil)))
                                  (virtio:virtio-ring-add-to-avail-ring tx-queue hdr-desc)
                                  (virtio-net-maybe-kick nic dev tx-queue +virtio-net-transmitq+)
                                  (setf sent t)))
                               (t
                                ;; Ring full: arm TX interrupt and prepare to wait outside the lock.
                                (setf (sync:event-state free-event) nil)
                                (when (not (virtio-net-tx-irq-enabled nic))
                                  (virtio:virtio-ring-enable-interrupts tx-queue)
                                  (setf (virtio-net-tx-irq-enabled nic) t))
                                (virtio-net-memory-barrier)
                                ;; Re-check once after arming interrupts.
                                (when (plusp (virtio-net-reclaim-tx nic tx-queue))
                                  (setf (sync:event-state free-event) t))))))))))
          (when (or sent detached)
            (return))
          ;; Wait briefly for TX completion IRQ (or boot epoch change).
          (sync:wait-for-objects-with-timeout 0.01 free-event boot-id))))))

(defmethod nic:statistics ((nic virtio-net))
  (values (virtio-net-total-rx-bytes nic)
          (virtio-net-total-rx-packets nic)
          (+ (virtio-net-total-rx-errors nic) (nic:rx-dropped nic))
          (virtio-net-total-tx-bytes nic)
          (virtio-net-total-tx-packets nic)
          (virtio-net-total-tx-errors nic)
          0))

(defun virtio-net-allocate-tx-descriptors (nic)
  (let* ((dev (virtio-net-virtio-device nic))
         (tx-queue (virtio:virtio-virtqueue dev +virtio-net-transmitq+))
         (hdr-size (virtio-net-hdr-size nic))
         (n-tx-buffers (min +virtio-net-n-tx-buffers+ (truncate (virtio:virtqueue-size tx-queue) 2))))
    (when (<= n-tx-buffers 0)
      (return-from virtio-net-allocate-tx-descriptors nil))
    (let* ((n-pages (ceiling (* n-tx-buffers +virtio-net-tx-buffer-size+) sup::+4k-page-size+))
           (frame (or (sup::allocate-physical-pages n-pages)
                      (return-from virtio-net-allocate-tx-descriptors nil)))
           (phys (* frame sup::+4k-page-size+))
           (virt (sup::convert-to-pmap-address phys))
           (stack (make-array n-tx-buffers)))
      (sup:debug-print-line "Virtio-Net TX buffer at " phys " (" n-tx-buffers " buffers)")
      (setf (virtio-net-tx-virt nic) virt
            (virtio-net-tx-phys nic) phys
            (virtio-net-tx-pages nic) n-pages
            (virtio-net-tx-n-buffers nic) n-tx-buffers
            (virtio-net-tx-free-stack nic) stack
            (virtio-net-tx-free-count nic) n-tx-buffers)
      ;; Allocate descriptors, but don't put them in the avail ring.
      (dotimes (i n-tx-buffers)
        (let ((hdr-desc (virtio:virtio-ring-alloc-descriptor tx-queue))
              (pkt-desc (virtio:virtio-ring-alloc-descriptor tx-queue)))
          (setf (virtio:virtio-ring-desc-address tx-queue hdr-desc) (+ phys (* i +virtio-net-tx-buffer-size+))
                (virtio:virtio-ring-desc-length tx-queue hdr-desc) hdr-size
                (virtio:virtio-ring-desc-flags tx-queue hdr-desc) (ash 1 virtio:+virtio-ring-desc-f-next+)
                (virtio:virtio-ring-desc-next tx-queue hdr-desc) pkt-desc)
          (setf (virtio:virtio-ring-desc-address tx-queue pkt-desc) (+ phys (* i +virtio-net-tx-buffer-size+) hdr-size)
                (virtio:virtio-ring-desc-length tx-queue pkt-desc) (- +virtio-net-tx-buffer-size+ hdr-size)
                (virtio:virtio-ring-desc-flags tx-queue pkt-desc) 0)
          (setf (svref stack i) hdr-desc)))
      ;; Suppress TX interrupts initially; transmit-packet reclaims lazily.
      (virtio:virtio-ring-disable-interrupts tx-queue)
      (setf (virtio-net-tx-irq-enabled nic) nil)))
  t)

(defun virtio-net-allocate-rx-descriptors (nic)
  (let* ((rx-queue (virtio:virtio-virtqueue (virtio-net-virtio-device nic) +virtio-net-receiveq+))
         (hdr-size (virtio-net-hdr-size nic))
         (n-rx-buffers (min +virtio-net-n-rx-buffers+ (truncate (virtio:virtqueue-size rx-queue) 2))))
    (when (<= n-rx-buffers 0)
      (return-from virtio-net-allocate-rx-descriptors nil))
    (let* ((n-pages (ceiling (* n-rx-buffers +virtio-net-rx-buffer-size+) sup::+4k-page-size+))
           (frame (or (sup::allocate-physical-pages n-pages)
                      (return-from virtio-net-allocate-rx-descriptors nil)))
           (phys (* frame sup::+4k-page-size+))
           (virt (sup::convert-to-pmap-address phys)))
      (sup:debug-print-line "Virtio-Net RX buffer at " phys " (" n-rx-buffers " buffers)")
      (setf (virtio-net-rx-virt nic) virt
            (virtio-net-rx-phys nic) phys
            (virtio-net-rx-pages nic) n-pages
            (virtio-net-rx-n-buffers nic) n-rx-buffers)
      ;; Populate the receive virtqueue.
      (dotimes (i n-rx-buffers)
        (let ((hdr-desc (virtio:virtio-ring-alloc-descriptor rx-queue))
              (pkt-desc (virtio:virtio-ring-alloc-descriptor rx-queue)))
          (setf (virtio:virtio-ring-desc-address rx-queue hdr-desc) (+ phys (* i +virtio-net-rx-buffer-size+))
                (virtio:virtio-ring-desc-length rx-queue hdr-desc) hdr-size
                (virtio:virtio-ring-desc-flags rx-queue hdr-desc) (logior (ash 1 virtio:+virtio-ring-desc-f-next+)
                                                                          (ash 1 virtio:+virtio-ring-desc-f-write+))
                (virtio:virtio-ring-desc-next rx-queue hdr-desc) pkt-desc)
          (setf (virtio:virtio-ring-desc-address rx-queue pkt-desc) (+ phys (* i +virtio-net-rx-buffer-size+) hdr-size)
                (virtio:virtio-ring-desc-length rx-queue pkt-desc) (- +virtio-net-rx-buffer-size+ hdr-size)
                (virtio:virtio-ring-desc-flags rx-queue pkt-desc) (ash 1 virtio:+virtio-ring-desc-f-write+))
          (virtio:virtio-ring-add-to-avail-ring rx-queue hdr-desc)))))
  t)

(defun virtio-net-release-buffers (nic)
  ;; Stop device DMA (reset status to 0 + readback) under TX lock before freeing pages.
  (sup:with-mutex ((virtio-net-tx-lock nic))
    (with-virtio-net-access (nic nil)
      (let ((dev (virtio-net-virtio-device nic)))
        (setf (virtio:virtio-device-status dev) virtio:+virtio-status-reset+)
        (virtio:virtio-device-status dev)
        (virtio-net-memory-barrier)
        (when (virtio-net-irq-handler nic)
          (sup:simple-irq-mask (virtio-net-irq-handler nic))))
      (let ((tx-phys (virtio-net-tx-phys nic))
            (tx-pages (virtio-net-tx-pages nic))
            (rx-phys (virtio-net-rx-phys nic))
            (rx-pages (virtio-net-rx-pages nic)))
        (setf (virtio-net-tx-phys nic) nil
              (virtio-net-tx-virt nic) nil
              (virtio-net-tx-pages nic) 0
              (virtio-net-rx-phys nic) nil
              (virtio-net-rx-virt nic) nil
              (virtio-net-rx-pages nic) 0)
        (when (and tx-phys (plusp tx-pages))
          (sup::release-physical-pages (truncate tx-phys sup::+4k-page-size+) tx-pages))
        (when (and rx-phys (plusp rx-pages))
          (sup::release-physical-pages (truncate rx-phys sup::+4k-page-size+) rx-pages))))))

(defun virtio-net-register (device)
  (let ((nic (make-instance 'virtio-net
                            :virtio-device device)))
    (sup:debug-print-line "Detected virtio net device " device)
    (setf (virtio-net-kick-lock nic) (sup:make-mutex `(virtio-net-kick ,nic))
          (virtio-net-tx-lock nic) (sup:make-mutex `(virtio-net-tx ,nic))
          (virtio-net-tx-free-event nic) (sync:make-event :name `(virtio-net-tx-free ,nic) :state t))
    (setf (virtio-net-worker-thread nic)
          (sup:make-thread (lambda ()
                             (virtio-net-worker nic))
                           :name "Virtio-Net NIC worker")))
  t)

(defun virtio-net-worker (nic)
  (when (not (virtio-net-initialize nic))
    (virtio-net-release-buffers nic)
    (virtio:virtio-driver-detached (virtio-net-virtio-device nic))
    (return-from virtio-net-worker))
  (let* ((msi-event (virtio-net-msi-event nic))
         (irq-handler (virtio-net-irq-handler nic))
         (wait-obj (or msi-event irq-handler)))
    (unwind-protect
         (catch 'nic-detached
           (loop
             ;; Wait for an interrupt or the device's boot epoch expiring.
             (sync:wait-for-objects wait-obj (virtio-net-boot-id nic))
             (let ((cfg-changed nil))
               (with-virtio-net-access (nic)
                 (let ((dev (virtio-net-virtio-device nic)))
                   (cond (msi-event
                          ;; Clear edge-triggered MSI-X latch BEFORE draining rings.
                          (setf (sup:event-state msi-event) nil)
                          (when (virtio-net-status-feature-p nic)
                            (let ((up (logtest (virtio:virtio-device-specific-header/16
                                                dev +virtio-net-status+)
                                               +virtio-net-s-link-up+)))
                              (when (not (eql up (virtio-net-last-link-up nic)))
                                (setf (virtio-net-last-link-up nic) up
                                      cfg-changed t)))))
                         (t
                          (let ((status (virtio:virtio-isr-status dev)))
                            (when (logbitp 1 status)
                              (setf cfg-changed t))
                            ;; Acknowledge IRQ before draining RX so edge/level IRQs aren't lost.
                            (virtio:virtio-ack-irq dev status)
                            (sup:simple-irq-unmask irq-handler))))))
               (when cfg-changed
                 (nic:notify-link-change nic)))
             (virtio-net-receive-processing nic)
             ;; Wake any thread blocked waiting for TX descriptor completion.
             (setf (sync:event-state (virtio-net-tx-free-event nic)) t)))
      (setf (sync:event-state (virtio-net-tx-free-event nic)) t)
      (nic:unregister-network-card nic)
      (virtio-net-release-buffers nic)
      (virtio:virtio-driver-detached (virtio-net-virtio-device nic)))))

(defun virtio-net-initialize (nic)
  (sup:with-device-access ((virtio-net-boot-id nic)
                           nil)
    (let ((device (virtio-net-virtio-device nic))
          (modern-p nil))
      ;; Set the driver bit in the status field.
      (setf (virtio:virtio-device-status device) (logior virtio:+virtio-status-acknowledge+
                                                         virtio:+virtio-status-driver+))
      ;; Feature negotiation: require MAC, accept Virtio 1.0 when offered.
      (when (not (virtio:virtio-device-feature device +virtio-net-f-mac+))
        (sup:debug-print-line "Virtio-net feature mismatch (no MAC feature)")
        (setf (virtio:virtio-device-status device) virtio:+virtio-status-failed+)
        (return-from virtio-net-initialize nil))
      (setf (virtio:virtio-driver-feature device +virtio-net-f-mac+) t)
      (when (virtio:virtio-device-feature device +virtio-net-f-status+)
        (setf (virtio:virtio-driver-feature device +virtio-net-f-status+) t
              (virtio-net-status-feature-p nic) t))
      (when (virtio:virtio-device-feature device +virtio-f-version-1+)
        (setf (virtio:virtio-driver-feature device +virtio-f-version-1+) t
              modern-p t
              (virtio-net-hdr-size nic) +virtio-net-modern-hdr-size+))
      (when modern-p
        (setf (virtio:virtio-device-status device) (logior virtio:+virtio-status-acknowledge+
                                                           virtio:+virtio-status-driver+
                                                           +virtio-status-features-ok+))
        (when (zerop (logand (virtio:virtio-device-status device)
                             +virtio-status-features-ok+))
          (sup:debug-print-line "Virtio-net device rejected FEATURES_OK")
          (setf (virtio:virtio-device-status device) virtio:+virtio-status-failed+)
          (return-from virtio-net-initialize nil)))
      ;; Allocate virtqueues.
      (when (not (virtio:virtio-configure-virtqueues device 2))
        (sup:debug-print-line "Unable to configure virtqueues")
        (setf (virtio:virtio-device-status device) virtio:+virtio-status-failed+)
        (return-from virtio-net-initialize nil))
      ;; Attach MSI-X BEFORE reading device-specific config (legacy BAR0 shifts 20->24).
      (let ((msi-event (sup:make-event :name "Virtio-Net IRQ")))
        (if (virtio:virtio-attach-irq-event device msi-event)
            (setf (virtio-net-msi-event nic) msi-event
                  (virtio-net-irq-handler nic) nil)
            (setf (virtio-net-msi-event nic) nil
                  (virtio-net-irq-handler nic) (sup:make-simple-irq (virtio:virtio-device-irq device)))))
      ;; Read the MAC address.
      (let ((mac 0))
        (dotimes (i 6)
          (setf (ldb (byte 8 (* i 8)) mac)
                (virtio:virtio-device-specific-header/8 device (+ +virtio-net-mac+ i))))
        (setf (virtio-net-mac nic) mac))
      (when (virtio-net-status-feature-p nic)
        (setf (virtio-net-last-link-up nic)
              (logtest (virtio:virtio-device-specific-header/16 device +virtio-net-status+)
                       +virtio-net-s-link-up+)))
      (when (not (virtio-net-allocate-tx-descriptors nic))
        (sup:debug-print-line "Unable to allocate TX buffers")
        (setf (virtio:virtio-device-status device) virtio:+virtio-status-failed+)
        (return-from virtio-net-initialize nil))
      (when (not (virtio-net-allocate-rx-descriptors nic))
        (sup:debug-print-line "Unable to allocate RX buffers")
        (setf (virtio:virtio-device-status device) virtio:+virtio-status-failed+)
        (return-from virtio-net-initialize nil))
      ;; Configuration complete, go to DRIVER_OK mode.
      (when (virtio-net-irq-handler nic)
        (sup:simple-irq-attach (virtio-net-irq-handler nic))
        (sup:simple-irq-unmask (virtio-net-irq-handler nic)))
      (setf (virtio:virtio-device-status device) (logior virtio:+virtio-status-acknowledge+
                                                         virtio:+virtio-status-driver+
                                                         (if modern-p +virtio-status-features-ok+ 0)
                                                         virtio:+virtio-status-ok+))
      (virtio-net-kick nic device +virtio-net-receiveq+))
    (nic:register-network-card nic))
  t)

(defmethod nic:link-up-p ((nic virtio-net))
  (if (virtio-net-status-feature-p nic)
      (with-virtio-net-access (nic nil)
        (logtest (virtio:virtio-device-specific-header/16
                  (virtio-net-virtio-device nic)
                  +virtio-net-status+)
                 +virtio-net-s-link-up+))
      t))

(defmethod nic:mtu ((nic virtio-net))
  +virtio-net-mtu+)

(virtio:define-virtio-driver virtio-net virtio-net-register virtio:+virtio-dev-id-net+)

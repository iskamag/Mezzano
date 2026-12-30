;;;; xHCI HID boot protocol. The supervisor owns the controller and rings.
;;;; Only this pageable worker calls the compositor or waits for input.

(in-package :mezzano.driver.usb.xhci)

(defun probe ()
  "Describe currently attached xHCI devices without resetting a live disk."
  (loop for hc in *controllers*
        collect (list :interrupt (controller-interrupt hc)
                      :devices
                      (loop for slot across (controller-slots hc)
                            when slot
                              collect (list :port (slot-port slot)
                                            :slot (slot-id slot)
                                            :vendor (slot-vendor slot)
                                            :product (slot-product slot)
                                            :disk (not (null (slot-in slot)))
                                            :inputs
                                            (loop for ep across (slot-endpoints slot)
                                                  when (and ep (endpoint-kind ep))
                                                    collect (list (endpoint-kind ep)
                                                                  (endpoint-reports ep))))))))

(defun submit-keys (from to releasep)
  (loop for i from 2 below 8
        for usage = (aref from i)
        for key = (aref mezzano.driver.usb.hid::hid-keymap usage)
        when (and (characterp key)
                  (not (find usage to :start 2 :end 8))
                  (not (find usage from :start 2 :end i)))
          do (mezzano.gui.compositor::submit-key key releasep)))

(defun keyboard-report (old new)
  ;; HID 1.11, Appendix B. Keep the last valid state on ErrorRollOver.
  (when (not (loop for i from 2 below 8 thereis (<= 1 (aref new i) 3)))
    (submit-keys old new t)
    (dotimes (bit 8)
      (when (logbitp bit (logxor (aref old 0) (aref new 0)))
        (mezzano.gui.compositor::submit-key
         (aref #(#\Left-Control #\Left-Shift #\Left-Meta #\Left-Super
                 #\Right-Control #\Right-Shift #\Right-Meta #\Right-Super) bit)
         (not (logbitp bit (aref new 0))))))
    (submit-keys new old nil)
    (replace old new :end2 8)))

(defun mouse-report (buffer)
  (flet ((motion (i)
           (let ((byte (aref buffer i)))
             (mezzano.driver.usb.hid::adjust-motion
              (if (logbitp 7 byte) (- byte 256) byte)))))
    (mezzano.gui.compositor::submit-mouse (logand (aref buffer 0) 7)
                                          (motion 1) (motion 2))))

(defun arm-input (ep)
  (let ((slot (endpoint-slot ep))
        (ring (endpoint-ring ep)))
    (when (not (slot-offline slot))
      (setf (endpoint-length ep) nil
            (endpoint-pending ep) (+ (ring-phys ring) (* 16 (ring-tail ring))))
      (enqueue ring (phys (endpoint-dma ep) 4096)
               (endpoint-packet ep) (logior (ash 1 10) #x24))
      (doorbell (slot-hc slot) (slot-id slot) (endpoint-dci ep)))))

(defun deliver-input (ep old buffer)
  (let ((length (endpoint-length ep)))
    (cond ((eq length :error)
           ;; Release keys/buttons on disconnect. Never reuse a halted ring.
           (setf (endpoint-length ep) nil)
           (fill buffer 0)
           (case (endpoint-kind ep)
             (:keyboard (keyboard-report old buffer))
             (:mouse (mouse-report buffer))))
          (length
           (sup:write-fence)
           (let ((addr (virt (endpoint-dma ep) 4096)))
             (dotimes (i (min length 8))
               (setf (aref buffer i) (sys.int::memref-unsigned-byte-8 addr i))))
           (arm-input ep)
           (case (endpoint-kind ep)
             (:keyboard (when (>= length 8) (keyboard-report old buffer)))
             (:mouse (when (>= length 3) (mouse-report buffer))))))))

(defun input-worker (hc)
  (let* ((boot (pci:pci-device-boot-id (controller-device hc)))
         (wake (controller-wake hc))
         (buffer (make-array 8 :element-type '(unsigned-byte 8)))
         (states (loop for ep in (controller-inputs hc)
                       collect (cons ep (make-array 8 :element-type '(unsigned-byte 8)
                                                     :initial-element 0)))))
    (sup:with-device-access (boot nil)
      (dolist (state states) (arm-input (car state))))
    (loop while (and (eq boot (sup:current-boot-id)) (not (controller-failed hc)))
          do (sup:with-device-access (boot nil)
               (setf (sup:event-state wake) nil)
               (drain-events hc)
               (dolist (state states)
                 (deliver-input (car state) (cdr state) buffer)))
             ;; The boot event also wakes the worker when restoring a snapshot.
             (cond ((controller-interrupt hc)
                    (mezzano.sync:wait-for-objects wake boot))
                   (t (mezzano.sync:wait-for-objects-with-timeout 0.002 wake boot))))))

(defun start-input (hc)
  (when (and (controller-inputs hc) (not (controller-failed hc))
             (not (controller-worker hc)))
    (setf (controller-worker hc)
          (sup:make-thread (lambda () (input-worker hc)) :name "xHCI input"))))

(defun initialize-input ()
  (mapc #'start-input *controllers*))

(sup:remove-boot-hook 'initialize-input)
(sup:add-boot-hook 'initialize-input)
(initialize-input)

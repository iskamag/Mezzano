;;;; Drivers for the PS/2 keyboard and mouse

(in-package :mezzano.gui.input-drivers)

(defvar *keyboard-forwarder* nil)
(defvar *mouse-forwarder* nil)

(defconstant +extended-scan-code+ #xE0)

(defparameter *extended-key-alist*
  '((#x5B #\Left-Super)
    (#x1D #\Right-Control)
    (#x5C #\Right-Super)
    (#x38 #\Right-Meta)
    (#x5D #\Menu)
    (#x52 #\Insert)
    (#x47 #\Home)
    (#x49 #\Page-Up)
    (#x53 #\Delete)
    (#x4F #\End)
    (#x51 #\Page-Down)
    (#x48 #\Up-Arrow)
    (#x4B #\Left-Arrow)
    (#x50 #\Down-Arrow)
    (#x4D #\Right-Arrow)
    (#x35 #\KP-Divide)
    (#x1C #\KP-Enter)
    (#x37 #\Print-Screen)
    (#x46 #\Pause)))

(defparameter *translation-table*
  #(nil #\Esc #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9 #\0 #\- #\= #\Backspace
    #\Tab #\Q #\W #\E #\R #\T #\Y #\U #\I #\O #\P #\[ #\] #\Newline
    #\Left-Control #\A #\S #\D #\F #\G #\H #\J #\K #\L #\; #\' #\`
    #\Left-Shift #\# #\Z #\X #\C #\V #\B #\N #\M #\, #\. #\/ #\Right-Shift #\KP-Multiply
    #\Left-Meta #\Space #\Caps-Lock #\F1 #\F2 #\F3 #\F4 #\F5
    #\F6 #\F7 #\F8 #\F9 #\F10 #\Num-Lock #\Scroll-Lock
    #\KP-7 #\KP-8 #\KP-9 #\KP-Minus
    #\KP-4 #\KP-5 #\KP-6 #\KP-Plus
    #\KP-1 #\KP-2 #\KP-3 #\KP-0 #\KP-Period #\Print-Screen nil #\\ #\F11 #\F12 nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil
    nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil)
  "An array, converting from non-extended scancodes to HID keys.")

(defun ignored-keyboard-byte-p (byte)
  (case byte
    ((#x00 #xEE #xFA #xFC #xFD #xFE #xFF) t)
    (t nil)))

(defun process-keyboard-byte (state byte)
  (when (ignored-keyboard-byte-p byte)
    (return-from process-keyboard-byte :normal))
  (ecase state
    (:normal
     (cond ((eql byte +extended-scan-code+)
            :extended)
           ((eql byte #xE1)
            :e1-1)
           (t
            (let ((key (aref *translation-table* (logand byte #x7F))))
              (cond (key
                     (mezzano.gui.compositor:submit-key key (logtest byte #x80)))
                    (t
                     (format *error-output* "Ignoring unknown scancode ~2,'0X~%" byte))))
            :normal)))
    (:extended
     (cond ((eql byte +extended-scan-code+)
            :extended)
           ((eql byte #xE1)
            :e1-1)
           ((case byte ((#x2A #xAA #x36 #xB6) t))
            ;; Ignore AT fake-shift prefixes emitted around navigation keys
            ;; (with Shift or NumLock) and unshifted Print Screen.
            :normal)
           (t
            (let ((extended-key (assoc (logand byte #x7F) *extended-key-alist*)))
              (cond (extended-key
                     (mezzano.gui.compositor:submit-key (second extended-key) (logtest byte #x80)))
                    (t
                     (format *error-output* "Ignoring unknown extended scancode ~2,'0X~%" byte))))
            :normal)))
    (:e1-1
     (if (eql byte #x1D)
         :e1-2
         (process-keyboard-byte :normal byte)))
    (:e1-2
     (if (eql byte #x45)
         :e1-3
         (process-keyboard-byte :normal byte)))
    (:e1-3
     (if (eql byte #xE1)
         :e1-4
         (process-keyboard-byte :normal byte)))
    (:e1-4
     (if (eql byte #x9D)
         :e1-5
         (process-keyboard-byte :normal byte)))
    (:e1-5
     (cond ((eql byte #xC5)
            ;; Pause/Break pressed (E1 1D 45 E1 9D C5).
            ;; There is no break code; emit press and immediate release.
            (mezzano.gui.compositor:submit-key #\Pause nil)
            (mezzano.gui.compositor:submit-key #\Pause t)
            :normal)
           (t
            (process-keyboard-byte :normal byte))))))

(defun keyboard-forwarder-thread ()
  ;; Read bytes from the keyboard and translate them into HID events for the input manager.
  (let ((state :normal)
        (boot-id (mezzano.supervisor:current-boot-id)))
    (loop
      (mezzano.internals::log-and-ignore-errors
        (let ((byte (i8042:read-keyboard))
              (current-boot-id (mezzano.supervisor:current-boot-id)))
          (when (not (eql boot-id current-boot-id))
            (setf boot-id current-boot-id
                  state :normal))
          (let ((next-state :normal))
            (unwind-protect
                 (setf next-state (process-keyboard-byte state byte))
              (setf state next-state))))))))

;;
;; From https://www.win.tue.nl/~aeb/linux/kbd/scancodes-13.html
;;
;; Intellimouse
;;
;; The Microsoft Intellimouse uses the above protocol until scrolling
;; wheel mode is activated by sending the magic sequence f3 c8 f3 64
;; f3 50 (set sample rate 200, 100, 80). In this mode, the Read mouse
;; ID command returns 03, and 4-byte packets are used:
;;
;; Yovfl   Xovfl    dy8    dx8     1     Middle Btn  Right Btn  Left Btn
;;  dx7     dx6     dx5    dx4    dx3        dx2        dx1        dx0
;;  dy7     dy6     dy5    dy4    dy3        dy2        dy1        dy0
;;  dz3     dz3     dz3    dz3    dz3        dz2        dz1        dz0
;;
;; Here the last byte gives the movement of the scrolling wheel in
;; 4-bit two's complement notation (range -8 to +7) and the leading
;; four bits are just copies of the sign bit.
;;
;; The code translates the scrolling wheel to buttons 4 and 5 using
;; just one bit of resolution instead of three

(defun submit-mouse-packet (byte-1 byte-2 byte-3 byte-4)
  (let ((x-motion (logior byte-2 (if (logtest byte-1 #b00010000) -256 0)))
        (y-motion (- (logior byte-3 (if (logtest byte-1 #b00100000) -256 0))))
        (button-4 (if (> #x08 byte-4 #x00) #b01000 0))
        (button-5 (if (>= byte-4 #xF8)     #b10000 0)))
    (mezzano.gui.compositor:submit-mouse
     (logior
      (logand byte-1 #b111) ; middle right and left buttons
      button-4              ; wheel-up button
      button-5)             ; wheel-down button
     x-motion
     y-motion)
    (when (or (/= button-4 0) (/= button-5 0))
      ;; generate button up event for button 4 or button 5
      (mezzano.gui.compositor:submit-mouse
       (logand byte-1 #b111) ; middle right and left buttons
       x-motion
       y-motion))))

(defun mouse-forwarder-thread ()
  ;; Read bytes from the mouse and turn them into HID events.
  (let ((boot-id (mezzano.supervisor:current-boot-id))
        (packet-index 0)
        (byte-1 0)
        (byte-2 0)
        (byte-3 0))
    (loop
      (mezzano.internals::log-and-ignore-errors
        (let ((byte (i8042:read-auxiliary))
              (current-boot-id (mezzano.supervisor:current-boot-id)))
          (when (not (eql boot-id current-boot-id))
            (setf boot-id current-boot-id
                  packet-index 0))
          (ecase packet-index
            (0
             ;; Check sync bit.
             (when (logtest byte #b00001000)
               (setf byte-1 byte
                     packet-index 1)))
            (1
             (setf byte-2 byte
                   packet-index 2))
            (2
             (cond ((ps/2-mouse:intellimouse-attached-p)
                    (setf byte-3 byte
                          packet-index 3))
                   (t
                    (setf packet-index 0)
                    (submit-mouse-packet byte-1 byte-2 byte 0))))
            (3
             (setf packet-index 0)
             (submit-mouse-packet byte-1 byte-2 byte-3 byte))))))))

(when (not *keyboard-forwarder*)
  (setf *keyboard-forwarder* (mezzano.supervisor:make-thread 'keyboard-forwarder-thread
                                                             :name "Keyboard Forwarder")))

(when (not *mouse-forwarder*)
  (setf *mouse-forwarder* (mezzano.supervisor:make-thread 'mouse-forwarder-thread
                                                          :name "Mouse Forwarder")))

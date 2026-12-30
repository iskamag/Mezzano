;;;; CPU Monitor. Sample the scheduler's idle threads only while a window
;;;; is open. An idle thread is pinned to each logical processor.

(defpackage :mezzano.gui.cpu-monitor
  (:use :cl :mezzano.gui.font)
  (:local-nicknames (:gui :mezzano.gui)
                    (:comp :mezzano.gui.compositor)
                    (:widgets :mezzano.gui.widgets)
                    (:sup :mezzano.supervisor)
                    (:sync :mezzano.sync))
  (:export #:spawn))

(in-package :mezzano.gui.cpu-monitor)

(defun online-cpus ()
  (sort (loop for cpu in sup::*cpus*
              when (eql :online #+x86-64 (sup::x86-64-cpu-state cpu)
                                 #+arm64 (sup::arm64-cpu-state cpu))
                collect (cons #+x86-64 (sup::x86-64-cpu-apic-id cpu)
                              #+arm64 (sup::arm64-cpu-cpu-id cpu)
                              #+x86-64 (sup::x86-64-cpu-idle-thread cpu)
                              #+arm64 (sup::arm64-cpu-idle-thread cpu)))
        #'< :key #'car))

(defun idle-time (thread)
  ;; Include the open interval. THREAD-RUN-TIME alone can lag by minutes
  ;; on an idle AP. Retry if the thread switched while we read it.
  (loop for total = (sup::thread-%run-time thread)
        for start = (sup::thread-switch-time-start thread)
        for state = (sup:thread-state thread)
        for now = (sup:get-high-precision-timer)
        when (and (eql total (sup::thread-%run-time thread))
                  (eql start (sup::thread-switch-time-start thread))
                  (eq state (sup:thread-state thread)))
          return (+ total (if (eq state :active)
                              (sup:high-precision-time-units-to-internal-time-units
                               (max 0 (- now start)))
                              0))))

(defun interrupt-count ()
  (let ((sum 0))
    (sup::map-platform-irqs (lambda (irq) (incf sum (sup::irq-count irq))))
    sum))

(defun idle-method ()
  #+x86-64 (cond (sup::*acpi-c2-port* "ACPI C2")
                 (sup::*mwait-supported-p* "MWAIT")
                 (t "HLT"))
  #+arm64 "WFI")

(defstruct meter
  (boot (sup:current-boot-id))
  (cpus (online-cpus))
  (time (sup:get-high-precision-timer))
  (interrupts (interrupt-count))
  previous loads rate
  (history (make-array 60 :initial-element nil))
  (cursor 0)
  (page 0))

(defun sample (meter)
  (let* ((now (sup:get-high-precision-timer))
         (elapsed (sup:high-precision-time-units-to-internal-time-units
                   (- now (meter-time meter))))
         (irqs (interrupt-count))
         (idle (map 'vector (lambda (cpu) (idle-time (cdr cpu))) (meter-cpus meter)))
         (previous (meter-previous meter)))
    (when (and previous (plusp elapsed) (plusp (length idle)))
      (let ((loads (map 'vector
                        (lambda (a b)
                          (min 100 (max 0 (- 100 (* 100.0 (/ (- a b) elapsed))))))
                        idle previous)))
        (setf (meter-loads meter) loads
              (meter-rate meter) (max 0 (round (* (- irqs (meter-interrupts meter))
                                                   internal-time-units-per-second) elapsed))
              (aref (meter-history meter) (meter-cursor meter))
              (/ (reduce #'+ loads) (length loads))
              (meter-cursor meter) (mod (1+ (meter-cursor meter)) 60))))
    (setf (meter-time meter) now
          (meter-interrupts meter) irqs
          (meter-previous meter) idle)))

(defconstant +per-page+ 16)
(defconstant +ink+ #xFFF0F5F9)
(defconstant +muted+ #xFF9FB5C5)
(defconstant +mint+ #xFF5BE3BD)
(defconstant +grid+ #xFF293C50)

(defun pages (meter)
  (max 1 (ceiling (length (meter-cpus meter)) +per-page+)))

(defun percent (value)
  (if value
      (multiple-value-bind (whole fraction) (floor (round (* 10 value)) 10)
        (format nil "~D.~D%" whole fraction))
      "--"))

(defun px (value)
  (mezzano.gui.scale:scale-px value))

(defun draw (meter window frame fonts)
  (multiple-value-bind (left right top bottom) (widgets:frame-size frame)
    (let* ((fb (comp:window-buffer window))
           (w (- (gui:surface-width fb) left right))
           (h (- (gui:surface-height fb) top bottom))
           (loads (meter-loads meter))
           (cursor (meter-cursor meter))
           (history (meter-history meter))
           (base (* +per-page+ (meter-page meter))))
      (destructuring-bind (small mono big metric) fonts
        (flet ((box (x y width height colour)
                 (gui:bitset :set width height colour fb (+ left x) (+ top y)))
               (text (x y font colour string)
                 (draw-string string font fb (+ left x) (+ top y) colour)))
          (box 0 0 w h #xFF101D2D)
          (text (px 22) (px 26) small +muted+ "CPU BUSY")
          (text (px 20) (px 65) big +mint+ (percent (aref history (mod (1- cursor) 60))))
          (text (px 218) (px 26) small +muted+ "DEVICE IRQ/s")
          (text (px 218) (px 61) metric +ink+ (format nil "~A" (or (meter-rate meter) "--")))
          (text (px 386) (px 26) small +muted+ "IDLE INSTRUCTION")
          (text (px 386) (px 61) metric +ink+ (idle-method))
          ;; One column per sample. Keep the vertical scale at 0–100%.
          (dotimes (j 3)
            (box (px 22) (px (+ 86 (* j 40))) (px 538) (max 1 (px 1)) +grid+))
          (dotimes (i 60)
            (let ((value (aref history (mod (+ cursor i) 60))))
              (when value
                (let ((height (max 1 (px (* value 0.8)))))
                  (box (px (+ 22 (* 9 i))) (- (px 167) height)
                       (px 7) height +mint+)))))
          (text (px 22) (px 187) small +muted+ "60 s ago")
          (text (px 530) (px 187) small +muted+ "Now")
          (text (px 22) (px 221) small +ink+
                (format nil "~D logical processors" (length (meter-cpus meter))))
          (when (> (pages meter) 1)
            (text (px 386) (px 221) small +muted+
                  (format nil "Left / Right    ~D of ~D" (1+ (meter-page meter)) (pages meter))))
          (loop for (id . thread) in (nthcdr base (meter-cpus meter))
                for i below +per-page+
                for x = (px (+ 22 (* (mod i 2) 284)))
                for y = (px (+ 250 (* (floor i 2) 30)))
                for load = (and loads (aref loads (+ i base)))
                do (text x y mono +muted+ (format nil "~2,'0D" id))
                   (box (+ x (px 42)) (- y (px 9)) (px 140) (px 8) +grid+)
                   (when (and load (plusp load))
                     (box (+ x (px 42)) (- y (px 9)) (max 1 (px (* load 1.4))) (px 8)
                          (if (> load 85) #xFFFFBC70 #xFF76BAF9)))
                   (text (+ x (px 195)) y mono +ink+ (percent load)))))
      (comp:damage-window window left top w h))))

(defun monitor (window fifo)
  (let* ((frame (make-instance 'widgets:frame
                               :framebuffer (comp:window-buffer window)
                               :title "CPU Monitor" :close-button-p t :resizablep nil
                               :damage-function (widgets:default-damage-function window)
                               :set-cursor-function (widgets:default-cursor-function window)))
         (fonts (list (open-font *default-bold-font* 12)
                      (open-font *default-monospace-font* 14)
                      (open-font *default-bold-font* 32)
                      (open-font *default-bold-font* 20)))
         (meter (make-meter)))
    (widgets:draw-frame frame)
    (sup:with-timer (timer :relative 0 :name "CPU Monitor")
      (loop
        (when (not (eq (meter-boot meter) (sup:current-boot-id)))
          (setf meter (make-meter)))
        (when (sup:timer-expired-p timer)
          (sup:timer-arm 1 timer)
          (sample meter)
          (draw meter window frame fonts))
        (sync:wait-for-objects timer fifo)
        (loop
          (multiple-value-bind (event valid) (sync:mailbox-receive fifo :wait-p nil)
            (when (not valid) (return))
            (typecase event
              ((or comp:window-close-event comp:quit-event) (return-from monitor))
              (comp:window-activation-event
               (setf (widgets:activep frame) (comp:state event))
               (widgets:draw-frame frame))
              (comp:mouse-event
               (handler-case (widgets:frame-mouse-event frame event)
                 (widgets:close-button-clicked () (return-from monitor))))
              (comp:key-event
               (when (not (comp:key-releasep event))
                 (case (comp:key-key event)
                   (#\Esc (return-from monitor))
                   ((#\Right-Arrow #\Left-Arrow)
                    (setf (meter-page meter)
                          (mod (+ (meter-page meter)
                                  (if (eql (comp:key-key event) #\Right-Arrow) 1 -1))
                               (pages meter)))
                    (draw meter window frame fonts))))))))))))

(defun spawn ()
  (sup:make-thread
   (lambda ()
     (let ((fifo (sup:make-fifo 50))
           (rows (ceiling (min +per-page+ (length (online-cpus))) 2)))
       (comp:with-window (window fifo
                                 (mezzano.gui.scale:scale-px 590)
                                 (mezzano.gui.scale:scale-px (+ 270 (* 30 rows)))
                                 :kind :cpu-monitor)
         (monitor window fifo))))
   :name "CPU Monitor"))

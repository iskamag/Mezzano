;;;; Neoclassical-Material WindowMaker-style dock for open application groups.
;;;;
;;;; A bottom-left shelf of rounded tiles showing running (open or minimized)
;;;; windows grouped by application. Clicking an active single-window tile
;;;; minimizes it; clicking a minimized or background tile restores/raises it;
;;;; clicking an active multi-window group cycles its windows. Right-clicking
;;;; opens a lightweight context menu (Minimize/Restore, Open New, Close).
;;;; Tiles can be dragged horizontally to reorder them; tile order is persisted
;;;; to LOCAL:>dock-pins.sexp.

(defpackage :mezzano.gui.dock
  (:use :cl)
  (:local-nicknames (:gui :mezzano.gui)
                    (:comp :mezzano.gui.compositor)
                    (:theme :mezzano.gui.theme)
                    (:mat :mezzano.gui.material)
                    (:font :mezzano.gui.font)
                    (:apps :mezzano.gui.apps)
                    (:sup :mezzano.supervisor)
                    (:sync :mezzano.sync))
  (:import-from :mezzano.gui.image #:load-image)
  (:export #:spawn))

(in-package :mezzano.gui.dock)

(defparameter *max-tile-size* 64)
(defparameter *min-tile-size* 32)
(defparameter *tooltip-delay* 0.4)
(defparameter *drag-threshold* 10)
(defparameter *pins-path* "LOCAL:>dock-pins.sexp")

(defparameter *default-pinned-kinds*
  nil
  "No unsolicited pinned launchers; dock displays open WindowMaker app groups.")

(defparameter *ignored-window-kinds*
  '(:desktop :dock :dock-tooltip :dock-menu :clock-widget :screensaver :neko :overlay)
  "Window kinds that never appear as dock tiles.")

(defun px (value)
  (mezzano.gui.scale:scale-px value))

;;; State.

(defstruct (dock-group (:constructor make-dock-group
                            (&key key windows name icon-path pinnedp spawn-form)))
  key
  windows
  name
  icon-path
  pinnedp
  spawn-form)

(defstruct (dock-tile (:constructor make-dock-tile (&key group x y size)))
  group x y size)

(defstruct (dock-menu-item (:constructor make-dock-menu-item (&key label action)))
  label action)

(defstruct (dock-state (:conc-name dock-))
  window
  fifo
  screen-width
  screen-height
  windows
  runnable-snapshot
  pins
  order
  groups
  layout
  width
  height
  y
  (strut-bottom nil)
  backbuffer
  hover-key
  pressed-key
  hover-since
  press-x
  drag-key
  drop-index
  tooltip-window
  tooltip-key
  menu-window
  menu-key
  menu-items
  menu-hover-index
  menu-pressed-index
  menu-backbuffer
  menu-width
  menu-height
  (known-app-count 0)
  (tooltip-font nil)
  (icon-font nil)
  (badge-font nil)
  (icon-cache (make-hash-table :test 'equal))
  (layout-dirty t)
  (dirty t))

;;; Persistence for pinned apps and order.

(defun serializable-key-p (key)
  (or (keywordp key)
      (and (stringp key) (plusp (length key)))))

(defun sanitize-key-list (list)
  (when (listp list)
    (let ((seen '())
          (result '()))
      (dolist (item list (nreverse result))
        (when (and (serializable-key-p item)
                   (not (member item seen :test #'equal)))
          (push item seen)
          (push item result))))))

(defun load-dock-config ()
  "Load saved (values pins order) from *PINS-PATH*.
Pinned launchers are intentionally disabled; only group order is restored."
  (handler-case
      (if (probe-file *pins-path*)
          (with-open-file (stream *pins-path* :direction :input)
            (let ((data (with-standard-io-syntax
                          (let ((*read-eval* nil))
                            (read stream nil nil)))))
              (cond
                ((and (listp data) (member :order data))
                 (values nil (sanitize-key-list (getf data :order))))
                (t
                 (values nil nil)))))
          (values nil nil))
    (error ()
      (values nil nil))))

(defun save-dock-config (state)
  "Persist pinned keys and tile order to *PINS-PATH*, ignoring filesystem errors."
  (ignore-errors
    (let ((pins (sanitize-key-list (dock-pins state)))
          (order (sanitize-key-list (dock-order state))))
      (with-open-file (stream *pins-path*
                              :direction :output
                              :if-exists :supersede
                              :if-does-not-exist :create)
        (with-standard-io-syntax
          (let ((*print-readably* nil)
                (*print-pretty* t))
            (prin1 (list :pins pins :order order) stream)
            (terpri stream))))))
  t)

;;; Drawing helpers.

(defun scale-surface (src width height)
  "Box-filter scale SRC to WIDTH x HEIGHT."
  (let* ((sw (gui:surface-width src))
         (sh (gui:surface-height src)))
    (if (and (eql sw width) (eql sh height))
        src
        (let* ((sp (gui:surface-pixels src))
               (dst (gui:make-surface width height))
               (dp (gui:surface-pixels dst)))
          (dotimes (y height)
            (let ((y0 (truncate (* y sh) height))
                  (y1 (max (1+ (truncate (* y sh) height))
                           (truncate (* (1+ y) sh) height))))
              (dotimes (x width)
                (let ((x0 (truncate (* x sw) width))
                      (x1 (max (1+ (truncate (* x sw) width))
                               (truncate (* (1+ x) sw) width)))
                      (a 0) (r 0) (g 0) (b 0) (n 0))
                  (loop for sy from y0 below y1 do
                    (loop for sx from x0 below x1 do
                      (let ((p (aref sp sy sx)))
                        (incf a (ldb (byte 8 24) p))
                        (incf r (ldb (byte 8 16) p))
                        (incf g (ldb (byte 8 8) p))
                        (incf b (ldb (byte 8 0) p))
                        (incf n))))
                  (setf (aref dp y x)
                        (logior (ash (round a n) 24)
                                (ash (round r n) 16)
                                (ash (round g n) 8)
                                (round b n)))))))
          dst))))

(defun get-icon-surface (state path size)
  (when path
    (let* ((key (cons path size))
           (cache (dock-icon-cache state)))
      (multiple-value-bind (value foundp) (gethash key cache)
        (if foundp
            value
            (let* ((image (ignore-errors (load-image path)))
                   (scaled (when image (scale-surface image size size))))
              (setf (gethash key cache) scaled)
              scaled))))))

(defun ensure-surface (surface width height)
  "Return SURFACE if it already has dimensions WIDTH x HEIGHT, else allocate one."
  (if (and surface
           (eql (gui:surface-width surface) width)
           (eql (gui:surface-height surface) height))
      surface
      (gui:make-surface width height)))

;;; Window groups & pinned apps.

(defun window-info-runnable-p (info)
  (not (member (comp:window-info-kind info) *ignored-window-kinds*)))

(defun runnable-windows-snapshot (windows)
  "Return a comparable snapshot of runnable windows to ignore popup/overlay noise."
  (let ((result '()))
    (dolist (info windows (nreverse result))
      (when (window-info-runnable-p info)
        (push (list (comp:window-info-window info)
                    (comp:window-info-kind info)
                    (and (comp:window-info-activep info) t)
                    (and (comp:window-info-minimizedp info) t))
              result)))))

(defun app-for-key (key)
  (cond
    ((keywordp key)
     (find key (apps:apps) :key #'apps:app-kind :test #'eql))
    ((stringp key)
     (find key (apps:apps) :key #'apps:app-name :test #'equal))
    (t nil)))

(defun group-key-for-info (info)
  (let ((kind (comp:window-info-kind info)))
    (or kind
        (let* ((win (comp:window-info-window info))
               (name (ignore-errors (comp:name win))))
          (cond ((and name (stringp name) (plusp (length name))) name)
                (name (format nil "~A" name))
                (t win))))))

(defun pinned-key-p (state key)
  (and (member key (dock-pins state) :test #'equal) t))

(defun group-presentation (group)
  "Return (values name icon-path spawn-form) for GROUP."
  (let* ((key (dock-group-key group))
         (app (app-for-key key))
         (first-info (first (dock-group-windows group)))
         (win (and first-info (comp:window-info-window first-info)))
         (wname (and win (ignore-errors (comp:name win)))))
    (cond
      ((eql key :basic-repl)
       (values "Basic REPL" "LOCAL:>Icons>Terminal.png" "(mezzano.gui.basic-repl:spawn)"))
      (t
       (values (or (and app (apps:app-name app))
                   (and wname (stringp wname) (plusp (length wname)) wname)
                   (and (symbolp key)
                        (string-capitalize (substitute #\Space #\- (symbol-name key))))
                   (and (stringp key) key)
                   "Window")
               (and app (apps:app-icon app))
               (and app (apps:app-spawn app)))))))

(defun sort-groups (state groups)
  "Keep keys in the order the user last arranged them; new groups append."
  ;; Prune closed unnamed window objects so dock-order doesn't leak forever.
  (setf (dock-order state)
        (remove-if (lambda (key)
                     (and (not (serializable-key-p key))
                          (not (find key groups :key #'dock-group-key :test #'equal))))
                   (dock-order state)))
  (dolist (group groups)
    (unless (member (dock-group-key group) (dock-order state) :test #'equal)
      (setf (dock-order state)
            (append (dock-order state) (list (dock-group-key group))))))
  (sort (copy-list groups)
        (lambda (a b)
          (let ((pa (position (dock-group-key a) (dock-order state) :test #'equal))
                (pb (position (dock-group-key b) (dock-order state) :test #'equal)))
            (< (or pa most-positive-fixnum)
               (or pb most-positive-fixnum))))))

(defun build-groups (state)
  "Group open and minimized application windows into WindowMaker-style app tiles."
  (let ((table (make-hash-table :test 'equal))
        (keys '()))
    (dolist (info (dock-windows state))
      (when (window-info-runnable-p info)
        (let* ((key (group-key-for-info info))
               (group (gethash key table)))
          (unless group
            (setf group (make-dock-group :key key
                                         :windows '()
                                         :pinnedp nil)
                  (gethash key table) group)
            (push key keys))
          (push info (dock-group-windows group)))))
    (let ((groups (mapcar (lambda (key) (gethash key table)) (nreverse keys))))
      (dolist (group groups)
        (setf (dock-group-windows group) (nreverse (dock-group-windows group)))
        (multiple-value-bind (name icon spawn) (group-presentation group)
          (setf (dock-group-name group) name
                (dock-group-icon-path group) icon
                (dock-group-spawn-form group) spawn)))
      (sort-groups state groups))))

;;; Layout & key-based lookup.

(defun tile-key (tile)
  (and tile (dock-group-key (dock-tile-group tile))))

(defun find-tile-by-key (state key)
  (when key
    (find key (dock-layout state) :key #'tile-key :test #'equal)))

(defun compute-tile-size (width count)
  (if (zerop count)
      (px *max-tile-size*)
      (max (px *min-tile-size*)
           (min (px *max-tile-size*) (truncate width count)))))

(defun layout-dock (state)
  (let* ((groups (build-groups state))
         (count (length groups))
         (width (or (dock-screen-width state) 1024))
         (tile (compute-tile-size width count))
         (x 0)
         (tiles '()))
    (setf (dock-groups state) groups
          (dock-known-app-count state) (length (apps:apps)))
    (dolist (group groups)
      (push (make-dock-tile :group group :x x :y 0 :size tile) tiles)
      (incf x tile))
    (setf (dock-layout state) (nreverse tiles))
    ;; Clear interaction keys if their group disappeared.
    (when (and (dock-hover-key state)
               (not (find-tile-by-key state (dock-hover-key state))))
      (setf (dock-hover-key state) nil))
    (when (and (dock-pressed-key state)
               (not (find-tile-by-key state (dock-pressed-key state))))
      (setf (dock-pressed-key state) nil))
    (when (and (dock-drag-key state)
               (not (find-tile-by-key state (dock-drag-key state))))
      (setf (dock-drag-key state) nil
            (dock-drop-index state) nil))
    (when (and (dock-tooltip-key state)
               (not (find-tile-by-key state (dock-tooltip-key state))))
      (hide-tooltip state))
    (when (and (dock-menu-key state)
               (not (find-tile-by-key state (dock-menu-key state))))
      (hide-menu state))
    (values groups tile count)))

(defun tile-at-point (state x y)
  (find-if (lambda (tile)
             (let ((tx (dock-tile-x tile))
                   (ty (dock-tile-y tile))
                   (size (dock-tile-size tile)))
               (and (<= tx x (+ tx size -1))
                    (<= ty y (+ ty size -1)))))
           (dock-layout state)))

(defun drop-index-for-x (state x)
  "Return the insertion index for a dragged tile at window-relative X."
  (let ((index 0))
    (dolist (tile (dock-layout state) index)
      (if (< x (+ (dock-tile-x tile) (truncate (dock-tile-size tile) 2)))
          (return index)
          (incf index)))))

(defun move-group (state key drop-index)
  (let* ((tiles (dock-layout state))
         (keys (mapcar #'tile-key tiles))
         (from (position key keys :test #'equal)))
    (when from
      (let* ((remaining (remove key (copy-list keys) :test #'equal))
             (index (if (> drop-index from) (1- drop-index) drop-index))
             (index (max 0 (min index (length remaining))))
             (new-keys (append (subseq remaining 0 index)
                               (list key)
                               (subseq remaining index))))
        (unless (equal new-keys keys)
          (setf (dock-order state)
                (append new-keys
                        (remove-if (lambda (k) (member k new-keys :test #'equal))
                                   (dock-order state)))
                (dock-layout-dirty state) t
                (dock-dirty state) t)
          (save-dock-config state))))))

(defun pin-key (state key)
  (when (and (serializable-key-p key)
             (not (pinned-key-p state key)))
    (setf (dock-pins state) (append (dock-pins state) (list key))
          (dock-layout-dirty state) t
          (dock-dirty state) t)
    (save-dock-config state)))

(defun unpin-key (state key)
  (when (pinned-key-p state key)
    (setf (dock-pins state) (remove key (dock-pins state) :test #'equal)
          (dock-layout-dirty state) t
          (dock-dirty state) t)
    (save-dock-config state)))

;;; Dock rendering (offscreen backbuffer -> single blit to framebuffer).

(defun draw-shelf (fb width height)
  (let ((top mat:*surface-container-top*)
        (bottom mat:*surface-container-bottom*)
        (radius (min (px 12) (truncate (min width height) 2))))
    (gui:vertical-gradient width height top bottom fb 0 0)
    (mat:round-surface-corners fb radius)
    (when (plusp radius)
      (mat:fill-rounded-rect-outline
       fb 1 1 (- width 2) (- height 2) (max 0 (- radius 1))
       (max 1 (px 1)) (mat:colour-with-alpha mat:*secondary* 0.85)))))

(defun draw-generic-icon (state fb tile tx ty tw th)
  (let* ((name (dock-group-name (dock-tile-group tile)))
         (character (if (and name (plusp (length name)))
                        (string-upcase (subseq name 0 1))
                        "?"))
         (font (dock-icon-font state))
         (width (font:string-display-width character font))
         (ascender (font:ascender font)))
    (font:draw-string character font fb
                      (+ tx (truncate (- tw width) 2))
                      (+ ty (truncate (+ th ascender) 2))
                      mat:*on-primary*)))

(defun draw-count-badge (state fb tx ty tw th count)
  (declare (ignore th))
  (let* ((font (dock-badge-font state))
         (text (format nil "~D" count))
         (text-width (font:string-display-width text font))
         (line-height (font:line-height font))
         (diameter (max (px 14) (+ text-width (px 6)) (+ line-height (px 4))))
         (radius (* 0.5 diameter))
         (cx (- (+ tx tw) radius (px 2)))
         (cy (+ ty radius (px 2))))
    (mat:fill-circle fb cx cy radius mat:*error* :mode :blend)
    (font:draw-string text font fb
                      (round (- cx (/ text-width 2)))
                      (round (+ cy (/ (font:ascender font) 2)))
                      mat:*on-error*)))

(defun draw-running-indicator (fb cx cy activep minimizedp)
  (let* ((height (max 2 (px 3)))
         (radius (* 0.5 height)))
    (cond
      (activep
       (let ((width (max (px 8) (px 14))))
         (mat:fill-rounded-rect fb (round (- cx (/ width 2))) (round (- cy (/ height 2)))
                                (round width) height radius mat:*secondary* :mode :blend)))
      (minimizedp
       (let ((width (max (px 6) (px 9)))
             (thin (max 1 (px 2))))
         (mat:fill-rounded-rect fb (round (- cx (/ width 2))) (round (- cy (/ thin 2)))
                                (round width) thin (* 0.5 thin)
                                (mat:colour-with-alpha mat:*on-surface* 0.45) :mode :blend)))
      (t
       (mat:fill-circle fb cx cy (max 1.5 (* 0.5 (px 3))) mat:*secondary-muted* :mode :blend)))))

(defun draw-tile (state fb tile active-key drag-key)
  (let* ((group (dock-tile-group tile))
         (key (dock-group-key group))
         (size (dock-tile-size tile))
         (x (dock-tile-x tile))
         (y (dock-tile-y tile))
         (hoverp (and (dock-hover-key state) (equal key (dock-hover-key state))))
         (pressedp (and (dock-pressed-key state) (equal key (dock-pressed-key state))))
         (draggingp (and drag-key (equal key drag-key)))
         (menu-open-p (and (dock-menu-key state) (equal key (dock-menu-key state))))
         (windows (dock-group-windows group))
         (count (length windows))
         (runningp (plusp count))
         (all-minimized-p (and runningp (every #'comp:window-info-minimizedp windows)))
         (activep (and runningp (not all-minimized-p) (equal key active-key)))
         (inset (max 2 (round (* size 0.08))))
         (radius (max 4 (round (* size 0.16))))
         (lift (if (and (or hoverp menu-open-p) (not pressedp) (not draggingp)) (px 2) 0))
         (tx (+ x inset))
         (tw (- size (* 2 inset)))
         (ty (+ y inset (- lift)))
         (th tw)
         (base (cond (activep mat:*primary-container*)
                     (all-minimized-p mat:*surface-container-bottom*)
                     (runningp mat:*surface-container-high*)
                     (t (mat:lerp-colour mat:*surface-container-bottom*
                                         mat:*surface-container-high* 0.55))))
         (fill (cond ((or pressedp draggingp)
                      (mat:lerp-colour base mat:*outline* 0.35))
                     ((or hoverp menu-open-p)
                      (mat:state-layer base mat:state-hover))
                     (t base)))
         (outline (cond ((or activep draggingp menu-open-p) mat:*secondary*)
                        (hoverp (mat:colour-with-alpha mat:*secondary* 0.85))
                        (pressedp (mat:colour-with-alpha mat:*outline* 0.55))
                        (all-minimized-p (mat:colour-with-alpha mat:*on-surface* 0.10))
                        (runningp (mat:colour-with-alpha mat:*on-surface* 0.16))
                        (t (mat:colour-with-alpha mat:*on-surface* 0.08)))))
    ;; Rounded Material tile.
    (mat:fill-rounded-rect fb tx ty tw th radius fill :mode :set)
    (mat:fill-rounded-rect-outline fb (+ tx 1) (+ ty 1) (- tw 2) (- th 2)
                                   (max 0 (- radius 1)) (max 1 (px 1))
                                   outline :mode :blend)
    ;; Icon.
    (let* ((icon-pad (max 2 (round (* size 0.095))))
           (inner (max 8 (- tw (* 2 icon-pad)))))
      (let ((icon (get-icon-surface state (dock-group-icon-path group) inner)))
        (if icon
            (gui:bitblt :blend
                        (gui:surface-width icon) (gui:surface-height icon)
                        icon 0 0 fb
                        (+ tx (truncate (- tw (gui:surface-width icon)) 2))
                        (+ ty (truncate (- th (gui:surface-height icon)) 2)))
            (draw-generic-icon state fb tile tx ty tw th))))
    ;; Subtle recessed veil over minimized groups so minimized state reads at a glance.
    (when (and all-minimized-p (not hoverp))
      (mat:fill-rounded-rect fb (+ tx 1) (+ ty 1) (- tw 2) (- th 2)
                             (max 0 (- radius 1))
                             (mat:colour-with-alpha mat:*surface-container-bottom* 0.42)
                             :mode :blend))
    ;; Bottom running / active / minimized indicator.
    (when runningp
      (draw-running-indicator fb (+ tx (/ tw 2.0)) (- (+ ty th) (max 2.5 (* inset 0.45)))
                              activep all-minimized-p))
    (when (> count 1)
      (draw-count-badge state fb tx ty tw th count))))

(defun active-group-key (state)
  (dolist (group (dock-groups state))
    (when (find-if #'comp:window-info-activep (dock-group-windows group))
      (return (dock-group-key group)))))

(defun draw-drop-indicator (state fb)
  (let ((drop-index (dock-drop-index state))
        (tiles (dock-layout state)))
    (when (and drop-index tiles (dock-drag-key state))
      (let* ((tile-size (dock-tile-size (first tiles)))
             (inset (max 2 (round (* tile-size 0.08))))
             (pill (max 2 (px 3)))
             (x (if (>= drop-index (length tiles))
                    (let ((last (car (last tiles))))
                      (+ (dock-tile-x last) (dock-tile-size last)))
                    (dock-tile-x (nth drop-index tiles))))
             (width (gui:surface-width fb))
             (height (gui:surface-height fb))
             (x (max 0 (min (- width pill) (- x (truncate pill 2))))))
        (mat:fill-rounded-rect fb x inset pill (- height (* 2 inset))
                               (truncate pill 2) mat:*secondary* :mode :blend)))))

(defun render-dock-to-surface (state surface)
  (let ((width (gui:surface-width surface))
        (height (gui:surface-height surface))
        (tiles (dock-layout state)))
    (gui:bitset :set width height 0 surface 0 0)
    (when tiles
      (let ((active-key (active-group-key state))
            (drag-key (dock-drag-key state)))
        (draw-shelf surface width height)
        (dolist (tile tiles)
          (draw-tile state surface tile active-key drag-key))
        (draw-drop-indicator state surface)))))

(defun render-dock (state)
  (let* ((window (dock-window state))
         (fb (and window (comp:window-buffer window)))
         (width (and fb (gui:surface-width fb)))
         (height (and fb (gui:surface-height fb))))
    (when (and window fb
               (eql width (dock-width state))
               (eql height (dock-height state)))
      (let ((bb (ensure-surface (dock-backbuffer state) width height)))
        (setf (dock-backbuffer state) bb)
        (render-dock-to-surface state bb)
        (gui:bitblt :set width height bb 0 0 fb 0 0)
        (comp:damage-window window 0 0 width height)
        t))))

;;; Tooltips.

(defun hide-tooltip (state)
  (when (dock-tooltip-window state)
    (comp:close-window (dock-tooltip-window state))
    (setf (dock-tooltip-window state) nil
          (dock-tooltip-key state) nil)))

(defun show-tooltip (state tile)
  (let* ((group (dock-tile-group tile))
         (key (dock-group-key group))
         (name (dock-group-name group))
         (windows (dock-group-windows group))
         (count (length windows))
         (all-min (and (plusp count) (every #'comp:window-info-minimizedp windows)))
         (text (cond ((> count 1)
                      (if all-min
                          (format nil "~A (~D minimized)" name count)
                          (format nil "~A (~D windows)" name count)))
                     (all-min
                      (format nil "~A (minimized)" name))
                     (t name)))
         (font (dock-tooltip-font state))
         (text-width (font:string-display-width text font))
         (pad-x (px 10))
         (pad-y (px 6))
         (width (+ text-width (* 2 pad-x)))
         (height (+ (font:line-height font) (* 2 pad-y)))
         (scratch (gui:make-surface width height))
         (radius (px 8)))
    ;; Pre-render tooltip offscreen before revealing window.
    (gui:bitset :set width height 0 scratch 0 0)
    (mat:fill-rounded-rect scratch 0 0 width height radius
                           mat:*surface-container-bottom* :mode :set)
    (mat:fill-rounded-rect-outline scratch 1 1 (- width 2) (- height 2)
                                   (max 0 (- radius 1)) (max 1 (px 1))
                                   (mat:colour-with-alpha mat:*secondary* 0.75))
    (font:draw-string text font scratch
                      (truncate (- width text-width) 2)
                      (+ pad-y (font:ascender font))
                      mat:*on-surface*)
    (let* ((window (comp:make-window (dock-fifo state) width height
                                     :layer :top
                                     :initial-z-order :below-current
                                     :kind :dock-tooltip
                                     :name "Dock Tooltip"))
           (fb (comp:window-buffer window)))
      (setf (dock-tooltip-window state) window
            (dock-tooltip-key state) key)
      (gui:bitblt :set width height scratch 0 0 fb 0 0)
      (let* ((tip-x (- (+ (dock-tile-x tile)
                          (truncate (dock-tile-size tile) 2))
                       (truncate width 2)))
             (tip-x (max 0 (min tip-x (- (dock-screen-width state) width))))
             (tip-y (- (dock-screen-height state)
                       (dock-height state)
                       height (px 4))))
        (comp:move-window window tip-x tip-y)
        (comp:damage-window window 0 0 width height)))))

;;; Lightweight right-click context menu.

(defun menu-row-height (state)
  (+ (font:line-height (dock-tooltip-font state)) (px 12)))

(defun menu-padding ()
  (px 6))

(defun hide-menu (state)
  (when (dock-menu-window state)
    (comp:close-window (dock-menu-window state))
    (setf (dock-menu-window state) nil
          (dock-menu-key state) nil
          (dock-menu-items state) nil
          (dock-menu-hover-index state) nil
          (dock-menu-pressed-index state) nil
          (dock-menu-backbuffer state) nil
          (dock-menu-width state) nil
          (dock-menu-height state) nil
          (dock-dirty state) t)))

(defun build-menu-items (state group)
  (declare (ignore state))
  (let* ((windows (dock-group-windows group))
         (count (length windows))
         (visible (remove-if #'comp:window-info-minimizedp windows))
         (minimized (remove-if-not #'comp:window-info-minimizedp windows))
         (spawn-form (dock-group-spawn-form group))
         (items '()))
    (when minimized
      (let ((wins (mapcar #'comp:window-info-window minimized)))
        (push (make-dock-menu-item
               :label (if (> (length wins) 1) "Restore All" "Restore")
               :action (lambda ()
                         (dolist (w wins)
                           (ignore-errors (comp:unminimize-window w)))))
              items)))
    (when visible
      (let ((wins (mapcar #'comp:window-info-window visible)))
        (push (make-dock-menu-item
               :label (if (> (length wins) 1) "Minimize All" "Minimize")
               :action (lambda ()
                         (dolist (w wins)
                           (ignore-errors (comp:minimize-window w)))))
              items)))
    (when spawn-form
      (push (make-dock-menu-item
             :label (if (plusp count) "Open New" "Launch")
             :action (lambda () (launch-group group)))
            items))
    (when (plusp count)
      (let ((wins (mapcar #'comp:window-info-window windows)))
        (push (make-dock-menu-item
               :label (if (> count 1)
                          (format nil "Close All (~D)" count)
                          "Close")
               :action (lambda ()
                         (dolist (w wins)
                           (ignore-errors (comp:close-window w)))))
              items)))
    (nreverse items)))

(defun render-menu-to-surface (state surface)
  (let* ((width (gui:surface-width surface))
         (height (gui:surface-height surface))
         (pad (menu-padding))
         (row-h (menu-row-height state))
         (font (dock-tooltip-font state))
         (radius (px 10))
         (item-radius (px 6))
         (hover-idx (dock-menu-hover-index state))
         (pressed-idx (dock-menu-pressed-index state))
         (top mat:*surface-container-top*)
         (bottom mat:*surface-container-bottom*))
    (gui:vertical-gradient width height top bottom surface 0 0)
    (mat:round-surface-corners surface radius)
    (mat:fill-rounded-rect-outline surface 1 1 (- width 2) (- height 2)
                                   (max 0 (- radius 1)) (max 1 (px 1))
                                   (mat:colour-with-alpha mat:*secondary* 0.85))
    (loop for item in (dock-menu-items state)
          for idx from 0
          for iy = (+ pad (* idx row-h))
          for ix = pad
          for iw = (- width (* 2 pad))
          for ih = row-h
          do (cond
               ((eql idx pressed-idx)
                (mat:fill-rounded-rect surface ix iy iw ih item-radius
                                       mat:*primary-container* :mode :set))
               ((eql idx hover-idx)
                (mat:fill-rounded-rect surface ix iy iw ih item-radius
                                       (mat:state-layer mat:*surface-container-high* mat:state-hover)
                                       :mode :set)))
             (font:draw-string (dock-menu-item-label item) font surface
                               (+ ix (px 10))
                               (+ iy (truncate (- ih (font:line-height font)) 2)
                                  (font:ascender font))
                               (if (eql idx hover-idx)
                                   mat:*on-primary*
                                   mat:*on-surface*)))))

(defun render-menu (state)
  (let ((window (dock-menu-window state)))
    (when window
      (let* ((fb (comp:window-buffer window))
             (width (gui:surface-width fb))
             (height (gui:surface-height fb))
             (bb (ensure-surface (dock-menu-backbuffer state) width height)))
        (setf (dock-menu-backbuffer state) bb)
        (render-menu-to-surface state bb)
        (gui:bitblt :set width height bb 0 0 fb 0 0)
        (comp:damage-window window 0 0 width height)))))

(defun show-menu (state tile)
  (hide-tooltip state)
  (hide-menu state)
  (let* ((group (dock-tile-group tile))
         (items (build-menu-items state group)))
    (when items
      (let* ((font (dock-tooltip-font state))
             (pad (menu-padding))
             (row-h (menu-row-height state))
             (max-text-w (reduce #'max items
                                 :key (lambda (item)
                                        (font:string-display-width
                                         (dock-menu-item-label item) font))
                                 :initial-value (px 80)))
             (width (+ max-text-w (* 2 pad) (px 24)))
             (height (+ (* (length items) row-h) (* 2 pad)))
             (bb (gui:make-surface width height)))
        (setf (dock-menu-key state) (dock-group-key group)
              (dock-menu-items state) items
              (dock-menu-hover-index state) nil
              (dock-menu-pressed-index state) nil
              (dock-menu-backbuffer state) bb
              (dock-menu-width state) width
              (dock-menu-height state) height
              (dock-dirty state) t)
        (render-menu-to-surface state bb)
        (let* ((window (comp:make-window (dock-fifo state) width height
                                         :layer :top
                                         :initial-z-order :top
                                         :kind :dock-menu
                                         :name "Dock Menu"))
               (fb (comp:window-buffer window)))
          (setf (dock-menu-window state) window)
          (gui:bitblt :set width height bb 0 0 fb 0 0)
          (let* ((mx (- (+ (dock-tile-x tile)
                           (truncate (dock-tile-size tile) 2))
                        (truncate width 2)))
                 (mx (max 0 (min mx (- (dock-screen-width state) width))))
                 (my (max 0 (- (dock-screen-height state)
                               (dock-height state)
                               height (px 4)))))
            (comp:move-window window mx my)
            (comp:damage-window window 0 0 width height)))))))

(defun menu-index-at-point (state x y)
  (let ((w (dock-menu-width state))
        (h (dock-menu-height state))
        (pad (menu-padding))
        (row-h (menu-row-height state))
        (count (length (dock-menu-items state))))
    (when (and x y w h
               (<= pad x (- w pad 1))
               (<= pad y (- h pad 1)))
      (let ((idx (truncate (- y pad) row-h)))
        (when (and (>= idx 0) (< idx count))
          idx)))))

(defun handle-menu-mouse (state event)
  (let* ((x (comp:mouse-x-position event))
         (y (comp:mouse-y-position event))
         (buttons (comp:mouse-button-state event))
         (changes (comp:mouse-button-change event))
         (idx (menu-index-at-point state x y))
         (old-hover (dock-menu-hover-index state))
         (old-pressed (dock-menu-pressed-index state)))
    (cond
      ((and (logbitp 0 changes) (logbitp 0 buttons))
       (setf (dock-menu-pressed-index state) idx
             (dock-menu-hover-index state) idx))
      ((and (logbitp 0 changes) (not (logbitp 0 buttons)))
       (let ((pressed (dock-menu-pressed-index state))
             (items (dock-menu-items state)))
         (setf (dock-menu-pressed-index state) nil)
         (if (and pressed idx (eql pressed idx) (< idx (length items)))
             (let ((action (dock-menu-item-action (nth idx items))))
               (hide-menu state)
               (when action
                 (funcall action))
               (return-from handle-menu-mouse))
             (when (null idx)
               (hide-menu state)
               (return-from handle-menu-mouse)))))
      (t
       (setf (dock-menu-hover-index state) idx)))
    (unless (and (eql old-hover (dock-menu-hover-index state))
                 (eql old-pressed (dock-menu-pressed-index state)))
      (render-menu state))))

;;; App activation & launching.

(defun launch-group (group)
  (let ((form (dock-group-spawn-form group))
        (name (dock-group-name group)))
    (when form
      (sup:make-thread
       (lambda ()
         (mezzano.internals::log-and-ignore-errors
           (apps:spawn-form form)))
       :name (format nil "Dock launch ~A" (or name "app"))))))

(defun activate-or-launch-group (tile)
  (let* ((group (dock-tile-group tile))
         (infos (dock-group-windows group)))
    (if infos
        (let* ((active-info (find-if #'comp:window-info-activep infos))
               (visible (remove-if #'comp:window-info-minimizedp infos)))
          (cond
            ;; All windows minimized -> restore the frontmost one.
            ((null visible)
             (comp:unminimize-window (comp:window-info-window (first infos))))
            ;; Single window in this group and it's currently active -> toggle minimize!
            ((and active-info (= (length infos) 1))
             (comp:minimize-window (comp:window-info-window active-info)))
            ;; Multi-window active group -> cycle to the back-most window (restoring if minimized).
            ((and active-info (> (length infos) 1))
             (let ((target (car (last infos))))
               (comp:raise-window (comp:window-info-window target))))
            ;; Group is visible in the background -> raise its frontmost visible window.
            (t
             (comp:raise-window (comp:window-info-window (first visible))))))
        (launch-group group))))

;;; Mouse handling on the dock window.

(defun handle-mouse (state event)
  (let* ((x (comp:mouse-x-position event))
         (y (comp:mouse-y-position event))
         (buttons (comp:mouse-button-state event))
         (changes (comp:mouse-button-change event))
         (inside (and x y (>= x 0) (>= y 0)
                      (< x (dock-width state))
                      (< y (dock-height state))))
         (tile (and inside (tile-at-point state x y)))
         (key (tile-key tile))
         (old-hover (dock-hover-key state))
         (old-pressed (dock-pressed-key state))
         (old-drag (dock-drag-key state))
         (old-drop (dock-drop-index state)))
    (cond
      ;; Right button press: open context menu for tile (or close existing menu).
      ((and (logbitp 1 changes) (logbitp 1 buttons))
       (setf (dock-pressed-key state) nil
             (dock-drag-key state) nil
             (dock-drop-index state) nil
             (dock-hover-key state) key)
       (hide-tooltip state)
       (if tile
           (show-menu state tile)
           (hide-menu state)))
      ;; Left button down.
      ((and (logbitp 0 changes) (logbitp 0 buttons))
       (hide-menu state)
       (hide-tooltip state)
       (setf (dock-pressed-key state) key
             (dock-hover-key state) key
             (dock-press-x state) x
             (dock-drag-key state) nil
             (dock-drop-index state) nil
             (dock-hover-since state) (get-internal-real-time)))
      ;; Left button up.
      ((and (logbitp 0 changes) (not (logbitp 0 buttons)))
       (let ((pressed (dock-pressed-key state))
             (drag (dock-drag-key state))
             (drop (dock-drop-index state)))
         (setf (dock-pressed-key state) nil
               (dock-drag-key state) nil
               (dock-drop-index state) nil
               (dock-hover-key state) key
               (dock-hover-since state) (get-internal-real-time))
         (hide-tooltip state)
         (cond
           ((and drag drop)
            (move-group state drag drop))
           ((and pressed key (equal pressed key))
            (let ((target (find-tile-by-key state key)))
              (when target
                (activate-or-launch-group target)))))))
      ;; Motion / hover / drag.
      (t
       (cond
         ((and (dock-pressed-key state)
               (logbitp 0 buttons)
               (not (dock-drag-key state))
               (not (null x))
               (>= (abs (- x (dock-press-x state))) *drag-threshold*))
          (setf (dock-drag-key state) (dock-pressed-key state)
                (dock-drop-index state) (drop-index-for-x state x)
                (dock-hover-key state) nil)
          (hide-tooltip state))
         ((dock-drag-key state)
          (when x
            (setf (dock-drop-index state) (drop-index-for-x state x)
                  (dock-hover-key state) nil)))
         (t
          (unless (equal key old-hover)
            (setf (dock-hover-key state) key
                  (dock-hover-since state) (get-internal-real-time))
            (hide-tooltip state))
          (when (not inside)
            (setf (dock-pressed-key state) nil))))))
    (unless (and (equal old-hover (dock-hover-key state))
                 (equal old-pressed (dock-pressed-key state))
                 (equal old-drag (dock-drag-key state))
                 (eql old-drop (dock-drop-index state)))
      (setf (dock-dirty state) t))))

;;; Geometry and events.

(defun sync-dock-window (state)
  "Recompute dock layout and resize/reposition the dock window if needed.
Returns :RESIZED if a pre-rendered resize surface was just submitted."
  (when (and (dock-screen-width state) (dock-screen-height state))
    (multiple-value-bind (groups tile count) (layout-dock state)
      (declare (ignore groups))
      (let* ((screen-width (dock-screen-width state))
             (screen-height (dock-screen-height state))
             (dock-width (if (zerop count) 1 (min screen-width (* count tile))))
             (dock-height (if (zerop count) 1 tile))
             (dock-y (- screen-height dock-height))
             (strut-bottom (if (zerop count) 0 dock-height))
             (size-changed (not (and (eql dock-width (dock-width state))
                                     (eql dock-height (dock-height state)))))
             (pos-changed (not (eql dock-y (dock-y state))))
             (strut-changed (not (eql strut-bottom (dock-strut-bottom state)))))
        (setf (dock-layout-dirty state) nil)
        (when (or size-changed pos-changed strut-changed)
          (hide-tooltip state)
          (hide-menu state)
          (setf (dock-width state) dock-width
                (dock-height state) dock-height
                (dock-y state) dock-y
                (dock-strut-bottom state) strut-bottom)
          (let ((window (dock-window state)))
            (when size-changed
              ;; Pre-render into backbuffer and copy into new-fb BEFORE resizing
              ;; so the compositor never flashes a blank frame.
              (let ((bb (ensure-surface (dock-backbuffer state) dock-width dock-height))
                    (new-fb (gui:make-surface dock-width dock-height)))
                (setf (dock-backbuffer state) bb)
                (render-dock-to-surface state bb)
                (gui:bitblt :set dock-width dock-height bb 0 0 new-fb 0 0)
                (comp:resize-window window new-fb :origin :top-left)))
            (when (or size-changed pos-changed)
              (comp:move-window window 0 dock-y))
            (when strut-changed
              (comp:set-window-strut window :bottom strut-bottom))
            (when size-changed
              :resized)))))))

(defun dispatch-event (state event)
  (cond
    ((typep event 'comp:screen-geometry-update)
     (unless (and (eql (dock-screen-width state) (comp:width event))
                  (eql (dock-screen-height state) (comp:height event)))
       (setf (dock-screen-width state) (comp:width event)
             (dock-screen-height state) (comp:height event)
             (dock-layout-dirty state) t
             (dock-dirty state) t)))
    ((typep event 'comp:resize-event)
     nil)
    ((typep event 'comp:window-list-update)
     (let* ((windows (comp:listed-windows event))
            (snapshot (runnable-windows-snapshot windows)))
       (unless (equal snapshot (dock-runnable-snapshot state))
         (setf (dock-windows state) windows
               (dock-runnable-snapshot state) snapshot
               (dock-layout-dirty state) t
               (dock-dirty state) t))))
    ((typep event 'comp:mouse-event)
     (cond
       ((eql (comp:window event) (dock-window state))
        (handle-mouse state event))
       ((and (dock-menu-window state)
             (eql (comp:window event) (dock-menu-window state)))
        (handle-menu-mouse state event))))
    ((typep event 'comp:window-activation-event)
     (when (and (dock-menu-window state)
                (eql (comp:window event) (dock-menu-window state))
                (not (comp:state event)))
       (hide-menu state)))
    ((typep event 'comp:key-event)
     (when (and (dock-menu-window state)
                (eql (comp:window event) (dock-menu-window state))
                (not (comp:key-releasep event))
                (eql (comp:key-key event) #\Escape))
       (hide-menu state)))
    ((typep event 'comp:quit-event)
     (cond
       ((eql (comp:window event) (dock-window state))
        (throw 'quit nil))
       ((and (dock-menu-window state)
             (eql (comp:window event) (dock-menu-window state)))
        (hide-menu state))))
    ((typep event 'comp:window-close-event)
     (cond
       ((eql (comp:window event) (dock-window state))
        (throw 'quit nil))
       ((and (dock-menu-window state)
             (eql (comp:window event) (dock-menu-window state)))
        (setf (dock-menu-window state) nil
              (dock-menu-key state) nil
              (dock-menu-items state) nil
              (dock-menu-hover-index state) nil
              (dock-menu-pressed-index state) nil
              (dock-menu-backbuffer state) nil
              (dock-dirty state) t))))))

;;; Main loop.

(defun dock-loop (state)
  (sup:with-timer (timer :relative 0 :name "Dock")
    (loop
      ;; Drain pending events.
      (loop
        (multiple-value-bind (event validp)
            (sync:mailbox-receive (dock-fifo state) :wait-p nil)
          (unless validp
            (return))
          (mezzano.internals::log-and-ignore-errors
            (dispatch-event state event))))
      ;; Pick up applications registered dynamically after dock startup
      ;; (e.g. Music or Cave Story registered during release setup).
      (unless (eql (length (apps:apps)) (dock-known-app-count state))
        (setf (dock-layout-dirty state) t
              (dock-dirty state) t))
      (let ((resized nil))
        (when (dock-layout-dirty state)
          (setf resized (eq (sync-dock-window state) :resized)))
        (when (dock-dirty state)
          (cond
            (resized
             (setf (dock-dirty state) nil))
            ((render-dock state)
             (setf (dock-dirty state) nil)))))
      ;; Show tooltip after hovering steadily over a tile.
      (let ((hover-key (dock-hover-key state)))
        (when (and hover-key
                   (not (dock-pressed-key state))
                   (not (dock-drag-key state))
                   (not (dock-menu-window state))
                   (not (dock-tooltip-key state))
                   (dock-hover-since state)
                   (>= (- (get-internal-real-time) (dock-hover-since state))
                       (* *tooltip-delay* internal-time-units-per-second)))
          (let ((tile (find-tile-by-key state hover-key)))
            (when tile
              (show-tooltip state tile)))))
      (if (and (dock-hover-key state) (not (dock-tooltip-key state)))
          (progn
            (sup:timer-arm 0.15 timer)
            (sync:wait-for-objects timer (dock-fifo state)))
          (sync:wait-for-objects (dock-fifo state))))))

(defun dock-main (state)
  (setf (dock-tooltip-font state) (font:open-font font:*default-font* 12)
        (dock-icon-font state) (font:open-font font:*default-bold-font* 18)
        (dock-badge-font state) (font:open-font font:*default-bold-font* 10))
  (multiple-value-bind (pins order) (load-dock-config)
    (setf (dock-pins state) pins
          (dock-order state) order))
  (comp:with-window (window (dock-fifo state) 1 1
                            :layer :top
                            :initial-z-order :below-current
                            :kind :dock
                            :name "Dock")
    (setf (dock-window state) window)
    (comp:subscribe-notification window :screen-geometry)
    (comp:subscribe-notification window :window-list)
    (unwind-protect
         (catch 'quit
           (dock-loop state))
      (hide-menu state)
      (hide-tooltip state))))

(defun spawn ()
  (let* ((fifo (sup:make-fifo 50))
         (state (make-dock-state :fifo fifo)))
    (sup:make-thread
     (lambda () (dock-main state))
     :name "Dock"
     :initial-bindings
     `((*terminal-io* ,(make-instance 'mezzano.gui.popup-io-stream:popup-io-stream
                                      :title "Dock console"))
       (*standard-input* ,(make-synonym-stream '*terminal-io*))
       (*standard-output* ,(make-synonym-stream '*terminal-io*))
       (*error-output* ,(make-synonym-stream '*terminal-io*))
       (*trace-output* ,(make-synonym-stream '*terminal-io*))
       (*debug-io* ,(make-synonym-stream '*terminal-io*))
       (*query-io* ,(make-synonym-stream '*terminal-io*))))
    fifo))

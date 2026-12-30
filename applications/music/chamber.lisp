(in-package #:mezzano.gui.music-player)

;;; Drawing: State 2 — Opened Cathedral Book Chamber & Parting Sibling Spines

(defun draw-sibling-spine (ui surface ix iy iw ih si bi bk ins-sz)
  (let* ((fonts (ui-fonts ui))
         (pal (book-palette bk))
         (hov (and (eq (ui-hover-kind ui) :sibling-spine)
                   (= si (ui-hover-shelf ui)) (= bi (ui-hover-book ui))))
         (is-play (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
         (cov (book-cover-surface ui bk)))
    ;; Base velvet spine fill
    (fill-rect surface ix iy iw ih (book-palette-sliver-col pal))
    ;; Crop the patina around the spine's center at a fixed scale. An
    ;; outgoing album can briefly be wider than it is tall during a switch.
    (when (and cov (>= iw (px 14)))
      (let ((target-w (gui:surface-width surface)))
        (blit-surface-cover-crop-tinted
         cov surface (+ ix (floor (- iw target-w) 2)) iy target-w ih
         (if (book-palette-dark-txt pal) 18 26)
         (1+ ix) iy (- iw 2) ih)))
    ;; Hover jewel wash
    (when hov
      (let ((lrgb (book-palette-light-rgb pal)))
        (fill-rect surface ix iy iw ih
                   (make-colour-octets (first lrgb) (second lrgb) (third lrgb)
                                       (if (book-palette-dark-txt pal) 40 62)))))
    ;; Left accent stripe
    (fill-rect surface ix iy (if (or hov is-play) (px 3) (px 2)) ih
               (book-palette-accent-col pal))
    ;; Top & bottom gold foil ribs
    (when (> iw (px 8))
      (fill-rect surface (+ ix (px 3)) (+ iy (px 24)) (- iw (px 6)) 1 *c-gold-rib*)
      (fill-rect surface (+ ix (px 3)) (- (+ iy ih) (px 12)) (- iw (px 6)) 1 *c-gold-rib*))
    ;; Roman numeral top
    (when (>= iw (px 16))
      (draw-text-clipped surface (+ ix (truncate iw 2)) (+ iy (px 7))
                         (book-roman bk) (fonts-mono-bold fonts)
                         (cond (hov (book-palette-accent-col pal))
                               ((book-palette-dark-txt pal) *c-ivory-mute*)
                               (t *c-white-mute*))
                         ix iy iw ih :align :center))
    ;; Mounted square mini album cover inset right below top gold foil rib when wide enough!
    (let ((title-top (+ iy (px 28))))
      (when (and (>= ins-sz (px 14)) (>= iw (+ ins-sz (px 2))))
        (let* ((ins-x (+ ix (truncate (- iw ins-sz) 2)))
               (ins-y (+ iy (px 29))))
          (draw-cover-art-tile ui surface bk ins-x ins-y ins-sz ins-sz ix iy iw ih)
          (stroke-rect surface ins-x ins-y ins-sz ins-sz *c-gold-rib* 1)
          (fill-rect surface (+ ix (px 3)) (+ ins-y ins-sz (px 4))
                     (max 1 (- iw (px 6))) 1 *c-gold-rib*)
          (setf title-top (+ ins-y ins-sz (px 8)))))
      ;; Rotated -90deg album name running bottom-to-top
      (when (>= iw (px 18))
        (let* ((t-avail (- (+ iy ih (- (px 18))) title-top))
               (tfont (if (or hov is-play) (fonts-spine-bold fonts) (fonts-spine fonts)))
               (tcol (cond
                       ((book-palette-dark-txt pal)
                        (if hov *c-ivory-ink* *c-ivory-mute*))
                       (t
                        (if (or hov is-play) *c-white* *c-white-soft*)))))
          (when (> t-avail (px 20))
            (draw-vertical-text-clipped
             surface
             (+ ix (truncate iw 2))
             (- (+ iy ih) (px 18))
             (fit-text (book-name bk) tfont t-avail)
             tfont tcol
             (+ ix (px 2)) title-top (max 1 (- iw (px 4))) t-avail)))))))

(defun draw-chamber-backdrop (ui surface ix iy iw ih bk)
  "Render the stained-glass cathedral gradient + softly blurred album cover backdrop."
  (let* ((pal (book-palette bk))
         (dark-txt (book-palette-dark-txt pal))
         (bg-top (book-palette-bg-top-rgb pal))
         (bg-bot (book-palette-bg-bot-rgb pal))
         (blurred (book-blurred-cover-surface ui bk)))
    (fill-vgrad surface ix iy iw ih
                (first bg-top) (second bg-top) (third bg-top)
                (first bg-bot) (second bg-bot) (third bg-bot))
    (when blurred
      ;; Project once in window coordinates. Both edges can move past the
      ;; resting chamber during a switch, so clip only the destination slit.
      (blit-surface-cover-bilinear-tinted
       blurred surface 0 0 (gui:surface-width surface) (gui:surface-height surface)
       (if dark-txt 98 168)
       ix iy iw ih)
      ;; Gentle cathedral scrim keeps track titles crisp while letting blurred album art shine.
      (if dark-txt
          (blend-vgrad-3 surface ix iy iw ih 244 242 232 92 48 0.45 96)
          (blend-vgrad-3 surface ix iy iw ih
                         (first bg-top) (second bg-top) (third bg-top)
                         76 38 0.48 88)))))

(defun chamber-liquid-metrics (ui iy ih viewing-playing-book-p)
  (multiple-value-bind (real-frac total-sec pos-sec has-voice) (playback-fraction ui)
    (declare (ignore has-voice))
    (let* ((scrubbing (eql (ui-dragging ui) :liquid))
           (prog-frac (cond (scrubbing real-frac)
                            (viewing-playing-book-p (ui-smooth-frac ui))
                            (t 0.0f0)))
           (top-pad (px 52))
           (bot-pad (px 14))
           (liq-min-y (+ iy top-pad))
           (liq-max-y (max (+ liq-min-y (px 20)) (- (+ iy ih) bot-pad)))
           (level-yf (- (float liq-max-y 0.0f0)
                        (* (float prog-frac 0.0f0) (float (- liq-max-y liq-min-y) 0.0f0))))
           (bucket-y (clamp (* 16 (floor (round level-yf) 16)) liq-min-y liq-max-y))
           (liq-h (max 0 (- (+ iy ih) bucket-y))))
      (values prog-frac total-sec pos-sec liq-min-y liq-max-y level-yf liq-h bucket-y))))

(defun chamber-wave-band (iy ih liq-min-y level-yf bucket-y)
  "Return (values tc-y band-y0 band-y1) enclosing the live 1D liquid wave AND floating timecode.
BAND-Y0/BAND-Y1 depend ONLY on 16px-bucketed BUCKET-Y so TBUF rebuilds 16x less often!"
  (let* ((tc-y (clamp (round (- level-yf (px 19))) (+ liq-min-y (px 8)) (- (+ iy ih) (px 16))))
         (band-y0 (max (+ iy (px 46)) (- bucket-y (px 36))))
         (band-y1 (min (+ iy ih) (+ bucket-y (px 52)))))
    (values tc-y band-y0 band-y1)))

(defun draw-chamber-liquid-below (surface ix iw iy ih level-y liq-h start-y lr lg lb a0 a1 a2)
  "Fill static liquid gradient from START-Y down to IY+IH, matching LIQUID-GRADIENT-ALPHA seamlessly."
  (let ((bot (+ iy ih)))
    (when (and (< start-y bot) (plusp liq-h))
      (let* ((mid-h (max 1 (min liq-h (ash (* liq-h 72) -8))))
             (mid-y (+ level-y mid-h)))
        (cond
          ((< start-y mid-y)
           (let ((a-start (liquid-gradient-alpha start-y level-y liq-h a0 a1 a2))
                 (seg1-end (min bot mid-y)))
             (when (> seg1-end start-y)
               (blend-vgrad surface ix start-y iw (- seg1-end start-y)
                            lr lg lb a-start lr lg lb a1))
             (when (> bot mid-y)
               (blend-vgrad surface ix mid-y iw (- bot mid-y)
                            lr lg lb a1 lr lg lb a2))))
          (t
           (let ((a-start (liquid-gradient-alpha start-y level-y liq-h a0 a1 a2)))
             (blend-vgrad surface ix start-y iw (- bot start-y)
                          lr lg lb a-start lr lg lb a2))))))))

(defun draw-chamber-play-diamond (ui surface ix iy pal dark-txt playing-p viewing-playing-book-p)
  "Draw the beating play/pause diamond top-left of the chamber."
  (let* ((argb (book-palette-accent-rgb pal))
         (dx (+ ix (px 28)))
         (dy (+ iy (px 28)))
         (dr (+ (px 13) (px (* (ui-kick ui) 2.5f0))))
         (active-play (and playing-p viewing-playing-book-p))
         (glyph-col (if (and active-play (light-accent-p pal))
                        (make-colour-octets 11 13 12 255)
                        (if (and (not active-play) dark-txt) *c-ivory-ink* *c-white*))))
    (if active-play
        (fill-diamond surface dx dy dr (first argb) (second argb) (third argb) 255)
        (fill-diamond surface dx dy dr
                      (if dark-txt 13 255)
                      (if dark-txt 46 255)
                      (if dark-txt 34 255)
                      46))
    (if active-play
        (draw-pause-glyph surface dx dy (px 5) glyph-col)
        (draw-play-glyph surface dx dy (px 5) glyph-col))
    (values dx dy dr)))

(defun draw-chamber-rail-and-timecode (ui surface ix iy iw ih pal dark-txt hot-liq
                                       liq-min-y liq-max-y level-yf tc-y pos-sec total-sec
                                       &key (draw-timecode t) (clip-y0 iy) (clip-y1 (+ iy ih)))
  "Draw the clean dotless optical sight-rail with subpixel top antialiasing (and optional timecode)."
  (let* ((fonts (ui-fonts ui))
         ;; Leave generous 44px on the right for the roomy vertical seismograph!
         (rail-x (- (+ ix iw) (if (< iw (px 420)) (px 42) (px 52))))
         (rail-w (if hot-liq (max 3 (px 3)) (max 2 (px 2))))
         (rail-h (max 1 (- liq-max-y liq-min-y)))
         (ch (max 0 (- clip-y1 clip-y0)))
         (lf (float level-yf 0.0f0))
         (y-top (floor lf))
         (tip-a (max 0 (min 255 (round (* (- 1.0f0 (- lf (float y-top 0.0f0))) 255.0f0)))))
         (fill-col (if hot-liq *c-gold-bright* (book-palette-accent-col pal))))
    (when (and (> rail-x (+ ix (px 90))) (plusp ch))
      (fill-rect-clipped surface rail-x liq-min-y rail-w rail-h
                         (if dark-txt (make-colour-octets 13 46 34 (if hot-liq 64 38))
                             (make-colour-octets 255 255 255 (if hot-liq 68 38)))
                         ix clip-y0 iw ch)
      (when (and (> tip-a 2) (< y-top liq-max-y))
        (let ((r (if hot-liq 255 (first (book-palette-accent-rgb pal))))
              (g (if hot-liq 224 (second (book-palette-accent-rgb pal))))
              (b (if hot-liq 122 (third (book-palette-accent-rgb pal)))))
          (fill-rect-clipped surface rail-x y-top rail-w 1
                             (make-colour-octets r g b tip-a)
                             ix clip-y0 iw ch)))
      (fill-rect-clipped surface rail-x (1+ y-top) rail-w (max 0 (- liq-max-y (1+ y-top)))
                         fill-col
                         ix clip-y0 iw ch)
      (when draw-timecode
        (let ((tc-col (if dark-txt *c-ivory-ink* *c-gold-bright*)))
          (draw-timecode-clipped surface (- rail-x (px 12))
                                 (- tc-y (truncate (font:line-height (fonts-mono-bold fonts)) 2))
                                 pos-sec total-sec (fonts-mono-bold fonts) tc-col
                                 ix clip-y0 iw ch :align :right)))
      (values rail-x rail-h))))

(defun draw-chamber-tracks (ui surface ix iy iw ih bk pal dark-txt viewing-playing-book-p
                            slide-in record-hits &key (band-y0 nil) (band-y1 nil))
  "Draw bounded metro track stream + pinned 01/N bookends. When BAND-Y0/BAND-Y1 are given,
only draws rows intersecting [BAND-Y0, BAND-Y1) and clips strictly to that horizontal band."
  (let* ((fonts (ui-fonts ui))
         (argb (book-palette-accent-rgb pal))
         (items (book-items bk))
         (n (length items))
         (foc-idx (if (plusp n) (clamp (book-focused-idx bk) 0 (1- n)) 0))
         (tp (book-scroll-pos bk))
         (top-pin-y (+ iy (px 68)))
         (bot-pin-y (- (+ iy ih) (px 20)))
         (stream-top (+ iy (px 84)))
         (stream-bot (- (+ iy ih) (px 36)))
         (list-center-y (truncate (+ stream-top stream-bot) 2))
         (row-step (px 34))
         (row-x (+ ix (if (< iw (px 420)) (px 14) (px 22))))
         (row-max-w (max (px 60) (- iw (if (< iw (px 420)) (px 104) (px 136)))))
         (top-pin-alpha (if (> n 1) (clamp (* (- tp 2.3f0) #.(/ 1.0f0 1.4f0)) 0.0f0 1.0f0) 0.0f0))
         (bot-pin-alpha (if (> n 1) (clamp (* (- (float (1- n) 0.0f0) tp 2.3f0) #.(/ 1.0f0 1.4f0)) 0.0f0 1.0f0) 0.0f0))
         (base-clip-top (if (> top-pin-alpha 0.05f0) (- stream-top (px 6)) (+ iy (px 56))))
         (base-clip-bot (if (> bot-pin-alpha 0.05f0) (+ stream-bot (px 6)) (- (+ iy ih) (px 8))))
         (clip-top (if band-y0 (max base-clip-top band-y0) base-clip-top))
         (clip-bot (if band-y1 (min base-clip-bot band-y1) base-clip-bot))
         (clip-h (max 0 (- clip-bot clip-top)))
         (pin-clip-top (if band-y0 (max iy band-y0) iy))
         (pin-clip-bot (if band-y1 (min (+ iy ih) band-y1) (+ iy ih)))
         (pin-clip-h (max 0 (- pin-clip-bot pin-clip-top)))
         (scrolling-p (> (abs (- (float foc-idx 0.0f0) tp)) 0.005f0)))
    (when (plusp clip-h)
      (dotimes (i n)
        (let* ((d (- (float i 0.0f0) tp))
               (abs-d (abs d)))
          (when (<= abs-d 4.6f0)
            (let ((ry (round (+ list-center-y (* d row-step)))))
              (when (and (>= ry (+ iy (px 52)))
                         (<= ry (- (+ iy ih) (px 8)))
                         (or (null band-y0) (>= (+ ry (px 18)) clip-top))
                         (or (null band-y1) (<= (- ry (px 18)) clip-bot)))
                (let* ((item (aref items i))
                       (is-foc (= i foc-idx))
                       (is-play (and viewing-playing-book-p (= i (ui-play-tr ui))))
                       (is-hov (= i (ui-hover-row ui)))
                       (focus (float (exp (* (- abs-d) abs-d 0.72f0)) 0.0f0))
                       (ef-top (if (> top-pin-alpha 0.05f0)
                                   (clamp (/ (float (- ry (- stream-top (px 4))) 0.0f0) (float (px 24) 0.0f0)) 0.0f0 1.0f0)
                                   1.0f0))
                       (ef-bot (if (> bot-pin-alpha 0.05f0)
                                   (clamp (/ (float (- (+ stream-bot (px 4)) ry) 0.0f0) (float (px 24) 0.0f0)) 0.0f0 1.0f0)
                                   1.0f0))
                       (alpha (max 0.12f0 (* (- 1.0f0 (* abs-d 0.20f0)) (min ef-top ef-bot))))
                       ;; Quantize alpha to 8-step buckets when scrolling to keep text cache tiny!
                       (raw-oct (max 24 (min 255 (round (* alpha 255.0f0)))))
                       (a-oct (if scrolling-p (min 255 (logand (+ raw-oct 7) (lognot 15))) raw-oct))
                       (tfont (cond ((> focus 0.65f0) (fonts-track-hi fonts))
                                    ((> focus 0.22f0) (fonts-track-mid fonts))
                                    (t (fonts-track-lo fonts))))
                       (num-col (cond
                                  (is-play (if dark-txt
                                               (make-colour-octets (first argb) (second argb) (third argb) a-oct)
                                               (make-colour-octets 255 235 176 a-oct)))
                                  (is-foc (make-colour-octets (first argb) (second argb) (third argb) a-oct))
                                  (dark-txt (make-colour-octets 13 46 34 (round (* a-oct 0.62f0))))
                                  (t (make-colour-octets 255 255 255 (round (* a-oct 0.58f0))))))
                       (txt-col (cond
                                  ((or is-foc is-hov)
                                   (if dark-txt
                                       (make-colour-octets 13 46 34 a-oct)
                                       (make-colour-octets 255 255 255 a-oct)))
                                  (dark-txt
                                   (make-colour-octets 13 46 34 (round (* a-oct 0.64f0))))
                                  (t
                                   (make-colour-octets 255 255 255 (round (* a-oct 0.62f0))))))
                       (lbl-x (+ row-x (px 34) (round (* slide-in (+ 0.35f0 (* focus 0.65f0))))))
                       (lbl (fit-text (book-item-display-title item) tfont
                                      (max (px 40) (- row-max-w (px 40))))))
                  (when is-foc
                    (fill-rect-clipped surface row-x (- ry (px 10)) (px 3) (px 20)
                                       (make-colour-octets (first argb) (second argb) (third argb) a-oct)
                                       ix clip-top iw clip-h))
                  (draw-text-clipped surface (+ row-x (px 10))
                                     (- ry (truncate (font:line-height (fonts-mono-bold fonts)) 2))
                                     (book-item-num-str item) (fonts-mono-bold fonts) num-col
                                     ix clip-top iw clip-h)
                  (if scrolling-p
                      (draw-text-direct-clipped surface lbl-x
                                                (- ry (truncate (font:line-height tfont) 2))
                                                lbl tfont txt-col
                                                ix clip-top iw clip-h)
                      (draw-text-clipped surface lbl-x
                                         (- ry (truncate (font:line-height tfont) 2))
                                         lbl tfont txt-col
                                         ix clip-top iw clip-h))
                  (when (and record-hits (>= ry base-clip-top) (<= ry base-clip-bot))
                    (push-hit ui :row i row-x (- ry (px 16)) row-max-w (px 32))))))))))
    ;; Pinned / folding First Track (01) at top edge
    (when (and (> n 1) (> top-pin-alpha 0.02f0) (plusp pin-clip-h)
               (or (null band-y0) (>= (+ top-pin-y (px 14)) pin-clip-top))
               (or (null band-y1) (<= (- top-pin-y (px 14)) pin-clip-bot)))
      (let* ((first-item (aref items 0))
             (hov0 (= (ui-hover-row ui) 0))
             (a-oct (max 16 (min 255 (round (* top-pin-alpha (if hov0 245.0f0 164.0f0))))))
             (div-col (if dark-txt
                          (make-colour-octets 13 46 34 (round (* top-pin-alpha 42.0f0)))
                          (make-colour-octets 255 255 255 (round (* top-pin-alpha 36.0f0)))))
             (lbl (fit-text (book-item-display-title first-item)
                            (fonts-track-lo fonts) (max (px 40) (- row-max-w (px 40))))))
        (fill-rect-clipped surface (+ row-x (px 10)) (+ top-pin-y (px 11))
                           (min (max (px 40) (- row-max-w (px 20))) (px 210)) 1 div-col
                           ix pin-clip-top iw pin-clip-h)
        (draw-text-clipped surface (+ row-x (px 10))
                           (- top-pin-y (truncate (font:line-height (fonts-mono-bold fonts)) 2))
                           (book-item-num-str first-item) (fonts-mono-bold fonts)
                           (make-colour-octets (first argb) (second argb) (third argb) a-oct)
                           ix pin-clip-top iw pin-clip-h)
        (draw-text-clipped surface (+ row-x (px 34))
                           (- top-pin-y (truncate (font:line-height (fonts-track-lo fonts)) 2))
                           lbl (fonts-track-lo fonts)
                           (if dark-txt
                               (make-colour-octets 13 46 34 a-oct)
                               (make-colour-octets 255 255 255 a-oct))
                           ix pin-clip-top iw pin-clip-h)
        (when record-hits
          (push-hit ui :row 0 row-x (- top-pin-y (px 11)) row-max-w (px 22)))))
    ;; Pinned / folding Last Track (N) at bottom edge (indented clear of bottom-left corner wedge!)
    (when (and (> n 1) (> bot-pin-alpha 0.02f0) (plusp pin-clip-h)
               (or (null band-y0) (>= (+ bot-pin-y (px 14)) pin-clip-top))
               (or (null band-y1) (<= (- bot-pin-y (px 14)) pin-clip-bot)))
      (let* ((last-item (aref items (1- n)))
             (hovn (= (ui-hover-row ui) (1- n)))
             (a-oct (max 16 (min 255 (round (* bot-pin-alpha (if hovn 245.0f0 164.0f0))))))
             (div-col (if dark-txt
                          (make-colour-octets 13 46 34 (round (* bot-pin-alpha 42.0f0)))
                          (make-colour-octets 255 255 255 (round (* bot-pin-alpha 36.0f0)))))
             (bot-x (if (< ix (px 60))
                        (max (+ row-x (px 10)) (px 64))
                        (+ row-x (px 10))))
             (bot-max-w (max (px 48) (- (+ row-x row-max-w) bot-x)))
             (lbl (fit-text (book-item-display-title last-item)
                            (fonts-track-lo fonts) (max (px 32) (- bot-max-w (px 28))))))
        (fill-rect-clipped surface bot-x (- bot-pin-y (px 12))
                           (min (max (px 40) (- bot-max-w (px 10))) (px 210)) 1 div-col
                           ix pin-clip-top iw pin-clip-h)
        (draw-text-clipped surface bot-x
                           (- bot-pin-y (truncate (font:line-height (fonts-mono-bold fonts)) 2))
                           (book-item-num-str last-item) (fonts-mono-bold fonts)
                           (make-colour-octets (first argb) (second argb) (third argb) a-oct)
                           ix pin-clip-top iw pin-clip-h)
        (draw-text-clipped surface (+ bot-x (px 24))
                           (- bot-pin-y (truncate (font:line-height (fonts-track-lo fonts)) 2))
                           lbl (fonts-track-lo fonts)
                           (if dark-txt
                               (make-colour-octets 13 46 34 a-oct)
                               (make-colour-octets 255 255 255 a-oct))
                           ix pin-clip-top iw pin-clip-h)
        (when record-hits
          (push-hit ui :row (1- n) bot-x (- bot-pin-y (px 11)) bot-max-w (px 22)))))))

(defun draw-chamber-backdrop-numeral (ui surface ix iy iw ih bk pal dark-txt
                                      &key (slide-in 0) (clip-y0 iy) (clip-y1 (+ iy ih)))
  "Render giant architectural track numeral top-left with Cantarell ExtraBold + 2+4 Whisper
Accent-to-Glass vertical gradient and subtle track-switch parallax."
  (let* ((items (book-items bk))
         (n (length items))
         (clip-h (max 0 (- clip-y1 clip-y0))))
    (when (and (plusp n) (plusp clip-h))
      (let* ((foc-idx (clamp (book-focused-idx bk) 0 (1- n)))
             (tr-obj (aref items foc-idx))
             (tp (book-scroll-pos bk))
             (argb (book-palette-accent-rgb pal))
             (br (if dark-txt 13 245))
             (bg (if dark-txt 46 250))
             (bb (if dark-txt 34 255))
             (cr (+ (truncate (* br 55) 100) (truncate (* (first argb) 45) 100)))
             (cg (+ (truncate (* bg 55) 100) (truncate (* (second argb) 45) 100)))
             (cb (+ (truncate (* bb 55) 100) (truncate (* (third argb) 45) 100)))
             (crown-a (if dark-txt 28 34))
             (parallax-y (clamp (round (* (- (float foc-idx 0.0f0) tp) (float (px 14) 0.0f0)))
                                (- (px 18)) (px 18))))
        (draw-backdrop-display-text surface
                                    (+ ix (px 10) (truncate slide-in 2))
                                    (+ (- iy (px 18)) parallax-y)
                                    (book-item-num-str tr-obj)
                                    (fonts-numeral (ui-fonts ui))
                                    cr cg cb crown-a
                                    ix clip-y0 iw clip-h
                                    :track-px (- (px 5)))))))

(defun draw-chamber-song-rail (ui surface ix iy iw ih bk pal dark-txt record-hits
                               &key (clip-y0 iy) (clip-y1 (+ iy ih)))
  "Calm proportional left-margin song rail (power-law thumb sizing, continuous tp tracking,
direct click/drag scrubbing, zero harsh shine) when book has > 6 tracks."
  (let* ((n (length (book-items bk)))
         (clip-h (max 0 (- clip-y1 clip-y0))))
    (when (and (> n 6) (plusp clip-h))
      (let* ((rx (+ ix (px 9)))
             (ry0 (+ iy (px 84)))
             (ry1 (max (+ ry0 (px 40)) (- (+ iy ih) (px 66))))
             (rh (max 1 (- ry1 ry0)))
             (rw (max 2 (px 2)))
             (nf (float n 0.0f0))
             (tp (clamp (book-scroll-pos bk) 0.0f0 (float (1- n) 0.0f0)))
             (thumb-frac (clamp (* 1.05f0 (expt nf -0.58f0)) 0.10f0 0.45f0))
             (th (max (px 14) (round (* (float rh 0.0f0) thumb-frac))))
             (travel (max 0 (- rh th)))
             (ty (+ ry0 (round (* (/ tp (float (max 1 (1- n)) 0.0f0)) (float travel 0.0f0)))))
             (hot (or (eql (ui-hover-kind ui) :song-rail) (eql (ui-dragging ui) :song-rail)))
             (argb (book-palette-accent-rgb pal))
             (tr (+ (truncate (* (if dark-txt 13 220) 55) 100) (truncate (* (first argb) 45) 100)))
             (tg (+ (truncate (* (if dark-txt 46 232) 55) 100) (truncate (* (second argb) 45) 100)))
             (tb (+ (truncate (* (if dark-txt 34 248) 55) 100) (truncate (* (third argb) 45) 100))))
        (fill-rect-clipped surface rx ry0 rw rh
                           (if dark-txt
                               (make-colour-octets 13 46 34 26)
                               (make-colour-octets 215 232 252 28))
                           ix clip-y0 iw clip-h)
        (fill-rect-clipped surface rx ty (if hot (max 3 (px 3)) rw) th
                           (make-colour-octets tr tg tb (if hot 178 118))
                           ix clip-y0 iw clip-h)
        (when record-hits
          (push-hit ui :song-rail nil (- rx (px 7)) (- ry0 (px 4)) (px 16) (+ rh (px 8))
                    :min-y ry0 :max-y ry1))))))

(defun draw-chamber-wave (ui surface ix iw bottom level-yf liq-h bucket-y band-y0 band-y1
                          pal hot-liq playing-p)
  (let* ((dark (book-palette-dark-txt pal))
         (light (book-palette-light-rgb pal))
         (rim (cond (dark (book-palette-accent-rgb pal))
                    (hot-liq '(255 235 176))
                    (t '(255 255 255)))))
    (draw-liquid-meniscus surface ix iw bottom level-yf
                          (first light) (second light) (third light) (if dark 56 78)
                          (first rim) (second rim) (third rim)
                          (cond (hot-liq 248) (dark 226) (t 218))
                          hot-liq playing-p (ui-liquid-sim ui)
                          :a1 (if dark 26 34) :a2 10 :liq-h liq-h
                          :band-y0 band-y0 :band-y1 band-y1 :grad-base-y bucket-y)))

(defun draw-open-book-chamber (ui surface x y w h sh si bk bi
                               &key (record-hits t) (skip-backdrop nil) (skip-liquid-fill nil)
                                    (skip-dynamic nil) (liquid-start-y nil))
  (let* ((fonts (ui-fonts ui))
         (pal (book-palette bk))
         (dark-txt (book-palette-dark-txt pal))
         (fg (if dark-txt *c-ivory-ink* *c-white*))
         (items (book-items bk))
         (n (length items))
         (foc-idx (if (plusp n) (clamp (book-focused-idx bk) 0 (1- n)) 0))
         (tr-obj (and (plusp n) (aref items foc-idx)))
         (ix (round x)) (iy (round y)) (iw (max 1 (round w))) (ih (max 1 (round h)))
         (lrgb (book-palette-light-rgb pal))
         (playing-p (eq (music:playback-state) :playing))
         (viewing-playing-book-p (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
         (pending-liq-rail nil)
         (pending-liq-line nil)
         (pending-play nil)
         (pending-pin nil))
    ;; 1. Stained-Glass Cathedral Chamber Backdrop + Blurred Album Art
    (unless skip-backdrop
      (draw-chamber-backdrop ui surface ix iy iw ih bk))
    ;; Silky directional stained-glass light wash on track/book change
    (when (and (not skip-dynamic) (> (ui-page-wash ui) 0.02f0))
      (let* ((pw (ui-page-wash ui))
             (wy (+ iy (round (* (if (plusp (ui-page-dir ui)) (- 1.0f0 pw) pw) ih))))
             (band (px 95))
             (peak-a (round (* pw 74.0f0))))
        (blend-vgrad-3 surface ix (- wy band) iw (* 2 band)
                       (first lrgb) (second lrgb) (third lrgb)
                       0 peak-a 0.5 0)))
    ;; 2. RISING ACOUSTIC LIQUID-LIGHT FILL (ZERO bottom slop bar!)
    (multiple-value-bind (prog-frac total-sec pos-sec liq-min-y liq-max-y level-yf liq-h bucket-y)
        (chamber-liquid-metrics ui iy ih viewing-playing-book-p)
      (declare (ignore prog-frac))
      (let* ((a0 (if dark-txt 56 78))
             (a1 (if dark-txt 26 34))
             (a2 10)
             (hot-liq (or (ui-hover-liquid ui) (eql (ui-dragging ui) :liquid))))
        (multiple-value-bind (tc-y band-y0 band-y1)
            (chamber-wave-band iy ih liq-min-y level-yf bucket-y)
          (when (and (not skip-liquid-fill) (plusp liq-h))
            (draw-chamber-liquid-below surface ix iw iy ih bucket-y liq-h
                                       (or liquid-start-y band-y1)
                                       (first lrgb) (second lrgb) (third lrgb) a0 a1 a2))
          ;; Live sound-rippling subpixel-antialiased meniscus wave across chamber!
          (unless skip-dynamic
            (draw-chamber-wave ui surface ix iw (+ iy ih) level-yf liq-h bucket-y band-y0 band-y1
                               pal hot-liq (and playing-p viewing-playing-book-p)))
          ;; Dedicated Vertical Optical Sight-Rail (clean luminous rail, NO dot/diamond!)
          (multiple-value-bind (rail-x rail-h)
              (draw-chamber-rail-and-timecode ui surface ix iy iw ih pal dark-txt hot-liq
                                              liq-min-y liq-max-y
                                              (if skip-dynamic (float bucket-y 0.0f0) level-yf)
                                              tc-y pos-sec total-sec
                                              :draw-timecode (not skip-dynamic))
            (when (and record-hits rail-x)
              (setf pending-liq-rail
                    (list (- rail-x (px 16)) (- liq-min-y (px 8))
                          (px 34) (+ rail-h (px 16)) liq-min-y liq-max-y)
                    pending-liq-line
                    (list (+ ix (px 22)) (- bucket-y (px 12))
                          (max 1 (- iw (px 80))) (px 38) liq-min-y liq-max-y)))))))
    ;; 3. Giant Architectural 2+4 Whisper Accent-to-Glass Track Numeral + Play Diamond + Header
    (let* ((slide-in (round (* (- 1.0f0 (ui-enter ui)) (px 24)))))
      (when tr-obj
        (draw-chamber-backdrop-numeral ui surface ix iy iw ih bk pal dark-txt :slide-in slide-in))
      ;; Play/Pause Diamond top-left of chamber
      (let* ((dx (+ ix (px 28)))
             (dy (+ iy (px 28)))
             (dr (+ (px 13) (px (* (ui-kick ui) 2.5f0)))))
        (unless skip-dynamic
          (draw-chamber-play-diamond ui surface ix iy pal dark-txt playing-p viewing-playing-book-p))
        (when record-hits
          (setf pending-play (list (- dx dr (px 8)) (- dy dr (px 8))
                                   (* 2 (+ dr (px 8))) (* 2 (+ dr (px 8)))))))
      ;; Artist // Year eyebrow + Album Name (STRICTLY NO '30 tracks' caption!)
      (let* ((hdr-x (+ ix (px 50) (round (* slide-in 0.6f0))))
             (hdr-max-w (max (px 40) (- iw (px 160))))
             (eyebrow (fit-text (format nil "~A  //  ~A" (shelf-artist sh) (book-year-or-fmt bk))
                                (fonts-mono-bold fonts) hdr-max-w))
             (alb-title (fit-text (book-name bk) (fonts-title-xl fonts) hdr-max-w)))
        (draw-text-clipped surface hdr-x (+ iy (px 11)) eyebrow
                           (fonts-mono-bold fonts) (book-palette-accent-col pal)
                           ix iy iw ih)
        (draw-text-clipped surface (+ ix (px 50) slide-in) (+ iy (px 25)) alb-title
                           (fonts-title-xl fonts) fg
                           ix iy iw ih))
      ;; Crisp Pin link top-right inside chamber (NO duplicate Back button — bottom-left wedge handles navigation!)
      (let* ((pinned-p (music:album-pinned-p (book-key bk)))
             (pin-lbl (if pinned-p "★ PINNED" "☆ PIN"))
             (pin-x (- (+ ix iw) (px 24)))
             (pin-y (+ iy (px 20))))
        (draw-text-clipped surface pin-x pin-y pin-lbl
                           (fonts-mono-bold fonts)
                           (if pinned-p (book-palette-accent-col pal) (if dark-txt *c-ivory-mute* *c-white-mute*))
                           ix iy iw ih :align :right)
        (when record-hits
          (setf pending-pin (list (- pin-x (px 68)) (+ iy (px 10)) (px 72) (px 28)))))
      ;; 4. BOUNDED METRO TRACK STREAM (0..N-1) WITH PINNED/FOLDING FIRST (01) & LAST (N) + CALM SONG RAIL
      (draw-chamber-tracks ui surface ix iy iw ih bk pal dark-txt viewing-playing-book-p
                           slide-in record-hits)
      (draw-chamber-song-rail ui surface ix iy iw ih bk pal dark-txt record-hits))
    ;; Push chamber priority hits AFTER rows so back > play > liquid-rail > liquid-line > rows
    (when record-hits
      (when pending-liq-line
        (destructuring-bind (lx ly lw lh mn mx) pending-liq-line
          (push-hit ui :liquid-line nil lx ly lw lh :min-y mn :max-y mx)))
      (when pending-liq-rail
        (destructuring-bind (lx ly lw lh mn mx) pending-liq-rail
          (setf (ui-liquid-rail-hit ui)
                (push-hit ui :liquid-rail nil lx ly lw lh :min-y mn :max-y mx))))
      (when pending-play
        (destructuring-bind (px0 py0 pw0 ph0) pending-play
          (push-hit ui :play nil px0 py0 pw0 ph0)))
      (when pending-pin
        (destructuring-bind (px0 py0 pw0 ph0) pending-pin
          (push-hit ui :pin-book nil px0 py0 pw0 ph0))))
    ;; 5. Roomy Calibrated Vertical Mullion Seismograph aligned cleanly below header!
    (unless skip-dynamic
      (draw-seismograph surface (- (+ ix iw) (px 4)) (+ iy (px 48)) (- (+ iy ih) (px 14))
                        (ui-levels ui) (ui-pulse ui)
                        (eq (music:playback-state) :playing)
                        dark-txt
                        (book-palette-accent-rgb pal)
                        (book-palette-edge-rgb pal)
                        :bars 34 :max-amp (px 36) :bar-h (max 2 (px 2))))))

(defun draw-opened-shelf-view (ui surface top-y w h &key (record-hits t) backdrop-only)
  "Share the same weighted geometry for transition frames and cached shells.
Return the four edges of the active content as X, Y, width and height."
  (let ((sh (current-shelf ui)))
    (unless sh
      (draw-bookcase-overview ui surface top-y w h :record-hits record-hits)
      (return-from draw-opened-shelf-view nil))
    (fill-rect surface 0 top-y w h *c-obsidian*)
    (let* ((si (ui-shelf-idx ui))
           (books (shelf-books sh))
           (nb (length books))
           (act-bi (clamp (ui-book-idx ui) 0 (max 0 (1- nb))))
           (total-w (loop for bk across books sum (book-weight bk)))
           ;; Size the cover for a resting sibling, independent of hover.
           (rest-w (floor (* w +spine-weight+) (+ +open-weight+ (* (1- nb) +spine-weight+))))
           (ins-sz (mounted-cover-size rest-w h))
           (active-x 0)
           (active-width w)
           (cur-x 0.0f0))
      (when (zerop total-w) (setf total-w 1.0f0))
      (dotimes (bi nb)
        (let* ((bk (aref books bi))
               (cw (* (/ (book-weight bk) total-w) w))
               (ix (round cur-x))
               (nx (if (= bi (1- nb)) w (round (+ cur-x cw))))
               (iw (max 1 (- nx ix))))
          (if (= bi act-bi)
              (progn
                (setf active-x ix active-width iw)
                (if backdrop-only
                    (draw-chamber-backdrop ui surface ix top-y iw h bk)
                    (draw-open-book-chamber ui surface ix top-y iw h sh si bk bi
                                            :record-hits record-hits)))
              (progn
                (draw-sibling-spine ui surface ix top-y iw h si bi bk ins-sz)
                (when record-hits
                  (push-hit ui :sibling-spine bi ix top-y iw h))))
          (when (plusp bi)
            (fill-rect surface ix top-y 1 h *c-gold-seam*))
          (incf cur-x cw)))
      (values active-x top-y active-width h))))

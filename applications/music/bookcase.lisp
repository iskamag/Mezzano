(in-package #:mezzano.gui.music-player)

;;; Drawing: State 1 — Multi-Shelf Bookcase Overview (Spines & Square Covers)

(defun draw-cover-art-tile (ui surface bk x y w h &optional clip-x clip-y clip-w clip-h)
  "Draw album cover for BK into (X,Y,W,H): loaded real cover or instant Cathedral fallback."
  (let ((cov (book-cover-surface ui bk)))
    (if cov
        (blit-surface-scaled cov surface x y w h clip-x clip-y clip-w clip-h)
        ;; Instant Cathedral geometric fallback before worker completes
        (let* ((pal (book-palette bk))
               (cols (book-palette-art-cols pal))
               (c0 (first cols)) (c1 (second cols)) (ca (third cols)))
          (fill-vgrad surface x y w h
                      (first c0) (second c0) (third c0)
                      (first c1) (second c1) (third c1))
          (let* ((cx (+ x (truncate w 2)))
                 (cy (+ y (truncate h 2)))
                 (r (max 3 (truncate (min w h) 4))))
            (fill-diamond surface cx cy r (first ca) (second ca) (third ca) 110)
            (stroke-rect surface (- cx r) (- cy r) (* 2 r) (* 2 r)
                         (apply #'make-colour-octets ca) 1))))))

(defun draw-empty-bookcase (ui surface top-y w h)
  (let* ((fonts (ui-fonts ui))
         (cx (truncate w 2))
         (mid-y (+ top-y (truncate h 2)))
         (plank-h (px 10)))
    (fill-vgrad surface 0 top-y w h 11 18 15 6 9 8)
    ;; Recessed shelf bay
    (blend-vgrad surface (px 16) (+ top-y (px 24)) (- w (px 32)) (- h (px 56))
                 0 0 0 115 12 22 18 45)
    ;; Walnut & brass shelf plank
    (fill-vgrad-3 surface (px 10) (- (+ top-y h) (px 32)) (- w (px 20)) plank-h
                  158 120 50 62 45 19 0.28 18 14 7)
    ;; Carved notice + buttons
    (fill-diamond surface cx (- mid-y (px 46)) (px 10) 245 196 76 230)
    (draw-text surface cx (- mid-y (px 24))
               "THE CATHEDRAL BOOKCASE" (fonts-title-xl fonts) *c-white* :align :center)
    (draw-text surface cx (+ mid-y (px 2))
               "Add a music folder from LOCAL or a mounted ext2/FAT32 USB drive"
               (fonts-body fonts) *c-white-mute* :align :center)
    (let* ((bw (px 156)) (bh (px 28)) (gap (px 14))
           (bx0 (- cx bw (truncate gap 2)))
           (bx1 (+ cx (truncate gap 2)))
           (by (+ mid-y (px 30))))
      (let ((h1 (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :folders)))
            (h2 (and (eql (ui-hover-kind ui) :top-btn) (eql (ui-hover-data ui) :scan))))
        (fill-rect surface bx0 by bw bh (if h1 *c-btn-active* *c-btn-bg*))
        (stroke-rect surface bx0 by bw bh *c-gold* 1)
        (draw-text-centered surface bx0 by bw bh "+ ADD MUSIC FOLDERS" (fonts-small-bold fonts) *c-gold-bright*)
        (push-hit ui :top-btn :folders bx0 by bw bh)
        (fill-rect surface bx1 by bw bh (if h2 *c-btn-hover* *c-btn-bg*))
        (stroke-rect surface bx1 by bw bh *c-border-soft* 1)
        (draw-text-centered surface bx1 by bw bh "↻ RESCAN LIBRARY" (fonts-small-bold fonts) *c-white*)
        (push-hit ui :top-btn :scan bx1 by bw bh)))))

(defun mounted-cover-size (width height)
  "Reserve the title and foil ribs, scaling the mount with its spine."
  (let ((pad (max (px 4) (round width 9))))
    (max 0 (min (- width (* 2 pad)) (truncate height 3)))))

(defun preferred-spine-width (book inner-h)
  ;; Retain the variation by track count at every shelf size.
  (let ((base (max (px 32) (round inner-h 4))))
    (+ base (round (* base (min 30 (length (book-items book)))) 44))))

(defun draw-square-book (ui surface bk x y size lift is-play is-hov top-y w h)
  (let ((fonts (ui-fonts ui))
        (pal (book-palette bk)))
    ;; Cast drop shadow onto walnut shelf
    (fill-rect-clipped surface (+ x (px 4)) (+ y (px 4) (max 0 (truncate lift 2)))
                       size size *c-shadow*
                       0 top-y w h)
    ;; Real loaded square cover art (or Cathedral geometric fallback)
    (draw-cover-art-tile ui surface bk x y size size 0 top-y w h)
    ;; Subtle bottom dark scrim for legible album title
    (let ((scrim-h (min size (px 26))))
      (blend-vgrad surface x (+ y size (- scrim-h)) size scrim-h
                   4 8 6 0 4 8 6 225))
    (let* ((cfont (if (or is-play is-hov) (fonts-body-bold fonts) (fonts-body fonts)))
           (nm (fit-text (book-name bk) cfont (max (px 20) (- size (px 10))))))
      (draw-text-clipped surface (+ x (px 5))
                         (- (+ y size) (font:line-height cfont) (px 3))
                         nm cfont *c-white*
                         x top-y size h))
    ;; Playing jewel accent marker top-right
    (when is-play
      (fill-rect-clipped surface (- (+ x size) (px 9)) (+ y (px 4))
                         (px 5) (px 5) (book-palette-accent-col pal)
                         0 top-y w h))))

(defun draw-standing-book (ui surface bk x y sp-w sp-h lift is-play is-hov top-y w h)
  (let ((fonts (ui-fonts ui))
        (pal (book-palette bk))
        (cov (book-cover-surface ui bk)))
    ;; Cast book shadow + velvet spine base
    (fill-rect-clipped surface (+ x (px 3)) (+ y (px 2) (max 0 (truncate lift 3))) sp-w sp-h
                       *c-shadow* 0 top-y w h)
    (fill-rect-clipped surface x y sp-w sp-h
                       (book-palette-sliver-col pal) 0 top-y w h)
    ;; Subtle ambient cover art patina across spine body
    (when cov
      (blit-surface-cover-crop-tinted
       cov surface (+ x (px 2)) (+ y (px 1))
       (- sp-w (px 3)) (- sp-h (px 2))
       (if (book-palette-dark-txt pal) 18 28)
       0 top-y w h))
    ;; Left glowing jewel accent spine band
    (fill-rect-clipped surface x y
                       (if (or is-play is-hov) (px 4) (px 2)) sp-h
                       (book-palette-accent-col pal) 0 top-y w h)
    ;; Top gold foil rib
    (fill-rect-clipped surface (+ x (px 4)) (+ y (px 6))
                       (max 1 (- sp-w (px 8))) 1 *c-gold-rib*
                       0 top-y w h)
    (let* ((inset-sz (mounted-cover-size sp-w sp-h))
           (inset-x (+ x (truncate (- sp-w inset-sz) 2)))
           (inset-y (+ y (px 9)))
           (title-top (+ y (px 10))))
      (when (>= inset-sz (px 14))
        (draw-cover-art-tile ui surface bk
                             inset-x inset-y inset-sz inset-sz
                             0 top-y w h)
        (stroke-rect surface inset-x inset-y inset-sz inset-sz
                     *c-gold-rib* 1)
        ;; Second gold foil rib beneath mounted cover inset
        (fill-rect-clipped surface (+ x (px 4)) (+ inset-y inset-sz (px 3))
                           (max 1 (- sp-w (px 8))) 1 *c-gold-rib*
                           0 top-y w h)
        (setf title-top (+ inset-y inset-sz (px 6))))
      ;; Bottom gold foil rib
      (fill-rect-clipped surface (+ x (px 4)) (- (+ y sp-h) (px 9))
                         (max 1 (- sp-w (px 8))) 1 *c-gold-rib*
                         0 top-y w h)
      ;; Rotated -90deg crisp bottom-to-top spine title
      (let* ((t-avail-h (- (+ y sp-h (- (px 13))) title-top))
             (tfont (if (or is-play is-hov) (fonts-spine-bold fonts) (fonts-spine fonts)))
             (tcol (cond
                     ((book-palette-dark-txt pal) *c-ivory-ink*)
                     ((or is-play is-hov) *c-white*)
                     (t *c-white-soft*))))
        (when (> t-avail-h (px 16))
          (let ((fit-nm (fit-text (book-name bk) tfont t-avail-h)))
            (draw-vertical-text-clipped
             surface
             (+ x (truncate sp-w 2) 1)
             (- (+ y sp-h) (px 12))
             fit-nm tfont tcol
             (+ x (px 3)) (max top-y title-top)
             (max 1 (- sp-w (px 6)))
             (max 1 (- (min (+ top-y h) (- (+ y sp-h) (px 11)))
                       (max top-y title-top))))))))))

(defun draw-shelf-books (ui surface books si left bottom avail-w inner-h top-y w h record-hits)
  "Lay out once at rest. Pickup translates the painting, never the hit box."
  (let* ((n (length books))
         (square (ui-square-mode ui))
         (min-width (px (if square 44 24)))
         (ideal-gap (if square (max (px 8) (round inner-h 14))
                        (max (px 4) (round inner-h 30))))
         (gap (clamp (floor (- avail-w (* n min-width)) (max 1 (1- n)))
                     (px 2) ideal-gap))
         (room (- avail-w (* (max 0 (1- n)) gap)))
         (size (max min-width (min (- inner-h (px 18)) (floor room (max n 3)))))
         ;; Compress just the portion over the minimum. Cumulative rounding
         ;; distributes fractional pixels without a per-frame widths array.
         (extra (if square 0
                    (loop for book across books
                          sum (- (preferred-spine-width book inner-h) min-width))))
         (budget (clamp (- room (* n min-width)) 0 extra))
         (used 0)
         (x left))
    (dotimes (bi n)
      (when (>= x (- w (px 18))) (return))
      (let* ((bk (aref books bi))
             (is-play (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
             (is-hov (and (eq (ui-hover-kind ui) :book)
                          (= si (ui-hover-shelf ui)) (= bi (ui-hover-book ui))))
             (bw (if square size
                     (let ((start (round (* used budget) (max 1 extra))))
                       (incf used (- (preferred-spine-width bk inner-h) min-width))
                       (+ min-width (- (round (* used budget) (max 1 extra)) start)))))
             (bh (if square size
                     (min (floor (* 15 bw) 4)
                          (- inner-h (px 10) (* (mod bi 3) (px 4))))))
             (rest-y (- bottom bh (if square (px 4) 0)))
             (travel (px (if square 7 9)))
             (lift (round (* (book-hover-lift bk) travel)))
             (y (- rest-y lift)))
        (if square
            (draw-square-book ui surface bk x y size lift is-play is-hov top-y w h)
            (draw-standing-book ui surface bk x y bw bh lift is-play is-hov top-y w h))
        (stroke-rect surface x y bw bh
                     (cond (is-play (book-palette-accent-col (book-palette bk)))
                           (is-hov *c-gold*)
                           (t *c-border-soft*))
                     (if (or is-play is-hov) 2 1))
        (when record-hits
          (push-hit ui :book (cons si bi) x (- rest-y travel (px 1))
                    bw (+ bh travel (px 5))))
        (incf x (+ bw gap))))))

(defun draw-overview-seismograph (ui surface top-y w h)
  (let ((pal (active-or-playing-palette ui)))
    (draw-seismograph surface (- w (px 5)) (+ top-y (px 14)) (- (+ top-y h) (px 14))
                      (ui-levels ui) (ui-pulse ui)
                      (eq (music:playback-state) :playing)
                      nil
                      (book-palette-accent-rgb pal)
                      (book-palette-edge-rgb pal)
                      :bars 34 :max-amp (px 26) :bar-h (max 2 (px 2)))))

(defun draw-bookcase-overview (ui surface top-y w h &key (record-hits t) (draw-seismograph t))
  "Draw Multi-Shelf Bookcase Overview supporting BOTH Spines (with cover art) and Square Covers."
  (let* ((shelves (ui-shelves ui))
         (n-s (length shelves))
         (fonts (ui-fonts ui)))
    (when (zerop n-s)
      (draw-empty-bookcase ui surface top-y w h)
      (return-from draw-bookcase-overview nil))
    ;; Deep warm library backdrop (#0b120f -> #060908) + subtle blurred art of playing album
    (fill-vgrad surface 0 top-y w h 11 18 15 6 9 8)
    (let* ((pbk (playing-book ui))
           (blurred (and pbk (book-blurred-cover-surface ui pbk))))
      (when blurred
        (blit-surface-cover-bilinear-tinted blurred surface 0 top-y w h 52 0 top-y w h)))
    (let* ((left-pad (px 30))
           (top-pad (px 24))
           (bot-pad (px 48))
           (eff-h (max (px 100) (- h top-pad bot-pad)))
           (visible-s (if (<= n-s 3) n-s (clamp (truncate eff-h (px 130)) 1 4)))
           (raw-shelf-h (truncate eff-h (max 1 visible-s)))
           ;; For 1 shelf keep luxurious balanced height rather than stretching 500px tall
           (shelf-h (if (= n-s 1)
                        (min (px 250) (max (px 150) raw-shelf-h))
                        (max (px 110) raw-shelf-h)))
           (top-offset (if (= n-s 1)
                           (+ top-y top-pad (max (px 8) (truncate (- eff-h shelf-h) 3)))
                           (+ top-y top-pad)))
           (total-h (* n-s shelf-h))
           (max-scroll (float (max 0 (- total-h eff-h)) 0.0f0))
           (scroll (clamp (ui-shelf-scroll ui) 0.0f0 max-scroll))
           (plank-h (clamp (round shelf-h 18) (px 8) (px 15)))
           (label-w (min (px 122) (max (px 66) (truncate w 6)))))
      (setf (ui-shelf-scroll-target ui) (clamp (ui-shelf-scroll-target ui) 0.0f0 max-scroll))
      ;; Draw each visible artist shelf
      (dotimes (si n-s)
        (let* ((sh (aref shelves si))
               (sy (round (- (+ top-offset (* si shelf-h)) scroll)))
               (inner-h (- shelf-h plank-h)))
          (when (and (< sy (+ top-y h)) (> (+ sy shelf-h) top-y))
            (let* ((bay-y0 (max top-y sy))
                   (bay-y1 (min (+ top-y h) (+ sy inner-h)))
                   (bay-h (- bay-y1 bay-y0)))
              (when (plusp bay-h)
                ;; Recessed shelf bay interior shadow
                (blend-vgrad surface left-pad bay-y0 (- w left-pad (px 16)) (max 1 (truncate bay-h 3))
                             0 0 0 122 12 22 18 56)
                (blend-vgrad surface left-pad (+ bay-y0 (truncate bay-h 3))
                             (- w left-pad (px 16)) (max 1 (- bay-h (truncate bay-h 3)))
                             12 22 18 56 0 0 0 72))
              ;; Left brass artist shelf plaque
              (let ((is-play-sh (= si (ui-play-shelf ui)))
                    (bar-y0 (max top-y (+ sy (px 14))))
                    (bar-y1 (min (+ top-y h) (- (+ sy inner-h) (px 14)))))
                (when (> bar-y1 bar-y0)
                  (fill-rect surface (+ left-pad (px 4)) bar-y0 (px 3) (- bar-y1 bar-y0)
                             (if is-play-sh *c-gold* *c-gold-dim*)))
                (let* ((artist (shelf-artist sh))
                       (amp-pos (search " & " artist))
                       (mid-y (+ sy (truncate inner-h 2)))
                       (lh (font:line-height (fonts-mono-bold fonts)))
                       (lbl-x (+ left-pad (px 14)))
                       (lbl-max (- label-w (px 22))))
                  (if (and amp-pos (> amp-pos 0))
                      (let ((p1 (fit-text (subseq artist 0 amp-pos) (fonts-mono-bold fonts) lbl-max))
                            (p2 (fit-text (subseq artist (1+ amp-pos)) (fonts-mono-bold fonts) lbl-max)))
                        (draw-text-clipped surface lbl-x (- mid-y lh) p1
                                           (fonts-mono-bold fonts)
                                           (if is-play-sh *c-white* *c-white-soft*)
                                           left-pad top-y label-w h)
                        (draw-text-clipped surface lbl-x (+ mid-y (px 1)) p2
                                           (fonts-mono-bold fonts) *c-white-mute*
                                           left-pad top-y label-w h))
                      (draw-text-clipped surface lbl-x (- mid-y (truncate lh 2))
                                         (fit-text artist (fonts-mono-bold fonts) lbl-max)
                                         (fonts-mono-bold fonts)
                                         (if is-play-sh *c-white* *c-white-soft*)
                                         left-pad top-y label-w h))))
              (let ((bx (+ left-pad label-w (px 6))))
                (draw-shelf-books ui surface (shelf-books sh) si bx (+ sy inner-h)
                                  (max (px 80) (- w bx (px 36))) inner-h top-y w h record-hits))
              ;; Physical warm walnut & brass bookcase plank beneath every shelf!
              (let ((py0 (+ sy inner-h)))
                (when (and (< py0 (+ top-y h)) (> (+ py0 plank-h) top-y))
                  (fill-vgrad-3 surface (- left-pad (px 2)) py0 (- w left-pad (px 12)) plank-h
                                158 120 50 62 45 19 0.28 18 14 7)))))))
      (when draw-seismograph
        (draw-overview-seismograph ui surface top-y w h)))))

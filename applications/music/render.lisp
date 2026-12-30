(in-package #:mezzano.gui.music-player)

;;; Master Offscreen Frame Composition & Atomic Blit

(defun compute-overview-static-key (ui cw ch)
  (reuse-cache-key (ui-static-key ui) :overview cw ch
        (ui-square-mode ui)
        (round (* (ui-morph-anim ui) 100.0f0))
        (round (* (ui-crest-hover ui) 100.0f0))
        (round (ui-shelf-scroll ui))
        (ui-hover-kind ui)
        (ui-hover-data ui)
        (ui-hover-shelf ui)
        (ui-hover-book ui)
        (ui-play-shelf ui)
        (ui-play-book ui)
        (music:playback-state)
        (and music::*playlist* (music:playlist-repeat music::*playlist*))
        (and music::*playlist* (music:playlist-shuffle music::*playlist*))
        radio:*radio-generation*
        (ui-message ui)
        (hash-table-count (ui-cover-map ui))
        (ui-library-gen ui)
        (ui-shell-springs-active ui)))

(defun compute-chamber-static-key (ui cw ch)
  ;; Moving weights bypass the cache entirely. At rest the selected and
  ;; hovered book indices fully determine the geometry.
  (let ((control (member (ui-hover-kind ui) '(:top-btn :wedge))))
    (reuse-cache-key (ui-static-key ui) :chamber cw ch
                     (ui-shelf-idx ui) (ui-book-idx ui)
                     (and control (ui-hover-kind ui)) (and control (ui-hover-data ui))
                     (ui-hover-shelf ui) (ui-hover-book ui)
                     (ui-play-shelf ui) (ui-play-book ui)
                     (music:playback-state) (ui-message ui)
                     (hash-table-count (ui-cover-map ui)) (ui-library-gen ui))))

(defun present-region (ui buf fb cx cy x y w h)
  (when (and (plusp w) (plusp h))
    (gui:bitblt :set w h buf x y fb (+ cx x) (+ cy y))
    (comp:damage-window (ui-window ui) (+ cx x) (+ cy y) w h)))

(defun render-overview (ui buf fb cx cy cw ch)
  "Return true if the two animated strips were presented directly."
  (setf (ui-trans-key ui) nil (ui-chamber-base-key ui) nil)
  (let* ((sbuf (ensure-static-buffer ui))
         (key (unless (ui-shell-springs-active ui) (compute-overview-static-key ui cw ch)))
         (hit (and key (eq key (ui-static-key ui))))
         (strip-w (min cw (px 36)))
         (strip-x (- cw strip-w))
         (rail-w (min cw (px 24)))
         (rail-h (max 1 (- ch (px 66)))))
    (cond (hit
           (setf (ui-hits ui) (ui-static-hits ui))
           (gui:bitblt :set rail-w rail-h sbuf 0 0 buf 0 0)
           (gui:bitblt :set strip-w ch sbuf strip-x 0 buf strip-x 0))
          (t
           (setf (ui-hits ui) nil (ui-liquid-rail-hit ui) nil)
           (draw-bookcase-overview ui sbuf 0 cw ch :draw-seismograph nil)
           (draw-bookcase-chrome ui sbuf cw ch :draw-marquee nil)
           ;; Hit lists only grow by PUSH. Share the immutable tail.
           (setf (ui-static-hits ui) (ui-hits ui) (ui-static-key ui) key)
           (gui:bitblt :set cw ch sbuf 0 0 buf 0 0)))
    (draw-left-marquee ui buf ch)
    (draw-overview-seismograph ui buf 0 cw ch)
    (when hit
      (present-region ui buf fb cx cy 0 0 rail-w rail-h)
      (present-region ui buf fb cx cy strip-x 0 strip-w ch))
    hit))

(defun render-chamber (ui buf fb cx cy cw ch)
  "Return true when only the wave, meter and play diamond needed presenting."
  (setf (ui-trans-key ui) nil)
  (let* ((sbuf (ensure-static-buffer ui))
         (key (compute-chamber-static-key ui cw ch))
         (sh (current-shelf ui))
         (si (ui-shelf-idx ui))
         (books (shelf-books sh))
         (bi (clamp (ui-book-idx ui) 0 (max 0 (1- (length books)))))
         (bk (aref books bi))
         (pal (book-palette bk))
         (dark-txt (book-palette-dark-txt pal))
         (argb (book-palette-accent-rgb pal))
         (playing-p (eq (music:playback-state) :playing))
         (viewing-playing-p (and (= si (ui-play-shelf ui)) (= bi (ui-play-book ui))))
         (shell-hit-p (and (not (ui-shell-springs-active ui))
                           (eq key (ui-static-key ui))
                           (ui-chamber-rect ui)))
         (book-scroll-settled-p
           (<= (abs (- (float (book-focused-idx bk) 0.0f0) (book-scroll-pos bk))) 0.005f0))
         (settled-p (and (not (ui-shell-springs-active ui))
                         book-scroll-settled-p
                         (<= (ui-page-wash ui) 0.02f0)
                         (>= (ui-enter ui) 0.998f0))))
    ;; Step A: Ensure static shell (blurred backdrop + sibling spines + topbar) in SBUF
    (unless shell-hit-p
      (setf (ui-hits ui) nil
            (ui-liquid-rail-hit ui) nil
            (ui-chamber-base-key ui) nil)
      (multiple-value-bind (ix iy iw ih)
          (draw-opened-shelf-view ui sbuf 0 cw ch :backdrop-only t)
        (setf (ui-static-hits ui) (ui-hits ui)
              (ui-chamber-rect ui) (list ix iy iw ih)
              (ui-static-key ui) (unless (ui-shell-springs-active ui) key))
        (gui:bitblt :set cw ch sbuf 0 0 buf 0 0)))
    (destructuring-bind (ix iy iw ih) (ui-chamber-rect ui)
      (cond
        ;; Step B: Settled Chamber -> tight 3-rect dirty-band 50 FPS path!
        (settled-p
         (multiple-value-bind (pf total-sec pos-sec liq-min-y liq-max-y level-yf liq-h bucket-y)
             (chamber-liquid-metrics ui iy ih viewing-playing-p)
           (declare (ignore pf))
           (multiple-value-bind (tc-y band-y0 band-y1)
               (chamber-wave-band iy ih liq-min-y level-yf bucket-y)
             (let* ((tbuf (ensure-trans-buffer ui))
                    (items (book-items bk))
                    (foc-idx (if (plusp (length items))
                                 (clamp (book-focused-idx bk) 0 (1- (length items)))
                                 0))
                    (hot-liq (or (ui-hover-liquid ui) (eql (ui-dragging ui) :liquid)))
                    (pinned-p (music:album-pinned-p (book-key bk)))
                    ;; Key on 16px BUCKET-Y so TBUF rebuilds 16x less often!
                    (bkey (reuse-cache-key (ui-chamber-base-key ui) key bucket-y band-y0 band-y1 foc-idx
                                (ui-play-tr ui) (ui-hover-row ui)
                                (or (eql (ui-hover-kind ui) :song-rail)
                                    (eql (ui-dragging ui) :song-rail))
                                (and music::*playlist* (music:playlist-repeat music::*playlist*))
                                (and music::*playlist* (music:playlist-shuffle music::*playlist*))
                                hot-liq playing-p pinned-p))
                    (base-hit-p (and shell-hit-p (eq bkey (ui-chamber-base-key ui))))
                    (band-h (max 0 (- band-y1 band-y0)))
                    (seismo-w (min iw (px 44)))
                    (seismo-x (- (+ ix iw) seismo-w))
                    (seismo-y (+ iy (px 46)))
                    (seismo-h (max 0 (- ih (px 58)))))
               (unless base-hit-p
                 ;; Rebuild cached full static chamber in TBUF (liquid below band-y1 + header + tracks + chrome)
                 (gui:bitblt :set cw ch sbuf 0 0 tbuf 0 0)
                 (setf (ui-hits ui) (ui-static-hits ui)
                       (ui-liquid-rail-hit ui) nil)
                 (draw-open-book-chamber ui tbuf ix iy iw ih sh si bk bi
                                         :record-hits t
                                         :skip-backdrop t
                                         :skip-dynamic t
                                         :liquid-start-y band-y1)
                 (draw-mini-vis-glyphs ui tbuf cw ch :dark-txt dark-txt)
                 (draw-mode-wedge ui tbuf cw ch)
                 (draw-floating-toast ui tbuf cw ch)
                 (setf (ui-chamber-hits ui) (ui-hits ui)
                       (ui-chamber-liq-rail-hit ui) (ui-liquid-rail-hit ui)
                       (ui-chamber-base-key ui) bkey
                       (ui-last-diamond-kick ui) -1.0f0)
                 ;; Copy full chamber base to backbuffer
                 (gui:bitblt :set cw ch tbuf 0 0 buf 0 0))
               (when base-hit-p
                 (setf (ui-hits ui) (ui-chamber-hits ui)
                       (ui-liquid-rail-hit ui) (ui-chamber-liq-rail-hit ui)))
               ;; Dynamic Overlay 1: Smooth subpixel-AA 1D liquid wave + overlapping 0-2 tracks + timecode!
               (when (plusp band-h)
                 (gui:bitblt :set iw band-h sbuf ix band-y0 buf ix band-y0)
                 (draw-chamber-wave ui buf ix iw (+ iy ih) level-yf liq-h bucket-y band-y0 band-y1
                                    pal hot-liq (and playing-p viewing-playing-p))
                 (draw-chamber-rail-and-timecode ui buf ix iy iw ih pal dark-txt hot-liq
                                                 liq-min-y liq-max-y level-yf tc-y pos-sec total-sec
                                                 :draw-timecode t
                                                 :clip-y0 band-y0 :clip-y1 band-y1)
                 ;; Preserve giant 2+4 Whisper backdrop numeral if wave rises into upper chamber
                 (when (and (< band-y0 (+ iy (px 190))) (plusp (length items)))
                   (draw-chamber-backdrop-numeral ui buf ix iy iw ih bk pal dark-txt
                                                  :clip-y0 band-y0 :clip-y1 band-y1))
                 (draw-chamber-tracks ui buf ix iy iw ih bk pal dark-txt viewing-playing-p
                                      0 nil :band-y0 band-y0 :band-y1 band-y1)
                 (draw-chamber-song-rail ui buf ix iy iw ih bk pal dark-txt nil
                                         :clip-y0 band-y0 :clip-y1 band-y1)
                 ;; Keep chrome-free bottom overlays razor-crisp when wave overlaps bottom strip,
                 ;; restoring exterior strip rects from single-blended TBUF so translucent chrome
                 ;; NEVER double-blends 60x/sec outside [ix..ix+iw, band-y0..band-y1]!
                 (when (> band-y1 (- ch (px 64)))
                   (let* ((saved-hits (ui-hits ui))
                          (strip-y (max 0 (- ch (px 64))))
                          (strip-h (- ch strip-y)))
                     (draw-mini-vis-glyphs ui buf cw ch :dark-txt dark-txt)
                     (draw-mode-wedge ui buf cw ch)
                     (draw-floating-toast ui buf cw ch)
                     (when (plusp ix)
                       (gui:bitblt :set ix strip-h tbuf 0 strip-y buf 0 strip-y))
                     (when (> band-y0 strip-y)
                       (gui:bitblt :set iw (min strip-h (- band-y0 strip-y)) tbuf ix strip-y buf ix strip-y))
                     (when (< band-y1 ch)
                       (let ((ry (max strip-y band-y1)))
                         (when (< ry ch)
                           (gui:bitblt :set iw (- ch ry) tbuf ix ry buf ix ry))))
                     (when (< (+ ix iw) cw)
                       (gui:bitblt :set (- cw (+ ix iw)) strip-h tbuf (+ ix iw) strip-y buf (+ ix iw) strip-y))
                     (setf (ui-hits ui) saved-hits))))
               ;; Dynamic Overlay 2: Roomy Right Mullion Seismograph (restore only outside wave band!)
               (when (plusp seismo-h)
                 (when base-hit-p
                   (let ((top-h-s (max 0 (- (min (+ seismo-y seismo-h) band-y0) seismo-y)))
                         (bot-y-s (max seismo-y band-y1)))
                     (when (plusp top-h-s)
                       (gui:bitblt :set seismo-w top-h-s tbuf seismo-x seismo-y buf seismo-x seismo-y))
                     (let ((bot-h-s (max 0 (- (+ seismo-y seismo-h) bot-y-s))))
                       (when (plusp bot-h-s)
                         (gui:bitblt :set seismo-w bot-h-s tbuf seismo-x bot-y-s buf seismo-x bot-y-s)))))
                 (draw-seismograph buf (- (+ ix iw) (px 4)) (+ iy (px 48)) (- (+ iy ih) (px 14))
                                   (ui-levels ui) (ui-pulse ui) playing-p dark-txt
                                   argb (book-palette-edge-rgb pal)
                                   :bars 34 :max-amp (px 36) :bar-h (max 2 (px 2))))
               ;; Dynamic Overlay 3: Beating Play/Pause Diamond (only when kick changed!)
               (let* ((k (ui-kick ui))
                      (pd-dirty (or (not base-hit-p)
                                    (> (abs (- k (ui-last-diamond-kick ui))) 0.008f0)))
                      (pdx (max ix (+ ix (px 8))))
                      (pdy (max iy (+ iy (px 8))))
                      (pdw (min (px 40) (- (+ ix iw) pdx)))
                      (pdh (min (px 40) (- (+ iy ih) pdy))))
                 (when (and pd-dirty (plusp pdw) (plusp pdh))
                   (when base-hit-p
                     (gui:bitblt :set pdw pdh tbuf pdx pdy buf pdx pdy))
                   (draw-chamber-play-diamond ui buf ix iy pal dark-txt playing-p viewing-playing-p)
                   (setf (ui-last-diamond-kick ui) k))
                 ;; Commit exact dirty rectangles to live framebuffer!
                 (when base-hit-p
                   (present-region ui buf fb cx cy ix band-y0 iw band-h)
                   (present-region ui buf fb cx cy seismo-x seismo-y seismo-w seismo-h)
                   (when pd-dirty
                     (present-region ui buf fb cx cy pdx pdy pdw pdh)))
                 base-hit-p)))))
        ;; Step C: Track-scrolling / page-wash in Opened Chamber -> reuse SBUF blurred art!
        (t
         (setf (ui-chamber-base-key ui) nil
               (ui-hits ui) (ui-static-hits ui)
               (ui-liquid-rail-hit ui) nil)
         (gui:bitblt :set iw ih sbuf ix iy buf ix iy)
         ;; Also restore any exterior bottom-left strip from SBUF so translucent wedge never double-blends!
         (when (plusp ix)
           (let* ((strip-y (max 0 (- ch (px 64))))
                  (strip-h (- ch strip-y)))
             (gui:bitblt :set ix strip-h sbuf 0 strip-y buf 0 strip-y)))
         (draw-open-book-chamber ui buf ix iy iw ih sh si bk bi
                                 :record-hits t :skip-backdrop t)
         (draw-mini-vis-glyphs ui buf cw ch :dark-txt dark-txt)
         (draw-mode-wedge ui buf cw ch)
         (draw-floating-toast ui buf cw ch)
         nil)))))

(defun reset-view-layers (ui)
  (setf (ui-static-key ui) nil
        (ui-chamber-base-key ui) nil
        (ui-trans-key ui) nil
        (ui-hits ui) nil
        (ui-liquid-rail-hit ui) nil))

(defun draw-radio-transition (ui buf cw ch)
  (let* ((ra (ui-radio-anim ui))
         (e (* ra ra (- 3.0f0 (* 2.0f0 ra))))
         (sbuf (ensure-static-buffer ui))
         (tbuf (ensure-trans-buffer ui))
         (tkey (list :radio-iris cw ch (ui-book-open ui) (ui-shelf-idx ui)
                     (ui-book-idx ui) (ui-square-mode ui)))
         (icx (truncate cw 2))
         (icy (px 12))
         (max-r (+ (sqrt (+ (* (float icx 0.0f0) (float icx 0.0f0))
                            (* (float ch 0.0f0) (float ch 0.0f0))))
                   (float (px 48) 0.0f0))))
    (unless (equal tkey (ui-trans-key ui))
      (setf (ui-static-key ui) nil
            (ui-chamber-base-key ui) nil
            (ui-hits ui) nil
            (ui-liquid-rail-hit ui) nil)
      (invalidate-astrolabe-bg-cache ui)
      (if (and (ui-book-open ui) (current-shelf ui))
          (progn
            (draw-opened-shelf-view ui sbuf 0 cw ch :record-hits nil)
            (let* ((bk (current-book ui))
                   (dt (and bk (book-palette-dark-txt (book-palette bk)))))
              (draw-mini-vis-glyphs ui sbuf cw ch :dark-txt dt)
              (draw-mode-wedge ui sbuf cw ch)))
          (progn
            (draw-bookcase-overview ui sbuf 0 cw ch
                                    :record-hits nil :draw-seismograph t)
            (draw-bookcase-chrome ui sbuf cw ch)))
      (setf (ui-trans-key ui) tkey))
    (setf (ui-hits ui) nil
          (ui-liquid-rail-hit ui) nil)
    (draw-astrolabe-radio ui tbuf cw ch :use-sbuf nil)
    (draw-mini-vis-glyphs ui tbuf cw ch)
    (draw-mode-wedge ui tbuf cw ch)
    (blend-iris-wipe sbuf tbuf buf icx icy (* max-r e) (float (px 20) 0.0f0))
    (draw-floating-toast ui buf cw ch)))

(defun draw-book-transition (ui buf cw ch)
  (let* ((oa (ui-open-anim ui))
         (sbuf (ensure-static-buffer ui))
         (tbuf (ensure-trans-buffer ui))
         (key (reuse-cache-key (ui-trans-key ui) :book cw ch (ui-book-open ui)
                               (ui-shelf-idx ui) (ui-book-idx ui) (ui-square-mode ui)
                               (round (ui-shelf-scroll ui)) (ui-library-gen ui)
                               (hash-table-count (ui-cover-map ui))))
         (changed (not (eq key (ui-trans-key ui)))))
    (setf (ui-static-key ui) nil (ui-chamber-base-key ui) nil)
    (when changed
      (setf (ui-hits ui) nil (ui-liquid-rail-hit ui) nil)
      (draw-bookcase-overview ui sbuf 0 cw ch :record-hits (not (ui-book-open ui)))
      (setf (ui-trans-key ui) key))
    ;; Keep the moving slit live while opening. The overview stays at rest.
    (when (or changed (and (ui-book-open ui) (ui-shell-springs-active ui)))
      (when (ui-book-open ui)
        (setf (ui-hits ui) nil (ui-liquid-rail-hit ui) nil))
      (draw-opened-shelf-view ui tbuf 0 cw ch :record-hits (ui-book-open ui)))
    (gui:bitblt :set cw ch sbuf 0 0 buf 0 0)
    (crossfade-surfaces tbuf buf 0 oa)
    (draw-mini-vis-glyphs ui buf cw ch)
    (draw-mode-wedge ui buf cw ch)
    (draw-floating-toast ui buf cw ch)))

(defun draw-ui (ui)
  (when (ui-dirty ui)
    (let ((fb (comp:window-buffer (ui-window ui))))
      ;; Guard against compositor swapping window-buffer just before resize-event arrives
      (when (or (/= (gui:surface-width fb) (layout-fw (ui-layout ui)))
                (/= (gui:surface-height fb) (layout-fh (ui-layout ui))))
        (setf (ui-layout ui) (compute-layout (ui-frame ui) fb)
              (ui-static-key ui) nil
              (ui-trans-key ui) nil
              (ui-chamber-base-key ui) nil))
      (let* ((layout (ui-layout ui))
             (cw (layout-cw layout))
             (ch (layout-ch layout))
             (cx (layout-cx layout))
             (cy (layout-cy layout))
             (buf (ensure-backbuffer ui))
             (presented nil))
        (cond
          ((ui-vis-mode ui)
           (reset-view-layers ui)
           (draw-full-visualizer ui buf cw ch)
           (draw-floating-toast ui buf cw ch
                                :offset-bot (if (ui-vis-hud-visible ui) (px 40) 0)))
          ((ui-mini-mode ui)
           (reset-view-layers ui)
           (draw-mini-widget ui buf cw ch)
           (draw-floating-toast ui buf cw ch))
          ((ui-folders-mode ui)
           (reset-view-layers ui)
           (draw-folders-manager ui buf 0 cw ch)
           (draw-mini-vis-glyphs ui buf cw ch)
           (draw-mode-wedge ui buf cw ch)
           (draw-floating-toast ui buf cw ch))
          ((< 0.01f0 (ui-radio-anim ui) 0.99f0)
           (draw-radio-transition ui buf cw ch))
          ((ui-radio-mode ui)
           (reset-view-layers ui)
           (draw-astrolabe-radio ui buf cw ch)
           (draw-mini-vis-glyphs ui buf cw ch)
           (draw-mode-wedge ui buf cw ch)
           (draw-floating-toast ui buf cw ch))
          ((or (zerop (length (ui-shelves ui))) (< (ui-open-anim ui) 0.02f0))
           (setf presented (render-overview ui buf fb cx cy cw ch)))
          ((> (ui-open-anim ui) 0.98f0)
           (setf presented (render-chamber ui buf fb cx cy cw ch)))
          (t (draw-book-transition ui buf cw ch)))
        (unless presented
          (present-region ui buf fb cx cy 0 0 cw ch))
        (setf (ui-dirty ui) nil)))))

;;;; SIMD-accelerated blitting functions.

(in-package :mezzano.gui)

;; Line traversal functions.

(defun %bitblt-line (blender to to-offset ncols from from-offset)
  (declare (optimize speed (safety 0) (debug 1))
           (type function blender)
           (type fixnum to-offset ncols from-offset)
           (type (simple-array (unsigned-byte 32) (*)) to from))
  (loop for i fixnum below ncols do
    (funcall blender (aref from from-offset) to to-offset)
    (incf to-offset)
    (incf from-offset)))

(defun %bitset-line (blender to to-offset ncols colour)
  (declare (optimize speed (safety 0) (debug 1))
           (type function blender)
           (type fixnum to-offset ncols)
           (type (simple-array (unsigned-byte 32) (*)) to)
           (type (unsigned-byte 32) colour))
  (loop for i fixnum below ncols do
    (funcall blender colour to to-offset)
    (incf to-offset)))

(defun %bitset-mask-1-line (blender to to-offset ncols mask mask-offset colour)
  (declare (optimize speed (safety 0) (debug 1))
           (type function blender)
           (type fixnum to-offset ncols mask-offset)
           (type (simple-array (unsigned-byte 32) (*)) to)
           (type (simple-array bit (*)) mask)
           (type (unsigned-byte 32) colour))
  (loop for i fixnum below ncols do
    (when (not (eql (aref mask mask-offset) 0))
      (funcall blender colour to to-offset))
    (incf to-offset)
    (incf mask-offset)))

;;; Final blending functions.

(defun %%set-one-argb8888-argb8888 (source to to-offset)
  (declare (optimize speed (safety 0) (debug 1))
           (type (unsigned-byte 32) source)
           (type (simple-array (unsigned-byte 32) (*)) to)
           (type fixnum to-offset))
  (setf (aref to to-offset) source))

(defun %%xor-one-argb8888-argb8888 (source to to-offset)
  (declare (optimize speed (safety 0) (debug 1))
           (type (unsigned-byte 32) source)
           (type (simple-array (unsigned-byte 32) (*)) to)
           (type fixnum to-offset))
  (setf (aref to to-offset) (logxor source (aref to to-offset))))

;; Alpha-blend PIXEL into DEST.
;; GL_FUNC_ADD
;; src = GL_ONE
;; dst = GL_ONE_MINUS_SRC_ALPHA
(defun %%alpha-blend-one-argb8888-argb8888 (source to to-offset)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (unsigned-byte 32) source)
           (type (simple-array (unsigned-byte 32) (*)) to)
           (type fixnum to-offset))
  (let ((source-alpha (ldb (byte 8 24) source)))
    (declare (type fixnum source-alpha))
    (cond ((= source-alpha #x00)
           nil)
          ((= source-alpha #xFF)
           (setf (aref to to-offset) source))
          (t
           ;; Pure integer premultiplied blend: zero boxing, bit-exact with SSE pmulhuw(..., #x0101).
           (let* ((inv (the fixnum (- 255 source-alpha)))
                  (dst (aref to to-offset))
                  (da (ldb (byte 8 24) dst))
                  (dr (ldb (byte 8 16) dst))
                  (dg (ldb (byte 8 8) dst))
                  (db (ldb (byte 8 0) dst))
                  (na (+ source-alpha
                         (the fixnum (ash (the fixnum (* (the fixnum (+ (the fixnum (* da inv)) 128)) 257)) -16))))
                  (nr (+ (ldb (byte 8 16) source)
                         (the fixnum (ash (the fixnum (* (the fixnum (+ (the fixnum (* dr inv)) 128)) 257)) -16))))
                  (ng (+ (ldb (byte 8 8) source)
                         (the fixnum (ash (the fixnum (* (the fixnum (+ (the fixnum (* dg inv)) 128)) 257)) -16))))
                  (nb (+ (ldb (byte 8 0) source)
                         (the fixnum (ash (the fixnum (* (the fixnum (+ (the fixnum (* db inv)) 128)) 257)) -16)))))
             (declare (type (unsigned-byte 32) dst)
                      (type fixnum inv da dr dg db na nr ng nb))
             (when (> na 255) (setf na 255))
             (when (> nr 255) (setf nr 255))
             (when (> ng 255) (setf ng 255))
             (when (> nb 255) (setf nb 255))
             (setf (aref to to-offset)
                   (the (unsigned-byte 32)
                        (logior (the fixnum (ash na 24))
                                (the fixnum (ash nr 16))
                                (the fixnum (ash ng 8))
                                nb)))))))
  nil)

(defun %bitblt-set-line (to to-offset ncols from from-offset)
  "Fast zero-consing SSE2 line copy for :SET bitblt."
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 32) (*)) to from)
           (type fixnum to-offset ncols from-offset))
  (loop while (>= ncols 16) do
    (setf (sse:u32.4-aref to to-offset)
          (sse:u32.4-aref from from-offset)
          (sse:u32.4-aref to (the fixnum (+ to-offset 4)))
          (sse:u32.4-aref from (the fixnum (+ from-offset 4)))
          (sse:u32.4-aref to (the fixnum (+ to-offset 8)))
          (sse:u32.4-aref from (the fixnum (+ from-offset 8)))
          (sse:u32.4-aref to (the fixnum (+ to-offset 12)))
          (sse:u32.4-aref from (the fixnum (+ from-offset 12))))
    (decf ncols 16)
    (incf to-offset 16)
    (incf from-offset 16))
  (loop while (>= ncols 4) do
    (setf (sse:u32.4-aref to to-offset)
          (sse:u32.4-aref from from-offset))
    (decf ncols 4)
    (incf to-offset 4)
    (incf from-offset 4))
  (loop for i fixnum below ncols do
    (setf (aref to to-offset) (aref from from-offset))
    (incf to-offset)
    (incf from-offset))
  nil)

(defun %bitset-set-line (to to-offset ncols colour)
  "Fast zero-consing SSE2 solid fill for :SET bitset."
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 32) (*)) to)
           (type fixnum to-offset ncols)
           (type (unsigned-byte 32) colour))
  (when (>= ncols 4)
    (let* ((v0 (sse:make-sse-vector colour))
           (v4 (sse:pshufd v0 v0 #x00)))
      (loop while (>= ncols 16) do
        (setf (sse:u32.4-aref to to-offset) v4
              (sse:u32.4-aref to (the fixnum (+ to-offset 4))) v4
              (sse:u32.4-aref to (the fixnum (+ to-offset 8))) v4
              (sse:u32.4-aref to (the fixnum (+ to-offset 12))) v4)
        (decf ncols 16)
        (incf to-offset 16))
      (loop while (>= ncols 4) do
        (setf (sse:u32.4-aref to to-offset) v4)
        (decf ncols 4)
        (incf to-offset 4))))
  (loop for i fixnum below ncols do
    (setf (aref to to-offset) colour)
    (incf to-offset))
  nil)

;;; Premultiplied ARGB8888 scanlines. Keep all intermediates in XMM
;;; registers, including the last one to three pixels of a clipped glyph.

(defmacro do-pixel-groups ((pixels lanes count &rest offsets) &body body)
  ;; SSE-VECTOR-REF needs a compile-time lane count. MOVD for the tail
  ;; avoids touching neighbouring pixels, even at the end of the array.
  `(progn
     ,@(loop for n in '(4 1)
             collect `(loop while (>= ,count ,n) do
                        (macrolet ((,pixels (array index)
                                     ,(if (= n 4)
                                          '(list 'sse:u32.4-aref array index)
                                          '(list 'sse:sse-vector-ref array 1 index))))
                          (symbol-macrolet ((,lanes ,n)) ,@body))
                        (decf ,count ,n)
                        ,@(loop for offset in offsets collect `(incf ,offset ,n))))
     nil))

(declaim (inline splat-pixel divide-by-255 scale-pixels over-pixels))

(defun splat-pixel (pixel)
  (declare (type (unsigned-byte 32) pixel)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((v (sse:make-sse-vector pixel)))
    (sse:pshufd v v 0)))

(defun divide-by-255 (products)
  ;; Exact round(x/255) for 0 <= x <= 255^2. The bias fits in a word.
  (declare (type sse:sse-vector products)
           (optimize (speed 3) (safety 0) (debug 0)))
  (sse:pmulhuw (sse:paddw products (sse:make-sse-vector #x00800080008000800080008000800080))
               (sse:make-sse-vector #x01010101010101010101010101010101)))

(defun scale-pixels (pixels weights)
  ;; Two identical weight words per pixel. Multiply B/R and G/A
  ;; separately so we can obtain all four alphas with one shift.
  (declare (type sse:sse-vector pixels weights)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((rb (sse:pand pixels (sse:make-sse-vector #x00FF00FF00FF00FF00FF00FF00FF00FF)))
        (ga (sse:psrlw pixels 8)))
    (sse:por (divide-by-255 (sse:pmullw rb weights))
             (sse:psllw (divide-by-255 (sse:pmullw ga weights)) 8))))

(defun over-pixels (src dst)
  (declare (type sse:sse-vector src dst)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let* ((a (sse:psrld src 24))
         (aa (sse:por a (sse:pslld a 16)))
         (inv (sse:pxor aa (sse:make-sse-vector #x00FF00FF00FF00FF00FF00FF00FF00FF))))
    ;; Match the scalar zero-alpha shortcut even for stray RGB bits.
    (sse:paddusb (sse:pandn (sse:pcmpeqd a (sse:make-sse-vector 0)) src)
                 (scale-pixels dst inv))))

(defun %bitblt-blend-line (to to-offset ncols from from-offset)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 32) (*)) to from)
           (type fixnum to-offset ncols from-offset))
  (do-pixel-groups (pixels n ncols to-offset from-offset)
    (setf (pixels to to-offset)
          (the sse:sse-vector
               (over-pixels (pixels from from-offset) (pixels to to-offset))))))

(defun %bitset-blend-line (to to-offset ncols colour)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 32) (*)) to)
           (type fixnum to-offset ncols)
           (type (unsigned-byte 32) colour))
  (let ((alpha (ldb (byte 8 24) colour)))
    (declare (type fixnum alpha))
    (case alpha
      (0 nil)
      (255 (%bitset-set-line to to-offset ncols colour))
      (otherwise
       (let ((src (splat-pixel colour))
             (inv (splat-pixel (the (unsigned-byte 32) (* #x10001 (the fixnum (- 255 alpha)))))))
         (do-pixel-groups (pixels n ncols to-offset)
           (setf (pixels to to-offset)
                 (the sse:sse-vector
                      (sse:paddusb src (scale-pixels (pixels to to-offset) inv))))))))))

(defun %bitblt-xor-line (to to-offset ncols from from-offset)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 32) (*)) to from)
           (type fixnum to-offset ncols from-offset))
  (do-pixel-groups (pixels n ncols to-offset from-offset)
    (setf (pixels to to-offset)
          (sse:pxor (pixels from from-offset)
                    (pixels to to-offset)))))

(defun %bitset-xor-line (to to-offset ncols colour)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 32) (*)) to)
           (type fixnum to-offset ncols)
           (type (unsigned-byte 32) colour))
  (let ((src (splat-pixel colour)))
    (do-pixel-groups (pixels n ncols to-offset)
      (setf (pixels to to-offset)
            (sse:pxor src (pixels to to-offset))))))

;; Scale the colour first, including its alpha. Rounding just once after
;; merging the two multiplies would change antialiased glyph edges.
(macrolet ((define-masked-line (name op)
             `(defun ,name (to to-offset ncols mask mask-offset colour)
                (declare (optimize (speed 3) (safety 0) (debug 0))
                         (type (simple-array (unsigned-byte 32) (*)) to)
                         (type (simple-array (unsigned-byte 8) (*)) mask)
                         (type fixnum to-offset ncols mask-offset)
                         (type (unsigned-byte 32) colour))
                (let ((src (splat-pixel colour)))
                  (do-pixel-groups (pixels n ncols to-offset mask-offset)
                    (let* ((bytes (sse:sse-vector-ref mask n mask-offset))
                           (words (sse:punpcklbw bytes (sse:make-sse-vector 0)))
                           (scaled (scale-pixels src (sse:punpcklwd words words))))
                      (setf (pixels to to-offset)
                            (the sse:sse-vector
                                 ,(if op
                                      `(,op scaled (pixels to to-offset))
                                      'scaled)))))))))
  (define-masked-line %bitset-set-mask-8-line nil)
  (define-masked-line %bitset-blend-mask-8-line over-pixels)
  (define-masked-line %bitset-xor-mask-8-line sse:pxor))

(declaim (inline mix-words mix-pixels))

(defun mix-words (src dst weight)
  ;; dst*255 + (src-dst)*weight, modulo 65536. The final result is
  ;; always in [0,65025], even when the intermediate difference wraps.
  (declare (type sse:sse-vector src dst weight)
           (optimize (speed 3) (safety 0) (debug 0)))
  (divide-by-255 (sse:paddw (sse:psubw (sse:psllw dst 8) dst)
                            (sse:pmullw (sse:psubw src dst) weight))))

(defun mix-pixels (src dst weight)
  (declare (type sse:sse-vector src dst weight)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let ((zero (sse:make-sse-vector 0)))
    (sse:packuswb (mix-words (sse:punpcklbw src zero) (sse:punpcklbw dst zero) weight)
                  (mix-words (sse:punpckhbw src zero) (sse:punpckhbw dst zero) weight))))

(defun %crossfade-line (to to-offset ncols from from-offset alpha)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 32) (*)) to from)
           (type fixnum to-offset ncols from-offset)
           (type (unsigned-byte 8) alpha))
  (let ((weight (splat-pixel (the (unsigned-byte 32) (* #x10001 alpha)))))
    (do-pixel-groups (pixels n ncols to-offset from-offset)
      (setf (pixels to to-offset)
            (the sse:sse-vector
                 (mix-pixels (pixels from from-offset) (pixels to to-offset) weight))))))

(defun %bilinear-line (to offset count from upper lower width x step fy alpha bits)
  ;; WIDTH >= 2. Load two adjacent pixels per row. At the right edge
  ;; use the final pair with weight 256 instead of reading past the row.
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 32) (*)) to from)
           (type fixnum offset count upper lower width x step fy alpha)
           (type (unsigned-byte 32) bits))
  (let* ((last (- width 2))
         (limit (ash (the fixnum (1- width)) 16))
         (zero (sse:make-sse-vector 0))
         (wy (splat-pixel (the (unsigned-byte 32) (* #x10001 fy))))
         (wa (splat-pixel (the (unsigned-byte 32) (* #x10001 alpha))))
         (mask (sse:make-sse-vector bits)))
    (declare (type fixnum last limit))
    (loop for i fixnum below count do
      (let* ((pos (min x limit))
             (sx (min last (ash pos -16)))
             (fx (ash (the fixnum (- pos (the fixnum (ash sx 16)))) -8))
             (wx (splat-pixel (the (unsigned-byte 32)
                                   (+ (the fixnum (- 256 fx)) (the fixnum (ash fx 16))))))
             (a (sse:punpcklbw (sse:sse-vector-ref from 2 (the fixnum (+ upper sx))) zero))
             (b (sse:punpcklbw (sse:sse-vector-ref from 2 (the fixnum (+ lower sx))) zero))
             ;; Keep all eight fractional bits after vertical filtering.
             (v (sse:paddw (sse:psllw a 8) (sse:pmullw (sse:psubw b a) wy)))
             ;; PMADDWD takes signed words. Center at 32768, then add
             ;; back 32768 * (left-weight + right-weight) = 2^23.
             (signed (sse:pxor v (sse:make-sse-vector #x80008000800080008000800080008000)))
             (right (sse:psrldq signed 8))
             (sum (sse:pmaddwd (sse:punpcklwd signed right) wx))
             (channels (sse:psrld (sse:paddd sum (sse:make-sse-vector #x00800000008000000080000000800000)) 16))
             (words (sse:packssdw channels zero))
             (sample (sse:por mask (sse:packuswb words zero))))
        (declare (type fixnum pos sx fx))
        (if (= alpha 255)
            (setf (sse:sse-vector-ref to 1 offset) sample)
            (let* ((dst (sse:sse-vector-ref to 1 offset))
                   (mixed (mix-words (sse:punpcklbw sample zero) (sse:punpcklbw dst zero) wa)))
              (setf (sse:sse-vector-ref to 1 offset) (sse:packuswb mixed zero)))))
      (incf offset)
      (incf x step)))
  nil)

(defun %gradient-colour (top bottom fraction)
  ;; Match Material's single-float A + (B-A)*F and ties-to-even rounding.
  (declare (type (unsigned-byte 32) top bottom)
           (type single-float fraction)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let* ((a (simd-colour-to-floats top))
         (b (simd-colour-to-floats bottom))
         (f (sse:make-sse-vector-single-float fraction))
         (v (sse:addps a (sse:mulps (sse:subps b a) (sse:shufps f f 0)))))
    (simd-floats-to-colour v)))

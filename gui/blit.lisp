;;;; Optimized 2D array blitting and filling functions.

(in-package :mezzano.gui)

(defun compute-blit-info-dest-src (nrows ncols from-array from-row from-col to-array to-row to-col)
  "Clamp parameters to array boundaries, return the stride of both arrays and their undisplaced, non-complex base arrays."
  (let ((from-width (array-dimension from-array 1))
        (from-height (array-dimension from-array 0))
        (from-offset 0)
        (to-width (array-dimension to-array 1))
        (to-height (array-dimension to-array 0))
        (to-offset 0))
    ;; Only need to clamp values below zero here. nrows/ncols will
    ;; end up negative if the source/target positions are too large.
    ;; Clamp to row/column.
    (when (< to-row 0)
      (incf nrows to-row)
      (decf from-row to-row)
      (setf to-row 0))
    (when (< to-col 0)
      (incf ncols to-col)
      (decf from-col to-col)
      (setf to-col 0))
    ;; Clamp from row/column.
    (when (< from-row 0)
      (incf nrows from-row)
      (decf to-row from-row)
      (setf from-row 0))
    (when (< from-col 0)
      (incf ncols from-col)
      (decf to-col from-col)
      (setf from-col 0))
    ;; Clamp nrows/ncols.
    (setf nrows (max (min nrows (- to-height to-row) (- from-height from-row)) 0))
    (setf ncols (max (min ncols (- to-width to-col) (- from-width from-col)) 0))
    ;; Undisplace displaced arrays
    (multiple-value-bind (from-displaced-to from-displaced-offset)
        (array-displacement from-array)
      (when from-displaced-to
        (when (integerp from-displaced-to)
          (error "Memory arrays not supported"))
        (setf from-array from-displaced-to
              from-offset from-displaced-offset)))
    (multiple-value-bind (to-displaced-to to-displaced-offset)
        (array-displacement to-array)
      (when to-displaced-to
        (when (integerp to-displaced-to)
          (error "Memory arrays not supported"))
        (setf to-array to-displaced-to
              to-offset to-displaced-offset)))
    (incf from-offset (+ (* from-row from-width) from-col))
    (incf to-offset (+ (* to-row to-width) to-col))
    (values nrows ncols
            (if (mezzano.internals::%simple-1d-array-p from-array)
                from-array
                (mezzano.internals::%complex-array-storage from-array))
            from-offset from-width
            (if (mezzano.internals::%simple-1d-array-p to-array)
                to-array
                (mezzano.internals::%complex-array-storage to-array))
            to-offset to-width)))

(defun compute-blit-info-dest (nrows ncols to-array to-row to-col)
  "Clamp parameters to array boundaries, return the stride of the array and its undisplaced, non-complex base array."
  (let ((to-width (array-dimension to-array 1))
        (to-height (array-dimension to-array 0))
        (to-offset 0))
    ;; Only need to clamp values below zero here. nrows/ncols will
    ;; end up negative if the source/target positions are too large.
    ;; Clamp to row/column.
    (when (< to-row 0)
      (incf nrows to-row)
      (setf to-row 0))
    (when (< to-col 0)
      (incf ncols to-col)
      (setf to-col 0))
    ;; Clamp nrows/ncols.
    (setf nrows (min nrows (- to-height to-row)))
    (setf ncols (min ncols (- to-width to-col)))
    ;; Undisplace displaced arrays
    (multiple-value-bind (to-displaced-to to-displaced-offset)
        (array-displacement to-array)
      (when to-displaced-to
        (when (integerp to-displaced-to)
          (error "Memory arrays not supported"))
        (setf to-array to-displaced-to
              to-offset to-displaced-offset)))
    (incf to-offset (+ (* to-row to-width) to-col))
    (values nrows ncols
            (if (mezzano.internals::%simple-1d-array-p to-array)
                to-array
                (mezzano.internals::%complex-array-storage to-array))
            to-offset to-width)))

(declaim (inline simple-ub32-vector-p simple-ub8-vector-p simple-ub1-vector-p))

(defun simple-ub32-vector-p (object)
  (typep object '(simple-array (unsigned-byte 32) (*))))

(defun simple-ub8-vector-p (object)
  (typep object '(simple-array (unsigned-byte 8) (*))))

(defun simple-ub1-vector-p (object)
  (typep object '(simple-array (unsigned-byte 1) (*))))

;;; High-level functions.

;;; FIXME: BITBLT has problems with overlapping copies.

(defun 2d-array-bitblt (nrows ncols from-array from-row from-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols from from-offset from-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols from-array from-row from-col to-array to-row to-col)
    (assert (simple-ub32-vector-p from))
    (assert (simple-ub32-vector-p to))
    (when (> ncols 0)
      (dotimes (y nrows)
        #+x86-64
        (%bitblt-set-line to to-offset ncols from from-offset)
        #-x86-64
        (%bitblt-line #'%%set-one-argb8888-argb8888
                      to to-offset
                      ncols
                      from from-offset)
        (incf from-offset from-stride)
        (incf to-offset to-stride)))))

(defun 2d-array-bitblt-blend (nrows ncols from-array from-row from-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols from from-offset from-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols from-array from-row from-col to-array to-row to-col)
    (assert (simple-ub32-vector-p from))
    (assert (simple-ub32-vector-p to))
    (when (> ncols 0)
      (dotimes (y nrows)
        #+(or arm64 x86-64)
        (%bitblt-blend-line to to-offset
                            ncols
                            from from-offset)
        #-(or arm64 x86-64)
        (%bitblt-line #'%%alpha-blend-one-argb8888-argb8888
                      to to-offset
                      ncols
                      from from-offset)
        (incf from-offset from-stride)
        (incf to-offset to-stride)))))

(defun 2d-array-bitblt-xor (nrows ncols from-array from-row from-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols from from-offset from-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols from-array from-row from-col to-array to-row to-col)
    (assert (simple-ub32-vector-p from))
    (assert (simple-ub32-vector-p to))
    (when (> ncols 0)
      (dotimes (y nrows)
        #+x86-64
        (%bitblt-xor-line to to-offset ncols from from-offset)
        #-x86-64
        (%bitblt-line #'%%xor-one-argb8888-argb8888
                      to to-offset
                      ncols
                      from from-offset)
        (incf from-offset from-stride)
        (incf to-offset to-stride)))))

(defun 2d-array-bitblt-matrix (colour-matrix nrows ncols from-array from-row from-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols from from-offset from-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols from-array from-row from-col to-array to-row to-col)
    (assert (typep colour-matrix 'colour-matrix))
    (assert (simple-ub32-vector-p from))
    (assert (simple-ub32-vector-p to))
    (%2d-array-bitblt-matrix
     (colour-matrix-elements colour-matrix)
     nrows ncols
     from from-offset from-stride
     to to-offset to-stride)))

(defun %2d-array-bitblt-matrix-inner (matrix ncols from from-offset to to-offset)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type matrix4 matrix)
           (type fixnum ncols from-offset to-offset)
           (type (simple-array colour (*)) from to))
  (loop
     for x fixnum below ncols
     do
       (setf (aref to to-offset)
             (%colour-matrix-multiply matrix (aref from from-offset)))
       (incf from-offset)
       (incf to-offset)))

(defun %2d-array-bitblt-matrix (matrix nrows ncols from from-offset from-stride to to-offset to-stride)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type matrix4 matrix)
           (type fixnum nrows ncols from-offset from-stride to-offset to-stride)
           (type (simple-array colour (*)) from to))
  (loop
     for y fixnum below nrows
     do
       (%2d-array-bitblt-matrix-inner matrix ncols from from-offset to to-offset)
       (incf from-offset from-stride)
       (incf to-offset to-stride)))

(defun 2d-array-bitset (nrows ncols colour to-array to-row to-col)
  (multiple-value-bind (nrows ncols to to-offset to-stride)
      (compute-blit-info-dest nrows ncols to-array to-row to-col)
    (assert (simple-ub32-vector-p to))
    (when (> ncols 0)
      (dotimes (y nrows)
        #+x86-64
        (%bitset-set-line to to-offset ncols colour)
        #-x86-64
        (%bitset-line #'%%set-one-argb8888-argb8888
                      to to-offset
                      ncols
                      colour)
        (incf to-offset to-stride)))))

(defun 2d-array-bitset-blend (nrows ncols colour to-array to-row to-col)
  (when (eql (ldb (byte 8 24) colour) #xFF)
    ;; Fully opaque, just use BITSET.
    (return-from 2d-array-bitset-blend (2d-array-bitset nrows ncols colour to-array to-row to-col)))
  (multiple-value-bind (nrows ncols to to-offset to-stride)
      (compute-blit-info-dest nrows ncols to-array to-row to-col)
    (assert (simple-ub32-vector-p to))
    (when (and (not (eql (ldb (byte 8 24) colour) 0))
               (> ncols 0))
      (dotimes (y nrows)
        #+x86-64
        (%bitset-blend-line to to-offset ncols colour)
        #-x86-64
        (%bitset-line #'%%alpha-blend-one-argb8888-argb8888
                      to to-offset
                      ncols
                      colour)
        (incf to-offset to-stride)))))

(defun 2d-array-bitset-xor (nrows ncols colour to-array to-row to-col)
  "Exclusive OR a rectangle with COLOUR."
  (multiple-value-bind (nrows ncols to to-offset to-stride)
      (compute-blit-info-dest nrows ncols to-array to-row to-col)
    (assert (simple-ub32-vector-p to))
    (when (> ncols 0)
      (dotimes (y nrows)
        #+x86-64
        (%bitset-xor-line to to-offset ncols colour)
        #-x86-64
        (%bitset-line #'%%xor-one-argb8888-argb8888
                      to to-offset
                      ncols
                      colour)
        (incf to-offset to-stride)))))

(defun 2d-array-bitset-mask-1 (nrows ncols colour mask-array mask-row mask-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols mask mask-offset mask-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols mask-array mask-row mask-col to-array to-row to-col)
    (assert (simple-ub1-vector-p mask))
    (assert (simple-ub32-vector-p to))
    (when (> ncols 0)
      (dotimes (y nrows)
        (%bitset-mask-1-line #'%%set-one-argb8888-argb8888
                             to to-offset
                             ncols
                             mask mask-offset
                             colour)
        (incf mask-offset mask-stride)
        (incf to-offset to-stride)))))

(defun 2d-array-bitset-blend-mask-1 (nrows ncols colour mask-array mask-row mask-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols mask mask-offset mask-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols mask-array mask-row mask-col to-array to-row to-col)
    (assert (simple-ub1-vector-p mask))
    (assert (simple-ub32-vector-p to))
    (when (and (not (eql (ldb (byte 8 24) colour) 0))
               (> ncols 0))
      (dotimes (y nrows)
        (%bitset-mask-1-line #'%%alpha-blend-one-argb8888-argb8888
                             to to-offset
                             ncols
                             mask mask-offset
                             colour)
        (incf mask-offset mask-stride)
        (incf to-offset to-stride)))))

(defun 2d-array-bitset-xor-mask-1 (nrows ncols colour mask-array mask-row mask-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols mask mask-offset mask-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols mask-array mask-row mask-col to-array to-row to-col)
    (assert (simple-ub1-vector-p mask))
    (assert (simple-ub32-vector-p to))
    (when (> ncols 0)
      (dotimes (y nrows)
        (%bitset-mask-1-line #'%%xor-one-argb8888-argb8888
                             to to-offset
                             ncols
                             mask mask-offset
                             colour)
        (incf mask-offset mask-stride)
        (incf to-offset to-stride)))))

(defun 2d-array-bitset-mask-8 (nrows ncols colour mask-array mask-row mask-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols mask mask-offset mask-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols mask-array mask-row mask-col to-array to-row to-col)
    (assert (simple-ub8-vector-p mask))
    (assert (simple-ub32-vector-p to))
    (when (> ncols 0)
      (dotimes (y nrows)
        #+x86-64
        (%bitset-set-mask-8-line to to-offset ncols mask mask-offset colour)
        #-x86-64
        (%bitset-mask-8-line #'%%set-one-argb8888-argb8888
                             to to-offset
                             ncols
                             mask mask-offset
                             colour)
        (incf mask-offset mask-stride)
        (incf to-offset to-stride)))))

(defun 2d-array-bitset-blend-mask-8 (nrows ncols colour mask-array mask-row mask-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols mask mask-offset mask-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols mask-array mask-row mask-col to-array to-row to-col)
    (assert (simple-ub8-vector-p mask))
    (assert (simple-ub32-vector-p to))
    (when (and (not (eql (ldb (byte 8 24) colour) 0))
               (> ncols 0))
      (dotimes (y nrows)
        #+x86-64
        (%bitset-blend-mask-8-line to to-offset ncols mask mask-offset colour)
        #-x86-64
        (%bitset-mask-8-line #'%%alpha-blend-one-argb8888-argb8888
                             to to-offset
                             ncols
                             mask mask-offset
                             colour)
        (incf mask-offset mask-stride)
        (incf to-offset to-stride)))))

(defun 2d-array-bitset-xor-mask-8 (nrows ncols colour mask-array mask-row mask-col to-array to-row to-col)
  (multiple-value-bind (nrows ncols mask mask-offset mask-stride to to-offset to-stride)
      (compute-blit-info-dest-src nrows ncols mask-array mask-row mask-col to-array to-row to-col)
    (assert (simple-ub8-vector-p mask))
    (assert (simple-ub32-vector-p to))
    (when (> ncols 0)
      (dotimes (y nrows)
        #+x86-64
        (%bitset-xor-mask-8-line to to-offset ncols mask mask-offset colour)
        #-x86-64
        (%bitset-mask-8-line #'%%xor-one-argb8888-argb8888
                             to to-offset
                             ncols
                             mask mask-offset
                             colour)
        (incf mask-offset mask-stride)
        (incf to-offset to-stride)))))

#+arm64
(defun %bitblt-blend-line (to to-offset ncols from from-offset)
  (declare (type (simple-array (unsigned-byte 32) (*)) to from)
           (type fixnum ncols to-offset from-offset)
           (optimize speed (safety 0) (debug 0)))
  ;; Blast whole chunks of 16 pixels at once
  (loop
    while (>= ncols 16)
    do (alpha-blend-interleaved from from-offset to to-offset)
       (decf ncols 16)
       (incf to-offset 16)
       (incf from-offset 16))
  ;; 4 at a time
  (loop
    while (>= ncols 4)
    do (alpha-blend-quad from from-offset to to-offset)
       (decf ncols 4)
       (incf to-offset 4)
       (incf from-offset 4))
  ;; Finish off the remaining tail
  (loop
     for i fixnum below ncols
     for to-ofs fixnum from to-offset
     for from-ofs fixnum from from-offset
     do (%%alpha-blend-one-argb8888-argb8888 (aref from from-ofs) to to-ofs)))

;;; Surface operations which clip and resolve storage once per rectangle.

#-x86-64
(defun %gradient-colour (top bottom fraction)
  (flet ((channel (shift)
           (let ((a (ldb (byte 8 shift) top))
                 (b (ldb (byte 8 shift) bottom)))
             (ash (round (+ a (* (- b a) fraction))) shift))))
    (logior (channel 24) (channel 16) (channel 8) (channel 0))))

(defun vertical-gradient (width height top bottom dest x y)
  "Fill a rectangle with a vertical gradient between premultiplied colours.
The first row is TOP, the last BOTTOM. A single row uses TOP.
Clipping does not change the interpolation interval."
  (check-type top colour)
  (check-type bottom colour)
  (multiple-value-bind (rows cols to offset stride)
      (compute-blit-info-dest height width (surface-pixels dest) y x)
    (assert (simple-ub32-vector-p to))
    (when (and (plusp rows) (plusp cols))
      (let ((first (max 0 (- y)))
            (span (float (max 1 (1- height)) 1.0f0)))
        (dotimes (row rows)
          (let ((colour (%gradient-colour top bottom (/ (+ first row) span))))
            #+x86-64
            (%bitset-set-line to offset cols colour)
            #-x86-64
            (%bitset-line #'%%set-one-argb8888-argb8888 to offset cols colour))
          (incf offset stride))))))

#-x86-64
(defun %crossfade-line (to to-offset ncols from from-offset alpha)
  (dotimes (i ncols)
    (let ((s (aref from (+ from-offset i)))
          (d (aref to (+ to-offset i))))
      (flet ((mix (shift)
               (ash (round (+ (* alpha (ldb (byte 8 shift) s))
                              (* (- 255 alpha) (ldb (byte 8 shift) d)))
                           255)
                    shift)))
        (setf (aref to (+ to-offset i)) (logior (mix 24) (mix 16) (mix 8) (mix 0)))))))

(defun crossfade (alpha width height source source-x source-y dest dest-x dest-y)
  "Interpolate all four premultiplied channels in a clipped ARGB32 rectangle.
ALPHA is the source weight from 0 (unchanged) to 255 (copy). Like BITBLT,
source and destination rectangles should not partially overlap."
  (check-type alpha (unsigned-byte 8))
  (case alpha
    (0 nil)
    (255 (bitblt :set width height source source-x source-y dest dest-x dest-y))
    (otherwise
     (multiple-value-bind (rows cols from from-offset from-stride to to-offset to-stride)
         (compute-blit-info-dest-src height width
                                     (surface-pixels source) source-y source-x
                                     (surface-pixels dest) dest-y dest-x)
       (assert (and (simple-ub32-vector-p from) (simple-ub32-vector-p to)))
       (when (plusp cols)
         (dotimes (row rows)
           (%crossfade-line to to-offset cols from from-offset alpha)
           (incf from-offset from-stride)
           (incf to-offset to-stride)))))))

;;; Cover scaling uses the desktop's 16.16 sampling grid and eight
;;; fractional bits per axis. Clip in destination space before sampling.

(defun %bilinear-line-scalar (to offset count from upper lower width x step fy alpha bits)
  (dotimes (i count)
    (let* ((sx (ash x -16))
           (next (min (1+ sx) (1- width)))
           (fx (ldb (byte 8 8) x))
           (p00 (aref from (+ upper sx)))
           (p01 (aref from (+ upper next)))
           (p10 (aref from (+ lower sx)))
           (p11 (aref from (+ lower next)))
           (dst (aref to offset)))
      (flet ((channel (shift)
               (let* ((field (byte 8 shift))
                      (a (+ (* (- 256 fx) (ldb field p00)) (* fx (ldb field p01))))
                      (b (+ (* (- 256 fx) (ldb field p10)) (* fx (ldb field p11))))
                      (s (logior (ldb field bits) (ash (+ (* (- 256 fy) a) (* fy b)) -16))))
                 (ash (round (+ (* alpha s) (* (- 255 alpha) (ldb field dst))) 255) shift))))
        (setf (aref to offset) (logior (channel 24) (channel 16) (channel 8) (channel 0)))))
    (incf offset)
    (incf x step)))

(defun blit-cover-bilinear (source dest &key (x 0) (y 0)
                                          (width (surface-width dest))
                                          (height (surface-height dest))
                                          (alpha 255) opaque)
  "Center-crop SOURCE to cover the rectangle in DEST, preserving aspect.
Interpolate premultiplied ARGB32, then crossfade with DEST at ALPHA (0..255).
OPAQUE forces the sampled alpha to 255 for wallpapers. The surfaces must
have independent storage. Clipping to DEST does not change the sampling grid."
  (check-type alpha (unsigned-byte 8))
  (check-type x integer)
  (check-type y integer)
  (check-type width integer)
  (check-type height integer)
  (let ((sw (surface-width source)) (sh (surface-height source)))
    (when (and (plusp alpha) (plusp sw) (plusp sh) (plusp width) (plusp height))
      (multiple-value-bind (rows cols to offset stride)
          (compute-blit-info-dest height width (surface-pixels dest) y x)
        (multiple-value-bind (h w from base pitch)
            (compute-blit-info-dest sh sw (surface-pixels source) 0 0)
          (declare (ignore h w))
          (assert (and (simple-ub32-vector-p from) (simple-ub32-vector-p to)))
          (when (and (plusp rows) (plusp cols))
            (let* ((step (min (truncate (ash sw 16) width) (truncate (ash sh 16) height)))
                   (sx (+ (ash (- (ash sw 16) (* width step)) -1) (* (max 0 (- x)) step)))
                   (sy (+ (ash (- (ash sh 16) (* height step)) -1) (* (max 0 (- y)) step)))
                   (bits (if opaque #xff000000 0))
                   (line #+x86-64 (if (> sw 1) #'%bilinear-line #'%bilinear-line-scalar)
                         #-x86-64 #'%bilinear-line-scalar))
              (dotimes (row rows)
                (let* ((iy (ash sy -16))
                       (upper (+ base (* iy pitch)))
                       (lower (if (= iy (1- sh)) upper (+ upper pitch))))
                  (funcall line to offset cols from upper lower sw sx step (ldb (byte 8 8) sy)
                           alpha bits))
                (incf offset stride)
                (incf sy step)))))))))

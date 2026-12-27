;;;; Bignum arithmetic.

(in-package :mezzano.internals.numbers.bignum)

(declaim (inline bignump))
(defun bignump (object)
  (int::%object-of-type-p object int::+object-tag-bignum+))

(defconstant +bignum-fragment-width+ 64)

(deftype bignum-fragment ()
  `(unsigned-byte ,+bignum-fragment-width+))

(deftype bignum-fragment-signed ()
  `(signed-byte ,+bignum-fragment-width+))

(declaim (inline n-bignum-fragments))
(defun n-bignum-fragments (bignum)
  (the int::array-index (int::%object-header-data bignum)))

(declaim (inline bignum-fragment
                 (setf bignum-fragment)))
;; Watch out - this can create another bignum to hold the fragment.
(defun bignum-fragment (bignum n)
  (the bignum-fragment (int::%object-ref-unsigned-byte-64 bignum n)))

(defun (setf bignum-fragment) (value bignum n)
  (the bignum-fragment
       (setf (int::%%object-ref-unsigned-byte-64 bignum n)
             (the bignum-fragment value))))

(declaim (inline bignum-fragment-signed
                 (setf bignum-fragment-signed)))
(defun bignum-fragment-signed (bignum n)
  (the bignum-fragment-signed (int::%object-ref-signed-byte-64 bignum n)))

(defun (setf bignum-fragment-signed) (value bignum n)
  (the bignum-fragment-signed
       (setf (int::%%object-ref-signed-byte-64 bignum n)
             (the bignum-fragment-signed value))))

(defun %make-bignum-of-length (words)
  (mezzano.runtime::%allocate-object int::+object-tag-bignum+ words words nil))

;;; This is used by the bignum code so that bignums and fixnums don't have
;;; to be directly compared.
(defun %make-bignum-from-fixnum (n)
  (let ((bignum (%make-bignum-of-length 1)))
    (setf (int::%object-ref-signed-byte-64 bignum 0) n)
    bignum))

(defun %make-bignum (&rest fragments)
  "Assemble a potentially non-canonical bignum from the supplied fragments."
  (let* ((bignum (%make-bignum-of-length (length fragments))))
    (loop
       for i from 0
       for fragment in fragments
       do (setf (bignum-fragment bignum i) fragment))
    bignum))

(declaim (inline bignum-negative-p))
(defun bignum-negative-p (bignum)
  (logbitp (1- +bignum-fragment-width+)
           (bignum-fragment
            bignum
            (the fixnum (1- (n-bignum-fragments bignum))))))

(declaim (inline bignum-sign-fragment))
(defun bignum-sign-fragment (bignum)
  "Return the sign bit of BIGNUM extended out to a whole fragment."
  (if (bignum-negative-p bignum)
      (1- (ash 1 +bignum-fragment-width+))
      0))

(defun bignum-to-float (bignum float-zero digits)
  (let* ((negative (minusp bignum))
         (bignum (if negative (- bignum) bignum))
         (length (integer-length bignum))
         (sig (ldb (byte digits (- length digits)) bignum))
         (exp (expt (float 2 float-zero) (- length digits))))
    (* (float sig float-zero) exp (if negative -1 1))))

(defun mezzano.runtime::%%coerce-bignum-to-short-float (bignum)
  (bignum-to-float bignum 0.0s0 11))

(defun mezzano.runtime::%%coerce-bignum-to-single-float (bignum)
  (bignum-to-float bignum 0.0f0 24))

(defun mezzano.runtime::%%coerce-bignum-to-double-float (bignum)
  (bignum-to-float bignum 0.0d0 53))

(defun bignum-truncate (a b)
  "Divide two integers.
Implements the dumb mp_div algorithm from BigNum Math."
  (when (eql b 0)
    (error 'division-by-zero
           :operands (list a b)
           :operation 'truncate))
  (when (eql b 1)
    (return-from bignum-truncate (values a 0)))
  (when (eql b -1)
    (return-from bignum-truncate (values (- a) 0)))
  (let ((ta (abs a))
        (tb (abs b))
        (tq 1)
        (q 0)
        (n nil))
    ;; Check for the easy case. |a| < |b| => 0, a
    (when (< ta tb)
      (return-from bignum-truncate
        (values 0 a)))
    (setf n (- (integer-length ta) (integer-length tb)))
    (setf tb (ash tb n))
    (setf tq (ash tq n))
    ;; Divide bit-by-bit.
    (dotimes (i (1+ n))
      (when (not (> tb ta))
        (setf ta (- ta tb))
        (setf q (+ tq q)))
      (setf tb (ash tb -1)
            tq (ash tq -1)))
    ;; Quotient in Q, remainder in TA.
    ;; Correct sign.
    (when (not (eql (minusp a) (minusp b)))
      (setf q (- q)))
    (when (minusp a)
      (setf ta (- ta)))
    (values q ta)))

(defun %%bignum-multiply-unsigned (a b)
  (assert (bignump a))
  (assert (bignump b))
  (let* ((digs (+ (n-bignum-fragments a)
                  (n-bignum-fragments b)
                  1))
         (c (%make-bignum-of-length digs)))
    (dotimes (i digs)
      (setf (bignum-fragment c i) 0))
    (loop for ix from 0 below (n-bignum-fragments a) do
         (let ((u 0)
               (pb (min (n-bignum-fragments b)
                        (- digs ix))))
           (when (< pb 1)
             (return))
           (loop for iy from 0 to (1- pb) do
                (let ((r-hat (+ (bignum-fragment c (+ iy ix))
                                (%%bignum-multiply-step
                                 (bignum-fragment a ix)
                                 (bignum-fragment b iy))
                                u)))
                  (setf (bignum-fragment c (+ iy ix))
                        (ldb (byte 64 0) r-hat))
                  (setf u (ash r-hat -64))))
           (when (< (+ ix pb) digs)
             (setf (bignum-fragment c (+ ix pb)) u))))
    (%%canonicalize-bignum c)))

(defun bignum-* (a b)
  "Multiply two integers together. A and B can be bignums or fixnums."
  (cond ((eql a 1)
         (return-from bignum-* b))
        ((eql b 1)
         (return-from bignum-* a))
        ((eql a -1)
         (return-from bignum-* (- b)))
        ((eql b -1)
         (return-from bignum-* (- a)))
        ((or (eql a 0) (eql b 0))
         (return-from bignum-* 0)))
  (let ((a-negative (< a 0))
        (b-negative (< b 0))
        (c nil))
    (when a-negative
      (setf a (- a)))
    (when b-negative
      (setf b (- b)))
    (when (int::fixnump a)
      (setf a (%make-bignum-from-fixnum a)))
    (when (int::fixnump b)
      (setf b (%make-bignum-from-fixnum b)))
    (setf c (%%bignum-multiply-unsigned a b))
    (when (not (eql a-negative b-negative))
      (setf c (- c)))
    c))

(defun bignum-left-shift (integer count)
  (multiple-value-bind (quot rem)
      (truncate count 32)
    (dotimes (i quot)
      (setf integer (%%bignum-left-shift integer 32)))
    (%%bignum-left-shift integer rem)))

(defun bignum-right-shift (integer count)
  (multiple-value-bind (quot rem)
      (truncate count 32)
    (dotimes (i quot
                (%%bignum-right-shift integer rem))
      (setf integer (%%bignum-right-shift integer 32))
      (cond ((eql integer 0)
             (return 0))
            ((eql integer -1)
             (return -1))
            ((int::fixnump integer)
             (setf integer (%make-bignum-from-fixnum integer)))))))

(defun bignum-integer-length (integer)
  (do* ((n-fragments (n-bignum-fragments integer))
        (last (bignum-fragment-signed integer (1- n-fragments)))
        (len 0 (1+ len)))
       ((or (eql last 0)
            (eql last -1))
        (+ (* (1- n-fragments) 64) len))
    (setf last (ash last -1))))

(defun bignum-hash (bignum)
  (let ((n (logxor (n-bignum-fragments bignum)
                   #xb89a91d9)))
    (dotimes (i (n-bignum-fragments bignum))
      (setf n (logxor n (bignum-fragment bignum i))))
    n))

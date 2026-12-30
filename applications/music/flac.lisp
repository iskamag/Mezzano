;;;; Native streaming FLAC decoder (RFC 9639) for Harmony / Mezzano Music.
;;;;
;;;; Streams directly from a Common Lisp binary file stream without loading the
;;;; whole file into memory. Supports 8/16/20/24/32-bit PCM, mono/stereo/multi-
;;;; channel, CONSTANT/VERBATIM/FIXED/LPC subframes, Rice & Rice2 partitions,
;;;; left/right/mid-side decorrelation, SEEKTABLE + binary-search seeking, and
;;;; METADATA_BLOCK_PICTURE extraction.

(defpackage #:mezzano.music.flac
  (:use #:cl)
  (:export #:flac-decoder
           #:open-flac
           #:close-flac
           #:flac-sample-rate
           #:flac-channels
           #:flac-bits-per-sample
           #:flac-total-samples
           #:flac-position
           #:flac-eof-p
           #:flac-decode-s16le
           #:flac-seek-sample
           #:extract-flac-picture))

(in-package #:mezzano.music.flac)

(defconstant +buf-size+ 65536)

(defstruct (flac-decoder (:constructor %make-flac-decoder))
  (stream nil)
  (file-size 0 :type integer)
  (audio-start 0 :type integer)
  ;; Buffered byte reader state
  (buf (make-array +buf-size+ :element-type '(unsigned-byte 8))
       :type (simple-array (unsigned-byte 8) (*)))
  (buf-pos 0 :type fixnum)
  (buf-end 0 :type fixnum)
  (buf-file-offset 0 :type integer)
  ;; Bit accumulator (MSB-first, up to 56 live bits in a 63-bit fixnum)
  (bit-buf 0 :type (unsigned-byte 62))
  (bit-count 0 :type fixnum)
  ;; Streaminfo
  (min-blocksize 0 :type fixnum)
  (max-blocksize 4096 :type fixnum)
  (sample-rate 44100 :type fixnum)
  (channels 2 :type fixnum)
  (bits-per-sample 16 :type fixnum)
  (total-samples 0 :type integer)
  ;; Seektable: vector of #(sample-num stream-offset frame-samples)
  (seektable #() :type simple-vector)
  ;; Per-channel decode scratch buffers
  (ch-bufs nil)
  (lpc-coefs (make-array 32 :element-type '(signed-byte 32) :initial-element 0)
             :type (simple-array (signed-byte 32) (*)))
  ;; Decoded stereo S16LE staging buffer for current frame
  (pcm-buf (make-array 16384 :element-type '(unsigned-byte 8))
           :type (simple-array (unsigned-byte 8) (*)))
  (pcm-pos 0 :type fixnum)
  (pcm-end 0 :type fixnum)
  (sample-pos 0 :type integer)
  (eof-p nil))

;;; =========================================================================
;;; Low-level buffered bit reader
;;; =========================================================================

(declaim (inline refill-buffer read-byte-fast ensure-bits read-bits
                 read-signed-bits skip-bits align-byte))

(defun refill-buffer (dec)
  (declare (optimize (speed 3) (safety 0))
           (type flac-decoder dec))
  (let* ((stream (flac-decoder-stream dec))
         (buf (flac-decoder-buf dec))
         (new-off (file-position stream))
         (got (read-sequence buf stream)))
    (setf (flac-decoder-buf-file-offset dec) new-off
          (flac-decoder-buf-pos dec) 0
          (flac-decoder-buf-end dec) got)
    got))

(defun read-byte-fast (dec)
  "Return next byte 0..255 or -1 on EOF."
  (declare (optimize (speed 3) (safety 0))
           (type flac-decoder dec))
  (let ((pos (flac-decoder-buf-pos dec))
        (end (flac-decoder-buf-end dec)))
    (declare (type fixnum pos end))
    (when (>= pos end)
      (when (zerop (refill-buffer dec))
        (return-from read-byte-fast -1))
      (setf pos 0))
    (let ((b (aref (flac-decoder-buf dec) pos)))
      (setf (flac-decoder-buf-pos dec) (the fixnum (1+ pos)))
      b)))

(defun seek-file-pos (dec offset)
  "Seek underlying stream to byte OFFSET and reset bit/byte buffers."
  (file-position (flac-decoder-stream dec) offset)
  (setf (flac-decoder-buf-file-offset dec) offset
        (flac-decoder-buf-pos dec) 0
        (flac-decoder-buf-end dec) 0
        (flac-decoder-bit-buf dec) 0
        (flac-decoder-bit-count dec) 0))

(defun current-byte-offset (dec)
  "Return exact stream byte offset of the next unconsumed bit-reader byte."
  (+ (flac-decoder-buf-file-offset dec)
     (flac-decoder-buf-pos dec)
     (- (ash (flac-decoder-bit-count dec) -3))))

(defun ensure-bits (dec n)
  "Ensure at least N (<= 54) bits are available in bit-buf. Return T or NIL on EOF."
  (declare (optimize (speed 3) (safety 0))
           (type flac-decoder dec)
           (type fixnum n))
  (let ((cnt (flac-decoder-bit-count dec))
        (acc (flac-decoder-bit-buf dec)))
    (declare (type fixnum cnt)
             (type (unsigned-byte 62) acc))
    (loop while (< cnt n) do
      (let ((b (read-byte-fast dec)))
        (declare (type fixnum b))
        (when (< b 0)
          (setf (flac-decoder-bit-buf dec) acc
                (flac-decoder-bit-count dec) cnt)
          (return-from ensure-bits nil))
        (setf acc (logior (the (unsigned-byte 62) (ash acc 8)) b)
              cnt (the fixnum (+ cnt 8)))))
    (setf (flac-decoder-bit-buf dec) acc
          (flac-decoder-bit-count dec) cnt)
    t))

(defun read-bits (dec n)
  "Read N (0..32) unsigned bits MSB-first."
  (declare (optimize (speed 3) (safety 0))
           (type flac-decoder dec)
           (type (integer 0 33) n))
  (when (zerop n)
    (return-from read-bits 0))
  (unless (ensure-bits dec n)
    (error "Unexpected EOF in FLAC stream"))
  (let* ((cnt (the (integer 0 56) (- (flac-decoder-bit-count dec) n)))
         (acc (flac-decoder-bit-buf dec))
         (val (ash acc (- cnt)))
         (mask (the (unsigned-byte 62) (1- (the (unsigned-byte 62) (ash 1 cnt))))))
    (declare (type (integer 0 56) cnt)
             (type (unsigned-byte 62) acc mask))
    (setf (flac-decoder-bit-count dec) cnt
          (flac-decoder-bit-buf dec) (logand acc mask))
    val))

(defun read-signed-bits (dec n)
  "Read N (1..33) two's-complement signed bits."
  (declare (optimize (speed 3) (safety 0))
           (type flac-decoder dec)
           (type (integer 1 33) n))
  (let ((u (read-bits dec n)))
    (declare (type fixnum u))
    (if (logbitp (the (integer 0 32) (1- n)) u)
        (- u (the fixnum (ash 1 n)))
        u)))

(defun align-byte (dec)
  "Discard remaining low bits to reach a byte boundary."
  (declare (optimize (speed 3) (safety 0))
           (type flac-decoder dec))
  (let ((drop (logand (flac-decoder-bit-count dec) 7)))
    (declare (type (integer 0 7) drop))
    (when (plusp drop)
      (read-bits dec drop)))
  (values))

(defun read-unary-zeros (dec)
  "Count zero bits until the terminating 1 bit (which is consumed)."
  (declare (optimize (speed 3) (safety 0))
           (type flac-decoder dec))
  (let ((count 0)
        (cnt (flac-decoder-bit-count dec))
        (acc (flac-decoder-bit-buf dec)))
    (declare (type fixnum count)
             (type (integer 0 60) cnt)
             (type (unsigned-byte 62) acc))
    (loop
      (cond
        ((zerop cnt)
         (let ((b (read-byte-fast dec)))
           (declare (type fixnum b))
           (when (< b 0)
             (error "Unexpected EOF in unary code"))
           (if (zerop b)
               (incf count 8)
               (setf acc b
                     cnt 8))))
        (t
         (let ((len (integer-length acc)))
           (declare (type (integer 0 62) len))
           (cond
             ((zerop len)
              (incf count cnt)
              (setf cnt 0))
             (t
              (incf count (the fixnum (- cnt len)))
              (let ((new-cnt (the (integer 0 60) (1- len))))
                (setf (flac-decoder-bit-count dec) new-cnt
                      (flac-decoder-bit-buf dec)
                      (logand acc (the (unsigned-byte 62)
                                       (1- (the (unsigned-byte 62) (ash 1 new-cnt)))))))
              (return count)))))))))

(defun read-utf8-uint (dec)
  "Decode a FLAC UTF-8 coded 31-bit or 36-bit unsigned integer."
  (let ((b0 (read-bits dec 8)))
    (cond
      ((zerop (logand b0 #x80)) b0)
      ((= (logand b0 #xE0) #xC0)
       (logior (ash (logand b0 #x1F) 6) (logand (read-bits dec 8) #x3F)))
      ((= (logand b0 #xF0) #xE0)
       (let ((v (logand b0 #x0F)))
         (dotimes (i 2 v)
           (setf v (logior (ash v 6) (logand (read-bits dec 8) #x3F))))))
      ((= (logand b0 #xF8) #xF0)
       (let ((v (logand b0 #x07)))
         (dotimes (i 3 v)
           (setf v (logior (ash v 6) (logand (read-bits dec 8) #x3F))))))
      ((= (logand b0 #xFC) #xF8)
       (let ((v (logand b0 #x03)))
         (dotimes (i 4 v)
           (setf v (logior (ash v 6) (logand (read-bits dec 8) #x3F))))))
      ((= (logand b0 #xFE) #xFC)
       (let ((v (logand b0 #x01)))
         (dotimes (i 5 v)
           (setf v (logior (ash v 6) (logand (read-bits dec 8) #x3F))))))
      ((= b0 #xFE)
       (let ((v 0))
         (dotimes (i 6 v)
           (setf v (logior (ash v 6) (logand (read-bits dec 8) #x3F))))))
      (t (error "Invalid UTF-8 coded number leading byte #x~2,'0X" b0)))))

(defun read-u16be (stream)
  (let ((a (read-byte stream nil nil))
        (b (read-byte stream nil nil)))
    (and a b (logior (ash a 8) b))))

(defun read-u24be (stream)
  (let ((a (read-byte stream nil nil))
        (b (read-byte stream nil nil))
        (c (read-byte stream nil nil)))
    (and a b c (logior (ash a 16) (ash b 8) c))))

(defun read-u32be (stream)
  (let ((a (read-byte stream nil nil))
        (b (read-byte stream nil nil))
        (c (read-byte stream nil nil))
        (d (read-byte stream nil nil)))
    (and a b c d (logior (ash a 24) (ash b 16) (ash c 8) d))))

(defun read-u64be (stream)
  (let ((hi (read-u32be stream))
        (lo (read-u32be stream)))
    (and hi lo (logior (ash hi 32) lo))))

;;; =========================================================================
;;; Metadata parsing (STREAMINFO, SEEKTABLE, PICTURE)
;;; =========================================================================

(defun skip-optional-id3v2 (stream)
  "Skip any leading ID3v2 tag before the fLaC marker."
  (let ((start (file-position stream))
        (hdr (make-array 10 :element-type '(unsigned-byte 8))))
    (loop
      (let ((got (read-sequence hdr stream)))
        (if (and (= got 10)
                 (= (aref hdr 0) #x49) (= (aref hdr 1) #x44) (= (aref hdr 2) #x33)
                 (< (aref hdr 3) #xFF) (< (aref hdr 4) #xFF)
                 (< (aref hdr 6) #x80) (< (aref hdr 7) #x80)
                 (< (aref hdr 8) #x80) (< (aref hdr 9) #x80))
            (let* ((tag-size (logior (ash (aref hdr 6) 21)
                                     (ash (aref hdr 7) 14)
                                     (ash (aref hdr 8) 7)
                                     (aref hdr 9)))
                   (footer (if (logtest (aref hdr 5) #x10) 10 0)))
              (incf start (+ 10 tag-size footer))
              (file-position stream start))
            (progn
              (file-position stream start)
              (return start)))))))

(defun check-flac-magic (stream)
  (let ((magic (make-array 4 :element-type '(unsigned-byte 8))))
    (and (= (read-sequence magic stream) 4)
         (= (aref magic 0) #x66) ; f
         (= (aref magic 1) #x4C) ; L
         (= (aref magic 2) #x61) ; a
         (= (aref magic 3) #x43)))) ; C

(defun parse-metadata (dec)
  (let ((stream (flac-decoder-stream dec))
        (got-streaminfo nil)
        (seekpoints '()))
    (skip-optional-id3v2 stream)
    (unless (check-flac-magic stream)
      (error "Not a valid FLAC stream"))
    (loop
      (let ((hdr (read-byte stream nil nil)))
        (unless hdr (error "Truncated FLAC metadata"))
        (let* ((last-p (logbitp 7 hdr))
               (btype (logand hdr #x7F))
               (blen (or (read-u24be stream) (error "Truncated FLAC metadata length")))
               (block-end (+ (file-position stream) blen)))
          (case btype
            (0 ; STREAMINFO
             (when (< blen 34) (error "Invalid STREAMINFO length ~D" blen))
             (let ((si (make-array 34 :element-type '(unsigned-byte 8))))
               (read-sequence si stream)
               (let* ((min-bs (logior (ash (aref si 0) 8) (aref si 1)))
                      (max-bs (logior (ash (aref si 2) 8) (aref si 3)))
                      (sr (logior (ash (aref si 10) 12)
                                  (ash (aref si 11) 4)
                                  (ash (aref si 12) -4)))
                      (ch (1+ (logand (ash (aref si 12) -1) 7)))
                      (bps (1+ (logior (ash (logand (aref si 12) 1) 4)
                                       (ash (aref si 13) -4))))
                      (total (logior (ash (logand (aref si 13) #x0F) 32)
                                     (ash (aref si 14) 24)
                                     (ash (aref si 15) 16)
                                     (ash (aref si 16) 8)
                                     (aref si 17))))
                 (setf (flac-decoder-min-blocksize dec) min-bs
                       (flac-decoder-max-blocksize dec) (max max-bs 4096)
                       (flac-decoder-sample-rate dec) sr
                       (flac-decoder-channels dec) ch
                       (flac-decoder-bits-per-sample dec) bps
                       (flac-decoder-total-samples dec) total
                       got-streaminfo t))))
            (3 ; SEEKTABLE
             (let ((n (truncate blen 18)))
               (dotimes (i n)
                 (let ((sample (read-u64be stream))
                       (offset (read-u64be stream))
                       (nsamp (read-u16be stream)))
                   (when (and sample offset nsamp
                              (/= sample #xFFFFFFFFFFFFFFFF))
                     (push (vector sample offset nsamp) seekpoints)))))))
          (file-position stream block-end)
          (when last-p
            (setf (flac-decoder-audio-start dec) block-end)
            (return)))))
    (unless got-streaminfo
      (error "FLAC file missing STREAMINFO metadata block"))
    (setf (flac-decoder-seektable dec)
          (coerce (nreverse seekpoints) 'simple-vector))
    (let ((ch (max 2 (flac-decoder-channels dec)))
          (bs (max 4096 (flac-decoder-max-blocksize dec))))
      (ensure-scratch-capacity dec bs ch))
    (seek-file-pos dec (flac-decoder-audio-start dec))))

(defun extract-flac-picture (path)
  "Extract embedded cover image octets from FLAC METADATA_BLOCK_PICTURE (type 6).
Prefers Front Cover (picture type 3) if present; returns (values octets mime) or NIL."
  (ignore-errors
    (with-open-file (stream path :element-type '(unsigned-byte 8))
      (skip-optional-id3v2 stream)
      (unless (check-flac-magic stream)
        (return-from extract-flac-picture nil))
      (let ((best-octets nil)
            (best-mime nil)
            (best-priority 999))
        (loop
          (let ((hdr (read-byte stream nil nil)))
            (unless hdr (return))
            (let* ((last-p (logbitp 7 hdr))
                   (btype (logand hdr #x7F))
                   (blen (read-u24be stream))
                   (block-end (and blen (+ (file-position stream) blen))))
              (unless block-end (return))
              (when (and (= btype 6) (>= blen 32))
                (let* ((ptype (read-u32be stream))
                       (mlen (read-u32be stream))
                       (mime-bytes (and mlen (<= mlen 256)
                                        (make-array mlen :element-type '(unsigned-byte 8)))))
                  (when (and ptype mime-bytes (= (read-sequence mime-bytes stream) mlen))
                    (let* ((mime (map 'string #'code-char mime-bytes))
                           (dlen (read-u32be stream)))
                      (when (and dlen (<= (+ (file-position stream) dlen 20) block-end))
                        (file-position stream (+ (file-position stream) dlen 16))
                        (let ((plen (read-u32be stream)))
                          (when (and plen (plusp plen)
                                     (<= (+ (file-position stream) plen) block-end)
                                     (<= plen (* 16 1024 1024)))
                            (let ((prio (cond ((= ptype 3) 0) ; Front cover
                                              ((= ptype 0) 1) ; Other
                                              (t 2))))
                              (when (< prio best-priority)
                                (let ((pic (make-array plen :element-type '(unsigned-byte 8))))
                                  (when (= (read-sequence pic stream) plen)
                                    (setf best-octets pic
                                          best-mime mime
                                          best-priority prio))))))))))))
              (file-position stream block-end)
              (when (or last-p (zerop best-priority))
                (return)))))
        (when best-octets
          (values best-octets best-mime))))))

;;; =========================================================================
;;; Subframe & Residual decoding
;;; =========================================================================

(defun decode-residual (dec out blocksize predictor-order)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type flac-decoder dec)
           (type (simple-array (signed-byte 32) (*)) out)
           (type fixnum blocksize predictor-order))
  (let* ((method (read-bits dec 2))
         (param-bits (if (zerop method) 4 5))
         (escape-code (if (zerop method) 15 31))
         (partition-order (read-bits dec 4))
         (n-partitions (ash 1 partition-order))
         (part-samples (ash blocksize (- partition-order)))
         (idx predictor-order))
    (declare (type fixnum method param-bits escape-code partition-order
                   n-partitions part-samples idx))
    (when (> method 1)
      (error "Unsupported FLAC residual coding method ~D" method))
    (dotimes (p n-partitions)
      (declare (type fixnum p))
      (let* ((n (if (zerop p)
                    (the fixnum (- part-samples predictor-order))
                    part-samples))
             (param (read-bits dec param-bits)))
        (declare (type fixnum n param))
        (cond
          ((= param escape-code)
           (let ((raw-bits (read-bits dec 5)))
             (declare (type fixnum raw-bits))
             (if (zerop raw-bits)
                 (dotimes (i n)
                   (declare (type fixnum i))
                   (setf (aref out idx) 0)
                   (incf idx))
                 (dotimes (i n)
                   (declare (type fixnum i))
                   (setf (aref out idx) (read-signed-bits dec raw-bits))
                   (incf idx)))))
          ((zerop param)
           (dotimes (i n)
             (declare (type fixnum i))
             (let ((q (read-unary-zeros dec)))
               (declare (type fixnum q))
               (setf (aref out idx)
                     (if (logbitp 0 q)
                         (the fixnum (- -1 (ash q -1)))
                         (ash q -1)))
               (incf idx))))
          (t
           (dotimes (i n)
             (declare (type fixnum i))
             (let* ((q (read-unary-zeros dec))
                    (r (read-bits dec param))
                    (u (logior (the fixnum (ash q param)) r)))
               (declare (type fixnum q r u))
               (setf (aref out idx)
                     (if (logbitp 0 u)
                         (the fixnum (- -1 (ash u -1)))
                         (ash u -1)))
               (incf idx)))))))))

(defun restore-fixed (out blocksize order)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (signed-byte 32) (*)) out)
           (type fixnum blocksize order))
  (case order
    (0 nil)
    (1
     (loop for i fixnum from 1 below blocksize
           do (setf (aref out i)
                    (the fixnum (+ (aref out i) (aref out (1- i)))))))
    (2
     (loop for i fixnum from 2 below blocksize
           do (setf (aref out i)
                    (the fixnum (+ (aref out i)
                                   (the fixnum (- (ash (aref out (1- i)) 1)
                                                  (aref out (- i 2)))))))))
    (3
     (loop for i fixnum from 3 below blocksize
           do (setf (aref out i)
                    (the fixnum (+ (aref out i)
                                   (the fixnum (+ (the fixnum (* 3 (aref out (1- i))))
                                                  (the fixnum (* -3 (aref out (- i 2))))
                                                  (aref out (- i 3)))))))))
    (4
     (loop for i fixnum from 4 below blocksize
           do (setf (aref out i)
                    (the fixnum (+ (aref out i)
                                   (the fixnum (+ (ash (aref out (1- i)) 2)
                                                  (the fixnum (* -6 (aref out (- i 2))))
                                                  (ash (aref out (- i 3)) 2)
                                                  (- (aref out (- i 4))))))))))
    (t (error "Invalid FLAC FIXED predictor order ~D" order))))

(defun restore-lpc (out coefs blocksize order shift)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (signed-byte 32) (*)) out coefs)
           (type fixnum blocksize order shift))
  (let ((neg-shift (- shift)))
    (declare (type fixnum neg-shift))
    (loop for i fixnum from order below blocksize
          do (let ((sum 0))
               (declare (type fixnum sum))
               (dotimes (j order)
                 (declare (type fixnum j))
                 (incf sum (the fixnum (* (aref coefs j)
                                          (aref out (the fixnum (- i j 1)))))))
               (setf (aref out i)
                     (the fixnum (+ (aref out i) (ash sum neg-shift))))))))

(defun decode-subframe (dec out blocksize bps)
  (declare (optimize (speed 3) (safety 0))
           (type flac-decoder dec)
           (type (simple-array (signed-byte 32) (*)) out)
           (type fixnum blocksize bps))
  (let ((pad (read-bits dec 1)))
    (unless (zerop pad)
      (error "Invalid FLAC subframe zero-padding bit")))
  (let* ((type-code (read-bits dec 6))
         (wasted-flag (read-bits dec 1))
         (wasted (if (zerop wasted-flag) 0 (1+ (read-unary-zeros dec))))
         (eff-bps (- bps wasted)))
    (declare (type fixnum type-code wasted-flag wasted eff-bps))
    (cond
      ;; CONSTANT
      ((= type-code 0)
       (let ((val (read-signed-bits dec eff-bps)))
         (declare (type fixnum val))
         (dotimes (i blocksize)
           (declare (type fixnum i))
           (setf (aref out i) val))))
      ;; VERBATIM
      ((= type-code 1)
       (dotimes (i blocksize)
         (declare (type fixnum i))
         (setf (aref out i) (read-signed-bits dec eff-bps))))
      ;; FIXED (order 0..4)
      ((and (>= type-code 8) (<= type-code 12))
       (let ((order (- type-code 8)))
         (declare (type fixnum order))
         (dotimes (i order)
           (declare (type fixnum i))
           (setf (aref out i) (read-signed-bits dec eff-bps)))
         (decode-residual dec out blocksize order)
         (restore-fixed out blocksize order)))
      ;; LPC (order 1..32)
      ((>= type-code 32)
       (let* ((order (1+ (- type-code 32)))
              (coefs (flac-decoder-lpc-coefs dec)))
         (declare (type fixnum order))
         (dotimes (i order)
           (declare (type fixnum i))
           (setf (aref out i) (read-signed-bits dec eff-bps)))
         (let* ((prec (1+ (read-bits dec 4)))
                (shift (read-signed-bits dec 5)))
           (declare (type fixnum prec shift))
           (when (= prec 16)
             (error "Invalid FLAC LPC precision 15"))
           (dotimes (j order)
             (declare (type fixnum j))
             (setf (aref coefs j) (read-signed-bits dec prec)))
           (decode-residual dec out blocksize order)
           (restore-lpc out coefs blocksize order shift))))
      (t
       (error "Invalid FLAC subframe type ~D" type-code)))
    ;; Restore wasted LSBs
    (when (plusp wasted)
      (dotimes (i blocksize)
        (declare (type fixnum i))
        (setf (aref out i) (ash (aref out i) wasted))))))

;;; =========================================================================
;;; Frame decoding & Stereo S16LE packing
;;; =========================================================================

(defun ensure-scratch-capacity (dec blocksize channels)
  (let ((bufs (flac-decoder-ch-bufs dec)))
    (when (or (null bufs) (< (length bufs) channels))
      (let ((old-len (if bufs (length bufs) 0))
            (new-bufs (make-array channels)))
        (dotimes (i channels)
          (setf (aref new-bufs i)
                (if (< i old-len)
                    (aref bufs i)
                    (make-array blocksize :element-type '(signed-byte 32) :initial-element 0))))
        (setf bufs new-bufs
              (flac-decoder-ch-bufs dec) new-bufs)))
    (dotimes (i channels)
      (when (or (null (aref bufs i))
                (< (length (the (simple-array (signed-byte 32) (*)) (aref bufs i))) blocksize))
        (setf (aref bufs i) (make-array blocksize :element-type '(signed-byte 32) :initial-element 0)))))
  (when (or (null (flac-decoder-pcm-buf dec))
            (< (length (flac-decoder-pcm-buf dec)) (* blocksize 4)))
    (setf (flac-decoder-pcm-buf dec)
          (make-array (* blocksize 4) :element-type '(unsigned-byte 8)))))

(defun pack-stereo-s16le (out-bytes left right blocksize bps)
  (declare (optimize (speed 3) (safety 0) (debug 0))
           (type (simple-array (unsigned-byte 8) (*)) out-bytes)
           (type (simple-array (signed-byte 32) (*)) left right)
           (type fixnum blocksize bps))
  (cond
    ((= bps 16)
     (dotimes (i blocksize)
       (declare (type fixnum i))
       (let ((l (aref left i))
             (r (aref right i))
             (off (ash i 2)))
         (declare (type fixnum l r off))
         (setf (aref out-bytes off) (logand l #xFF)
               (aref out-bytes (1+ off)) (logand (ash l -8) #xFF)
               (aref out-bytes (+ off 2)) (logand r #xFF)
               (aref out-bytes (+ off 3)) (logand (ash r -8) #xFF)))))
    ((> bps 16)
     (let ((shift (- 16 bps)))
       (declare (type fixnum shift))
       (dotimes (i blocksize)
         (declare (type fixnum i))
         (let ((l (max -32768 (min 32767 (ash (aref left i) shift))))
               (r (max -32768 (min 32767 (ash (aref right i) shift))))
               (off (ash i 2)))
           (declare (type fixnum l r off))
           (setf (aref out-bytes off) (logand l #xFF)
                 (aref out-bytes (1+ off)) (logand (ash l -8) #xFF)
                 (aref out-bytes (+ off 2)) (logand r #xFF)
                 (aref out-bytes (+ off 3)) (logand (ash r -8) #xFF))))))
    (t ; bps < 16
     (let ((shift (- 16 bps)))
       (declare (type fixnum shift))
       (dotimes (i blocksize)
         (declare (type fixnum i))
         (let ((l (ash (aref left i) shift))
               (r (ash (aref right i) shift))
               (off (ash i 2)))
           (declare (type fixnum l r off))
           (setf (aref out-bytes off) (logand l #xFF)
                 (aref out-bytes (1+ off)) (logand (ash l -8) #xFF)
                 (aref out-bytes (+ off 2)) (logand r #xFF)
                 (aref out-bytes (+ off 3)) (logand (ash r -8) #xFF))))))))

(defun decode-next-frame (dec)
  "Decode the next FLAC frame into DEC's pcm-buf. Returns blocksize or 0 on EOF."
  (declare (optimize (speed 3) (safety 0)))
  (unless (ensure-bits dec 16)
    (setf (flac-decoder-eof-p dec) t)
    (return-from decode-next-frame 0))
  (let ((sync (read-bits dec 14)))
    (unless (= sync #x3FFE)
      (error "FLAC sync lost (got #x~4,'0X at byte ~D)" sync (current-byte-offset dec))))
  (let ((reserved (read-bits dec 1))
        (var-blocksize (read-bits dec 1)))
    (declare (ignore var-blocksize))
    (unless (zerop reserved)
      (error "Invalid FLAC frame reserved bit")))
  (let* ((bs-code (read-bits dec 4))
         (sr-code (read-bits dec 4))
         (ch-assign (read-bits dec 4))
         (ss-code (read-bits dec 3))
         (reserved2 (read-bits dec 1))
         (channels (if (< ch-assign 8) (1+ ch-assign) 2))
         (bps (case ss-code
                (0 (flac-decoder-bits-per-sample dec))
                (1 8) (2 12) (4 16) (5 20) (6 24) (7 32)
                (t (error "Invalid FLAC sample size code ~D" ss-code)))))
    (declare (type fixnum bs-code sr-code ch-assign ss-code reserved2 channels bps))
    (unless (zerop reserved2)
      (error "Invalid FLAC frame header reserved2 bit"))
    ;; UTF-8 coded frame or sample number (discarded on linear decode)
    (read-utf8-uint dec)
    (let ((blocksize
            (cond ((= bs-code 1) 192)
                  ((and (>= bs-code 2) (<= bs-code 5)) (ash 576 (- bs-code 2)))
                  ((= bs-code 6) (1+ (read-bits dec 8)))
                  ((= bs-code 7) (1+ (read-bits dec 16)))
                  ((and (>= bs-code 8) (<= bs-code 15)) (ash 256 (- bs-code 8)))
                  (t (error "Invalid FLAC blocksize code ~D" bs-code)))))
      (declare (type fixnum blocksize))
      ;; Optional header sample rate bytes
      (case sr-code
        (12 (read-bits dec 8))
        (13 (read-bits dec 16))
        (14 (read-bits dec 16))
        (15 (error "Invalid FLAC sample rate code 15")))
      ;; Frame header CRC-8
      (read-bits dec 8)
      (ensure-scratch-capacity dec blocksize channels)
      (let ((bufs (flac-decoder-ch-bufs dec)))
        (dotimes (ch channels)
          (declare (type fixnum ch))
          (let ((sub-bps (cond
                           ((and (= ch-assign 8) (= ch 1)) (1+ bps)) ; left-side: ch1 is side
                           ((and (= ch-assign 9) (= ch 0)) (1+ bps)) ; right-side: ch0 is side
                           ((and (= ch-assign 10) (= ch 1)) (1+ bps)) ; mid-side: ch1 is side
                           (t bps))))
            (decode-subframe dec (aref bufs ch) blocksize sub-bps)))
        ;; Stereo channel decorrelation
        (let ((c0 (aref bufs 0))
              (c1 (if (> channels 1) (aref bufs 1) (aref bufs 0))))
          (declare (type (simple-array (signed-byte 32) (*)) c0 c1))
          (case ch-assign
            (8 ; left-side: right = left - side
             (dotimes (i blocksize)
               (declare (type fixnum i))
               (setf (aref c1 i) (the fixnum (- (aref c0 i) (aref c1 i))))))
            (9 ; right-side: left = side + right
             (dotimes (i blocksize)
               (declare (type fixnum i))
               (setf (aref c0 i) (the fixnum (+ (aref c0 i) (aref c1 i))))))
            (10 ; mid-side
             (dotimes (i blocksize)
               (declare (type fixnum i))
               (let* ((mid (aref c0 i))
                      (side (aref c1 i))
                      (m2 (logior (ash mid 1) (logand side 1))))
                 (declare (type fixnum mid side m2))
                 (setf (aref c0 i) (ash (the fixnum (+ m2 side)) -1)
                       (aref c1 i) (ash (the fixnum (- m2 side)) -1))))))
          ;; Frame footer: byte align + 16-bit CRC
          (align-byte dec)
          (read-bits dec 16)
          ;; Pack into interleaved stereo S16LE bytes
          (pack-stereo-s16le (flac-decoder-pcm-buf dec) c0 c1 blocksize bps)
          (setf (flac-decoder-pcm-pos dec) 0
                (flac-decoder-pcm-end dec) (ash blocksize 2))
          blocksize)))))

;;; =========================================================================
;;; Public API & Seeking
;;; =========================================================================

(defvar *flac-pool-lock* (mezzano.supervisor:make-mutex "FLAC scratch pool"))
(defvar *flac-pool* nil)
(defparameter *empty-u8-buf* (make-array 0 :element-type '(unsigned-byte 8)))
(defparameter *empty-s32-buf* (make-array 0 :element-type '(signed-byte 32)))

(defun acquire-flac-buffers ()
  (let ((entry (mezzano.supervisor:with-mutex (*flac-pool-lock*)
                 (let ((e *flac-pool*))
                   (setf *flac-pool* nil)
                   e))))
    (if entry
        (destructuring-bind (buf pcm-buf lpc-coefs ch-bufs) entry
          (fill lpc-coefs 0)
          (values buf pcm-buf lpc-coefs ch-bufs))
        (values (make-array +buf-size+ :element-type '(unsigned-byte 8))
                (make-array 16384 :element-type '(unsigned-byte 8))
                (make-array 32 :element-type '(signed-byte 32) :initial-element 0)
                nil))))

(defun release-flac-buffers (dec)
  (when dec
    (let ((buf (flac-decoder-buf dec))
          (pcm-buf (flac-decoder-pcm-buf dec))
          (lpc-coefs (flac-decoder-lpc-coefs dec))
          (ch-bufs (flac-decoder-ch-bufs dec)))
      (when (and buf pcm-buf lpc-coefs
                 (plusp (length buf))
                 (plusp (length pcm-buf))
                 (plusp (length lpc-coefs)))
        ;; Detach before pooling so a closed decoder can never alias live pooled arrays.
        (setf (flac-decoder-buf dec) *empty-u8-buf*
              (flac-decoder-pcm-buf dec) *empty-u8-buf*
              (flac-decoder-lpc-coefs dec) *empty-s32-buf*
              (flac-decoder-ch-bufs dec) nil)
        (mezzano.supervisor:with-mutex (*flac-pool-lock*)
          (unless *flac-pool*
            (setf *flac-pool* (list buf pcm-buf lpc-coefs ch-bufs))))))))

(defun open-flac (path)
  (let* ((stream (open path :direction :input :element-type '(unsigned-byte 8)))
         (ok nil)
         (dec nil))
    (unwind-protect
         (multiple-value-bind (buf pcm-buf lpc-coefs ch-bufs) (acquire-flac-buffers)
           (setf dec (%make-flac-decoder :stream stream
                                         :file-size (file-length stream)
                                         :buf buf
                                         :pcm-buf pcm-buf
                                         :lpc-coefs lpc-coefs
                                         :ch-bufs ch-bufs))
           (parse-metadata dec)
           (setf ok t)
           dec)
      (unless ok
        (ignore-errors (close stream))
        (when dec
          (setf (flac-decoder-stream dec) nil)
          (release-flac-buffers dec))))))

(defun close-flac (dec)
  (when dec
    (when (flac-decoder-stream dec)
      (ignore-errors (close (flac-decoder-stream dec)))
      (setf (flac-decoder-stream dec) nil))
    (release-flac-buffers dec)))

(defun flac-sample-rate (dec) (flac-decoder-sample-rate dec))
(defun flac-channels (dec) (flac-decoder-channels dec))
(defun flac-bits-per-sample (dec) (flac-decoder-bits-per-sample dec))
(defun flac-total-samples (dec) (flac-decoder-total-samples dec))
(defun flac-position (dec) (flac-decoder-sample-pos dec))
(defun flac-eof-p (dec) (flac-decoder-eof-p dec))

(defun flac-decode-s16le (dec dst start count)
  "Fill up to COUNT bytes (multiple of 4) of interleaved stereo S16LE into DST
starting at START. Returns number of bytes written (0 at EOF)."
  (declare (type flac-decoder dec)
           (type (simple-array (unsigned-byte 8) (*)) dst)
           (type fixnum start count))
  (let ((written 0)
        (limit (logand count -4)))
    (declare (type fixnum written limit))
    (loop while (< written limit) do
      (when (>= (flac-decoder-pcm-pos dec) (flac-decoder-pcm-end dec))
        (when (or (flac-decoder-eof-p dec)
                  (zerop (decode-next-frame dec)))
          (return)))
      (let* ((avail (- (flac-decoder-pcm-end dec) (flac-decoder-pcm-pos dec)))
             (take (min avail (- limit written))))
        (declare (type fixnum avail take))
        (replace dst (flac-decoder-pcm-buf dec)
                 :start1 (+ start written)
                 :end1 (+ start written take)
                 :start2 (flac-decoder-pcm-pos dec)
                 :end2 (+ (flac-decoder-pcm-pos dec) take))
        (incf (flac-decoder-pcm-pos dec) take)
        (incf written take)
        (incf (flac-decoder-sample-pos dec) (ash take -2))))
    written))

(defparameter *flac-crc8-table*
  (let ((tbl (make-array 256 :element-type '(unsigned-byte 8))))
    (dotimes (i 256 tbl)
      (let ((crc i))
        (dotimes (b 8)
          (setf crc (if (logbitp 7 crc)
                        (logand (logxor (ash crc 1) #x07) #xFF)
                        (logand (ash crc 1) #xFF))))
        (setf (aref tbl i) crc))))
  "RFC 9639 FLAC frame header CRC-8 lookup table (polynomial 0x07).")

(defun flac-crc8 (bytes start end)
  (declare (optimize (speed 3) (safety 0))
           (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type fixnum start end))
  (let ((tbl *flac-crc8-table*)
        (crc 0))
    (declare (type (simple-array (unsigned-byte 8) (256)) tbl)
             (type (unsigned-byte 8) crc))
    (loop for i fixnum from start below end do
      (setf crc (aref tbl (logxor crc (aref bytes i)))))
    crc))

(defun probe-frame-header-at (dec offset)
  "Check if a valid FLAC frame header (verified by CRC-8 & STREAMINFO) starts at OFFSET.
Returns (values sample-number blocksize) or NIL."
  (handler-case
      (let ((stream (flac-decoder-stream dec))
            (hdr (make-array 16 :element-type '(unsigned-byte 8))))
        (file-position stream offset)
        (let ((got (read-sequence hdr stream)))
          (when (< got 6)
            (return-from probe-frame-header-at nil))
          (let* ((b0 (aref hdr 0))
                 (b1 (aref hdr 1))
                 (b2 (aref hdr 2))
                 (b3 (aref hdr 3))
                 (var (logand b1 1))
                 (bs-code (ash b2 -4))
                 (sr-code (logand b2 #x0F))
                 (ch-assign (ash b3 -4))
                 (ss-code (logand (ash b3 -1) #x07))
                 (res2 (logand b3 1)))
            (unless (and (= b0 #xFF)
                         (= (logand b1 #xFE) #xF8)
                         (/= bs-code 0)
                         (/= sr-code 15)
                         (/= ss-code 3)
                         (<= ch-assign 10)
                         (zerop res2))
              (return-from probe-frame-header-at nil))
            ;; Match channel count against STREAMINFO
            (let ((frame-ch (if (< ch-assign 8) (1+ ch-assign) 2)))
              (unless (= frame-ch (flac-decoder-channels dec))
                (return-from probe-frame-header-at nil)))
            ;; Parse UTF-8 coded frame/sample number from hdr[4..]
            (let* ((pos 4)
                   (first (aref hdr pos))
                   (extra 0)
                   (num 0))
              (incf pos)
              (cond ((< first #x80) (setf num first extra 0))
                    ((= (logand first #xE0) #xC0) (setf num (logand first #x1F) extra 1))
                    ((= (logand first #xF0) #xE0) (setf num (logand first #x0F) extra 2))
                    ((= (logand first #xF8) #xF0) (setf num (logand first #x07) extra 3))
                    ((= (logand first #xFC) #xF8) (setf num (logand first #x03) extra 4))
                    ((= (logand first #xFE) #xFC) (setf num (logand first #x01) extra 5))
                    ((= first #xFE) (setf num 0 extra 6))
                    (t (return-from probe-frame-header-at nil)))
              (when (> (+ pos extra 1) got)
                (return-from probe-frame-header-at nil))
              (dotimes (i extra)
                (let ((c (aref hdr pos)))
                  (unless (= (logand c #xC0) #x80)
                    (return-from probe-frame-header-at nil))
                  (setf num (logior (ash num 6) (logand c #x3F)))
                  (incf pos)))
              ;; Blocksize
              (let ((bs (cond ((= bs-code 1) 192)
                              ((and (>= bs-code 2) (<= bs-code 5)) (ash 576 (- bs-code 2)))
                              ((= bs-code 6)
                               (when (>= pos got) (return-from probe-frame-header-at nil))
                               (prog1 (1+ (aref hdr pos)) (incf pos)))
                              ((= bs-code 7)
                               (when (> (+ pos 2) got) (return-from probe-frame-header-at nil))
                               (prog1 (1+ (logior (ash (aref hdr pos) 8) (aref hdr (1+ pos))))
                                 (incf pos 2)))
                              ((and (>= bs-code 8) (<= bs-code 15)) (ash 256 (- bs-code 8)))
                              (t 0))))
                (when (<= bs 0)
                  (return-from probe-frame-header-at nil))
                ;; Optional uncommon sample rate bytes & STREAMINFO check
                (let ((sr (case sr-code
                            (0 (flac-decoder-sample-rate dec))
                            (1 88200) (2 176400) (3 192000) (4 8000)
                            (5 16000) (6 22050) (7 24000) (8 32000)
                            (9 44100) (10 48000) (11 96000)
                            (12 (when (>= pos got) (return-from probe-frame-header-at nil))
                                (prog1 (* 1000 (aref hdr pos)) (incf pos)))
                            (13 (when (> (+ pos 2) got) (return-from probe-frame-header-at nil))
                                (prog1 (logior (ash (aref hdr pos) 8) (aref hdr (1+ pos)))
                                  (incf pos 2)))
                            (14 (when (> (+ pos 2) got) (return-from probe-frame-header-at nil))
                                (prog1 (* 10 (logior (ash (aref hdr pos) 8) (aref hdr (1+ pos))))
                                  (incf pos 2)))
                            (t 0))))
                  (unless (= sr (flac-decoder-sample-rate dec))
                    (return-from probe-frame-header-at nil)))
                ;; Verify FLAC frame header CRC-8 byte!
                (when (>= pos got)
                  (return-from probe-frame-header-at nil))
                (unless (= (flac-crc8 hdr 0 pos) (aref hdr pos))
                  (return-from probe-frame-header-at nil))
                (let ((sample (if (zerop var)
                                  (* num (max 1 (if (plusp (flac-decoder-min-blocksize dec))
                                                    (flac-decoder-min-blocksize dec)
                                                    bs)))
                                  num)))
                  (values sample bs)))))))
    (error () nil)))

(defun find-sync-from (dec start-offset)
  "Scan forward from START-OFFSET for a CRC-8 verified FLAC frame header."
  (let ((stream (flac-decoder-stream dec))
        (limit (min (flac-decoder-file-size dec) (+ start-offset (* 256 1024))))
        (chunk (make-array 4096 :element-type '(unsigned-byte 8)))
        (off start-offset))
    (loop while (< off limit) do
      (file-position stream off)
      (let ((got (read-sequence chunk stream)))
        (when (< got 4) (return nil))
        (loop for i below (- got 2)
              when (and (= (aref chunk i) #xFF)
                        (= (logand (aref chunk (1+ i)) #xFE) #xF8))
              do (let ((cand (+ off i)))
                   (multiple-value-bind (sample bs) (probe-frame-header-at dec cand)
                     (when sample
                       (return-from find-sync-from (values cand sample bs))))))
        (incf off (max 1 (- got 2)))))))

(defun flac-seek-sample (dec target-sample)
  "Seek DEC to TARGET-SAMPLE (frame-exact via SEEKTABLE or verified binary/proportional scan)."
  (let* ((total (flac-decoder-total-samples dec))
         (target (max 0 (if (plusp total) (min target-sample total) target-sample)))
         (audio-start (flac-decoder-audio-start dec))
         (seektable (flac-decoder-seektable dec))
         (best-sample 0)
         (best-offset audio-start))
    ;; 1. Use SEEKTABLE if available to jump right before TARGET.
    (when (plusp (length seektable))
      (loop for pt across seektable
            for s = (svref pt 0)
            for off = (svref pt 1)
            when (<= s target)
            do (setf best-sample s
                     best-offset (+ audio-start off))
            else do (return)))
    ;; 2. If no seektable (or far away), bracket with CRC-8 verified sync frames.
    (when (and (zerop (length seektable))
               (plusp total)
               (> target (* 8 (flac-decoder-max-blocksize dec))))
      (let* ((file-end (flac-decoder-file-size dec))
             (audio-bytes (max 1 (- file-end audio-start)))
             (lo-off audio-start)
             (hi-off file-end)
             (guess (+ audio-start
                       (max 0 (- (truncate (* target audio-bytes) total) 16384)))))
        (dotimes (iter 6)
          (multiple-value-bind (off sample bs) (find-sync-from dec (max audio-start guess))
            (declare (ignore bs))
            (cond ((null off) (return))
                  ((<= sample target)
                   (when (>= sample best-sample)
                     (setf best-sample sample
                           best-offset off))
                   (setf lo-off off)
                   (when (< (- target sample) (* 16 (flac-decoder-max-blocksize dec)))
                     (return))
                   (setf guess (ash (+ lo-off hi-off) -1)))
                  (t
                   (setf hi-off (min hi-off off))
                   (when (<= hi-off lo-off) (return))
                   (setf guess (max audio-start (ash (+ lo-off hi-off) -1)))))))))
    (seek-file-pos dec best-offset)
    (setf (flac-decoder-pcm-pos dec) 0
          (flac-decoder-pcm-end dec) 0
          (flac-decoder-eof-p dec) nil
          (flac-decoder-sample-pos dec) best-sample)
    ;; Decode frames forward until reaching TARGET.
    (loop while (and (< (flac-decoder-sample-pos dec) target)
                     (not (flac-decoder-eof-p dec)))
          do (let ((bs (decode-next-frame dec)))
               (when (zerop bs) (return))
               (let ((end-sample (+ (flac-decoder-sample-pos dec) bs)))
                 (if (<= end-sample target)
                     (setf (flac-decoder-pcm-pos dec) (flac-decoder-pcm-end dec)
                           (flac-decoder-sample-pos dec) end-sample)
                     (let ((skip (- target (flac-decoder-sample-pos dec))))
                       (setf (flac-decoder-pcm-pos dec) (ash skip 2)
                             (flac-decoder-sample-pos dec) target)
                       (return))))))
    (flac-decoder-sample-pos dec)))

;;; =========================================================================
;;; Harmony / cl-mixed source integration
;;; =========================================================================

#+mezzano
(in-package #:mezzano.music)

#+mezzano
(export 'flac-source "MEZZANO.MUSIC")

#+mezzano
(defclass flac-source (mixed:source)
  ((decoder :initform nil :accessor flac-source-decoder)
   (frames :reader mixed:frame-count)
   (exhausted :initform nil :accessor exhausted)))

#+mezzano
(defmethod initialize-instance :after ((source flac-source) &key file)
  (let* ((pack (mixed:pack source))
         (dec (mezzano.music.flac:open-flac file)))
    (setf (mixed:samplerate pack) (mezzano.music.flac:flac-sample-rate dec)
          (mixed:channels pack) 2
          (mixed:encoding pack) :int16
          (slot-value source 'frames) (mezzano.music.flac:flac-total-samples dec)
          (flac-source-decoder source) dec)))

#+mezzano
(defmethod mixed:free ((source flac-source))
  (cffi-sys::with-reactor
    (let ((dec (flac-source-decoder source)))
      (when dec
        (mezzano.music.flac:close-flac dec)
        (setf (flac-source-decoder source) nil)))))

#+mezzano
(defmethod mixed:seek-to-frame ((source flac-source) frame)
  (cffi-sys::with-reactor
    (let ((dec (flac-source-decoder source)))
      (when dec
        (let ((actual (mezzano.music.flac:flac-seek-sample dec (max 0 (round frame)))))
          (mixed:clear (mixed:pack source))
          (setf (exhausted source) nil
                (mixed:done-p source) nil
                (mixed:frame-position source) actual))))))

#+mezzano
(defmethod mixed:mix ((source flac-source))
  (cffi-sys::with-reactor
    (let ((pack (mixed:pack source))
          (dec (flac-source-decoder source)))
      (cond ((or (null dec) (exhausted source))
             (when (zerop (mixed:available-read pack))
               (setf (mixed:done-p source) t)))
            (t
             (multiple-value-bind (start size) (mixed:request-write pack #xffffffff)
               (when (plusp size)
                 (let* ((ptr (mixed:data-ptr (mixed:data pack) start))
                        (base (cffi:pointer-address ptr))
                        (written
                          (mezzano.music.flac:flac-decode-s16le
                           dec
                           (wasm2cl:wasm-context-memory (cffi-sys::reactor))
                           base
                           size)))
                   (cond ((zerop written)
                          (mixed:finish-write pack 0)
                          (setf (exhausted source) t))
                         (t
                          (mixed:finish-write pack written)
                          (incf (mixed:frame-position source) (ash written -2))))))))))))

#+mezzano
(defmethod harmony:make-source-for-path-type (file (type (eql :flac)) &rest args)
  (apply #'make-instance 'flac-source :file file args))

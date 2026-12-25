;;; base58.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Pure-Lisp + AVX-512 Base58 encoder and decoder backed by mutable 64-bit limb
;;; arithmetic (mpn.cl), divide-and-conquer split at precomputed powers of 58
;;; with trailing zero limbs stripped, and vectorized 8x10-digit leaf
;;; conversion.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +base58-chars-per-limb+ 10)
(defconstant +base58-leaf-digits+ 160)
(defconstant +base58-leaf-rems+ (1+ (ceiling +base58-leaf-digits+ 10)))

(defun %base58-mul-scratch-limbs (n)
  (declare (type limb-index n)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((< n +toom3-mul-threshold+) (+ (* 8 n) 256))
        #+(and avx512ifma avx512vbmi avx512dq)
        ((and +has-avx512ifma+ +has-avx512dq+
              (eq +best-implementation+ :avx512))
         (min (+ (* 16 n) 512) (+ (* 2 n) 8192)))
        (t (+ (* 16 n) 512))))

(defun %base58-div-scratch-limbs (n)
  (declare (type limb-index n)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (< n +toom3-mul-threshold+)
      (+ (* 8 n) 256)
      (min (+ (* 16 n) 512) (+ (* 6 n) 8192))))
(defconstant +base58-5p5+ (expt 58 5))
(defconstant +base58-big-base+ (expt 58 10))
(defconstant +base58-big-base-cnt+ (- 64 (integer-length +base58-big-base+)))
(defconstant +base58-big-base-norm+
  (ash +base58-big-base+ +base58-big-base-cnt+))
(defconstant +base58-big-base-inv+
  (- (floor (1- (ash 1 128)) +base58-big-base-norm+) (ash 1 64)))
(defconstant +base58-inv-5p5+ (floor (ash 1 80) +base58-5p5+))
(defconstant +base58-inv-58+ (ceiling (ash 1 37) 58))

(sb-ext:define-load-time-global +base58-small-powers+
    (let ((v (make-array 11 :element-type 'limb)))
      (dotimes (k 11 v)
        (setf (aref v k) (expt 58 k)))))

(declaim (type limb-array +base58-small-powers+))


;;; AVX-512 constants for Base58 leaf conversion & input mapping

#+avx512vbmi
(progn
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (sb-ext:define-load-time-global +b58-enc-rev-idx+
      (bytes->u8.64 (lambda (i)
                      (declare (type (integer 0 63) i))
                      (multiple-value-bind (g k) (floor i 8)
                        (+ (* 8 (- 7 g)) k)))))

    (sb-ext:define-load-time-global +b58-lookup+
      (bytes->u8.64 (lambda (i)
                      (if (< i 58) (aref +base58-alphabet-bytes+ i) 0))))

    (sb-ext:define-load-time-global +b58-decode-lo+
      (bytes->u8.64 (lambda (i)
                      (or (position i +base58-alphabet-bytes+) 255))))

    (sb-ext:define-load-time-global +b58-decode-hi+
      (bytes->u8.64 (lambda (i)
                      (or (position (+ i 64) +base58-alphabet-bytes+) 255))))

    ;; Encode: pack 8 hi5[0..4] (lanes 0..7 bytes 0..4) + 8 lo5[0..4]
    ;; (second source, bytes 64..127) into linear 80 bytes (64 + 16).
    (sb-ext:define-load-time-global +b58-enc-pack0+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g k) (floor i 10)
                        (if (< k 5)
                            (+ (* 8 g) (- 4 k))
                            (+ 64 (* 8 g) (- 9 k)))))))

    (sb-ext:define-load-time-global +b58-enc-pack1+
      (bytes->u8.64 (lambda (i)
                      (if (< i 16)
                          (multiple-value-bind (g k) (floor (+ i 64) 10)
                            (if (< k 5)
                                (+ (* 8 g) (- 4 k))
                                (+ 64 (* 8 g) (- 9 k))))
                          0))))

    ;; Decode: gather 8 groups of 10 digits (bytes 0..79 of v0,v1) into
    ;; hi d0..d3, hi d4, lo d0..d3, lo d4. Index 127 reads a zero byte from v1.
    (sb-ext:define-load-time-global +b58-dec-hi0123+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g k) (floor i 8)
                        (if (< k 4) (+ (* 10 g) k) 127)))))

    (sb-ext:define-load-time-global +b58-dec-hi4+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g k) (floor i 8)
                        (if (zerop k) (+ (* 10 g) 4) 127)))))

    (sb-ext:define-load-time-global +b58-dec-lo0123+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g k) (floor i 8)
                        (if (< k 4) (+ (* 10 g) 5 k) 127)))))

    (sb-ext:define-load-time-global +b58-dec-lo4+
      (bytes->u8.64 (lambda (i)
                      (multiple-value-bind (g k) (floor i 8)
                        (if (zerop k) (+ (* 10 g) 9) 127)))))

    (sb-ext:define-load-time-global +b58-dec-mul-bytes+
      (avx512bw:s8.64!
       (bytes->u8.64 (lambda (i)
                       (aref #(58 1 58 1 0 0 0 0) (mod i 8))))))

    (sb-ext:define-load-time-global +b58-dec-mul-words+
      (avx512bw:s16.32!
       (bytes->u8.64 (lambda (i)
                       (let ((r (mod i 8)))
                         (case r
                           (0 (logand 3364 #xff))
                           (1 (ash 3364 -8))
                           (2 1)
                           (t 0))))))))

  (declaim (type avx512bw:u8.64 +b58-enc-rev-idx+ +b58-lookup+
                 +b58-decode-lo+ +b58-decode-hi+
                 +b58-enc-pack0+ +b58-enc-pack1+
                 +b58-dec-hi0123+ +b58-dec-hi4+
                 +b58-dec-lo0123+ +b58-dec-lo4+)
           (type avx512bw:s8.64 +b58-dec-mul-bytes+)
           (type avx512bw:s16.32 +b58-dec-mul-words+)))


;;; Power table (trailing zero limbs stripped; normalized & preinverted)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (pow58-entry (:copier nil))
    (digits 0 :type limb-index :read-only t)
    (shift 0 :type limb-index :read-only t)
    (nlimbs 0 :type limb-index :read-only t)
    (cnt 0 :type (integer 0 63) :read-only t)
    (dinv 0 :type limb :read-only t)
    (limbs (make-array 0 :element-type 'limb) :type limb-array :read-only t)
    (norm (make-array 0 :element-type 'limb) :type limb-array :read-only t)
    (mu-inv nil :type (or null limb-array))
    (dp-ntt nil :type (or null ntt-precomp))
    (ip-ntt nil :type (or null ntt-precomp))
    (limbs-ntt nil :type (or null ntt-precomp))))

(defun %pow58-ensure-mu-inv (entry scratch soff)
  "Return cached Barrett/Newton inverse for ENTRY if ENTRY is large enough for
mpn-preinv-mu-div-qr, computing and caching it (plus AVX-512 NTTs) on first
use."
  (declare (type pow58-entry entry)
           (type limb-array scratch)
           (type limb-index soff))
  (let ((bn (pow58-entry-nlimbs entry)))
    (declare (type limb-index bn))
    (when (>= bn +mu-div-qr-threshold+)
      (let ((inv (or (pow58-entry-mu-inv entry)
                     (let ((computed (mpn-compute-mu-inverse
                                      (pow58-entry-norm entry) 0 bn
                                      bn scratch soff)))
                       (setf (pow58-entry-mu-inv entry) computed)
                       computed))))
        #+(and avx512ifma avx512vbmi avx512dq)
        (when (and +has-avx512ifma+ +has-avx512dq+
                   (eq +best-implementation+ :avx512)
                   (>= bn +ntt-mul-threshold+))
          (unless (pow58-entry-dp-ntt entry)
            (let ((k-dp (ash 1 (integer-length (1- (* 2 (1+ bn)))))))
              (declare (type limb-index k-dp))
              (setf (pow58-entry-dp-ntt entry)
                    (mpn-ntt-precompute (pow58-entry-norm entry) 0 bn k-dp))))
          (unless (pow58-entry-ip-ntt entry)
            (let ((k-ip (ash 1 (integer-length (1- (* 4 bn))))))
              (declare (type limb-index k-ip))
              (setf (pow58-entry-ip-ntt entry)
                    (mpn-ntt-precompute inv 0 bn k-ip)))))
        inv))))

#+(and avx512ifma avx512vbmi avx512dq)
(defun %pow58-ensure-limbs-ntt (entry)
  "Return cached forward NTT of POW58-ENTRY-LIMBS for decode if above
threshold."
  (declare (type pow58-entry entry))
  (or (pow58-entry-limbs-ntt entry)
      (let ((bn (pow58-entry-nlimbs entry)))
        (declare (type limb-index bn))
        (when (and +has-avx512ifma+ +has-avx512dq+
                   (eq +best-implementation+ :avx512)
                   (>= bn +ntt-mul-threshold+))
          (let* ((max-prod (+ (* 2 bn) (pow58-entry-shift entry)))
                 (k-limbs (ash 1 (integer-length (1- (* 2 max-prod)))))
                 (pre (mpn-ntt-precompute (pow58-entry-limbs entry) 0 bn
                                          k-limbs)))
            (declare (type limb-index max-prod k-limbs))
            (setf (pow58-entry-limbs-ntt entry) pre)
            pre)))))

(defun %make-pow58-from-limbs (digits shift raw raw-len)
  "Strip trailing zero limbs and normalize RAW[0..RAW-LEN) * B^SHIFT for
58^DIGITS."
  (declare (type limb-index digits shift raw-len) (type limb-array raw)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((eff-len (mpn-normalize raw 0 raw-len))
         (z (loop for k of-type fixnum from 0 below eff-len
                  while (zerop (aref raw k))
                  count t))
         (new-shift (+ shift z))
         (n (- eff-len z))
         (limbs (make-array n :element-type 'limb))
         (norm (make-array n :element-type 'limb))
         (cnt (%clz64 (aref raw (+ z (1- n))))))
    (declare (type limb-index eff-len z new-shift n) (type (integer 0 63) cnt))
    (mpn-copy limbs 0 raw z n)
    (mpn-lshift norm 0 limbs 0 n cnt)
    (let ((dinv (if (= n 1)
                    (mpn-invert-limb (aref norm 0))
                    (mpn-invert-pi1 (aref norm (1- n))
                                    (aref norm (- n 2))))))
      (make-pow58-entry :digits digits
                        :shift new-shift
                        :nlimbs n
                        :cnt cnt
                        :dinv dinv
                        :limbs limbs
                        :norm norm))))

(defun %initial-pow58 ()
  "Compute power entry for 58^+BASE58-LEAF-DIGITS+ (= 58^160)."
  (let ((acc (make-array 18 :element-type 'limb :initial-element 0))
        (n 1))
    (declare (type limb-index n))
    (setf (aref acc 0) +base58-big-base+)
    ;; 58^160 = (58^10)^16 -> 15 multiplications by 58^10
    (dotimes (step 15)
      (let ((c (mpn-mul-1 acc 0 acc 0 n +base58-big-base+)))
        (declare (type limb c))
        (when (plusp c)
          (setf (aref acc n) c)
          (incf n))))
    (%make-pow58-from-limbs +base58-leaf-digits+ 0 acc n)))

(defun %square-pow58-entry (entry)
  (declare (type pow58-entry entry))
  (let* ((n (pow58-entry-nlimbs entry))
         (sq (make-array (* 2 n) :element-type 'limb :initial-element 0))
         (scratch (make-array (+ (* 16 n) 512) :element-type 'limb
                                                :initial-element 0)))
    (mpn-sqr sq 0 (pow58-entry-limbs entry) 0 n scratch 0)
    (%make-pow58-from-limbs (* 2 (pow58-entry-digits entry))
                            (* 2 (pow58-entry-shift entry))
                            sq (* 2 n))))

(sb-ext:define-load-time-global *base58-powtab*
    (vector (%initial-pow58)))

(declaim (type simple-vector *base58-powtab*))

(defun %ensure-powtab (ndigits)
  "Return a POW58-ENTRY vector covering powers strictly below NDIGITS (and any
parent split needed down to +BASE58-LEAF-DIGITS+)."
  (declare (type limb-index ndigits))
  #+(and avx512ifma avx512vbmi avx512dq)
  (let ((*ntt-buf1* +empty-limb-array+)
        (*ntt-buf2* +empty-limb-array+)
        (*ntt-buf3* +empty-limb-array+))
    (declare (ignorable *ntt-buf1* *ntt-buf2* *ntt-buf3*))
    (loop for tab of-type simple-vector = *base58-powtab*
          for len of-type limb-index = (length tab)
          for last of-type pow58-entry = (svref tab (1- len))
          while (< (* 2 (pow58-entry-digits last)) ndigits)
          do (let* ((next (%square-pow58-entry last))
                    (new-tab (make-array (1+ len))))
               (replace new-tab tab)
               (setf (svref new-tab len) next)
               ;; Benign race if two threads extend concurrently; both build
               ;; identical immutable tables.
               (sb-ext:compare-and-swap *base58-powtab* tab new-tab))
          finally (return tab)))
  #-(and avx512ifma avx512vbmi avx512dq)
  (loop for tab of-type simple-vector = *base58-powtab*
        for len of-type limb-index = (length tab)
        for last of-type pow58-entry = (svref tab (1- len))
        while (< (* 2 (pow58-entry-digits last)) ndigits)
        do (let* ((next (%square-pow58-entry last))
                  (new-tab (make-array (1+ len))))
             (replace new-tab tab)
             (setf (svref new-tab len) next)
             ;; Benign race if two threads extend concurrently; both build
             ;; identical immutable tables.
             (sb-ext:compare-and-swap *base58-powtab* tab new-tab))
        finally (return tab)))


;;; Encode: MPN -> Base58 ASCII

(defun %emit-group-scalar (group out end &optional (fixed-p t))
  "Write 10 (or minimal if not FIXED-P) base58 digits of GROUP < 58^10 ending
at END in OUT.  Returns first written index."
  (declare (type limb group)
           (type u8-array out)
           (type limb-index end))
  (let ((pos end)
        (g (the (unsigned-byte 62) group))
        (alphabet +base58-alphabet-bytes+))
    (declare (type limb-index pos) (type (unsigned-byte 62) g)
             (type u8-array alphabet))
    (cond
      (fixed-p
       (dotimes (k 10 pos)
         (decf pos)
         (multiple-value-bind (q r) (floor g 58)
           (setf g q
                 (aref out pos) (aref alphabet r)))))
      (t
       (loop while (plusp g)
             do (decf pos)
                (multiple-value-bind (q r) (floor g 58)
                  (setf g q
                        (aref out pos) (aref alphabet r))))
       pos))))

#+(and avx512vbmi avx512dq avx512ifma)
;; A macro, since an out of line copy of a function would box its value.
(defmacro %b58-digits5 (x vm1 v58)
  "Return the five Base58 digits of each of the eight numbers in X, a byte for
each digit.  VM1 and V58 hold the inverse of 58 and 58 itself in every lane."
  `(let* ((q0 (avx512bw:u64.8-shiftr (avx512dq:u64.8-mullo ,x ,vm1) 37))
          (d0 (avx512bw:u64.8- ,x (avx512dq:u64.8-mullo q0 ,v58)))
          (q1 (avx512bw:u64.8-shiftr (avx512dq:u64.8-mullo q0 ,vm1) 37))
          (d1 (avx512bw:u64.8- q0 (avx512dq:u64.8-mullo q1 ,v58)))
          (q2 (avx512bw:u64.8-shiftr (avx512dq:u64.8-mullo q1 ,vm1) 37))
          (d2 (avx512bw:u64.8- q1 (avx512dq:u64.8-mullo q2 ,v58)))
          (q3 (avx512bw:u64.8-shiftr (avx512dq:u64.8-mullo q2 ,vm1) 37))
          (d3 (avx512bw:u64.8- q2 (avx512dq:u64.8-mullo q3 ,v58))))
     (avx512bw:u64.8-or
      (avx512bw:u64.8-or d0 (avx512bw:u64.8-shiftl d1 8))
      (avx512bw:u64.8-or
       (avx512bw:u64.8-shiftl d2 16)
       (avx512bw:u64.8-or (avx512bw:u64.8-shiftl d3 24)
                          (avx512bw:u64.8-shiftl q3 32))))))

#+(and avx512vbmi avx512dq avx512ifma)
(declaim (inline %emit-8-groups-simd))

#+(and avx512vbmi avx512dq avx512ifma)
(defun %emit-8-groups-simd (rems rstart out out-pos)
  "Convert 8 remainders REMS[RSTART..+8) (REMS[RSTART] least-significant) into
80 Base58 ASCII bytes at OUT[OUT-POS..+80)."
  (declare (type limb-array rems)
           (type limb-index rstart out-pos)
           (type u8-array out))
  ;; Raw SIMD vector loads/stores on pinned output array.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((rev-idx +b58-enc-rev-idx+)
         (raw (avx512bw:u64.8-aref rems rstart))
         (r (avx512bw:u64.8!
             (avx512vbmi:u8.64-permute rev-idx
                                       (avx512bw:u8.64! raw))))
         (v5p5 (avx512bw:u64.8 +base58-5p5+))
         (vinv5p5 (avx512bw:u64.8 +base58-inv-5p5+))
         (p (avx512ifma:u64.8-madd52hi (avx512bw:u64.8 0)
                                       (avx512bw:u64.8-shiftr r 8)
                                       vinv5p5))
         (hi (avx512bw:u64.8-shiftr p 20))
         (lo (avx512bw:u64.8- r (avx512dq:u64.8-mullo hi v5p5)))
         (over (avx512bw:u64.8-mask>= lo v5p5))
         (hi (avx512bw:u64.8-masked+ over hi hi (avx512bw:u64.8 1)))
         (lo (avx512bw:u64.8-masked- over lo lo v5p5))
         (vm1 (avx512bw:u64.8 +base58-inv-58+))
         (v58 (avx512bw:u64.8 58))
         (look +b58-lookup+)
         (pack0 +b58-enc-pack0+)
         (pack1 +b58-enc-pack1+))
    (let ((wh (avx512bw:u8.64! (%b58-digits5 hi vm1 v58)))
          (wl (avx512bw:u8.64! (%b58-digits5 lo vm1 v58))))
      (setf (avx512bw:u8.64-aref out out-pos)
            (avx512vbmi:u8.64-permute (avx512vbmi:u8.64-permi2 pack0 wh wl)
                                      look)
            (avx512bw:u8.64-aref-masked (low-bits-mask 16) out (+ out-pos 64))
            (avx512vbmi:u8.64-permute (avx512vbmi:u8.64-permi2 pack1 wh wl)
                                      look))
      nil)))

(declaim (inline %divrem-1-base58))
(defun %divrem-1-base58 (xp xoff xn)
  "In-place divide XP[XOFF..+XN) by 58^10 with compile-time constants."
  (declare (type limb-array xp) (type limb-index xoff xn)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (zerop xn)
    (return-from %divrem-1-base58 0))
  (let* ((top (aref xp (+ xoff (1- xn))))
         (r (ash top -59)))
    (declare (type limb top r))
    (when (and (= xn 1) (zerop r)
               (< (ldb (byte 64 0) (ash top 5)) +base58-big-base-norm+))
      (setf (aref xp xoff) 0)
      (return-from %divrem-1-base58 top))
    (loop for i of-type fixnum from (1- xn) downto 0
          for cur of-type limb = (aref xp (+ xoff i))
          for prev of-type limb = (if (plusp i) (aref xp (+ xoff (1- i))) 0)
          for nl of-type limb = (logior (ldb (byte 64 0) (ash cur 5))
                                        (ash prev -59))
          do (multiple-value-bind (q next-r)
                 (mpn-udiv-qrnnd-preinv r nl
                                        +base58-big-base-norm+
                                        +base58-big-base-inv+)
               (setf (aref xp (+ xoff i)) q
                     r next-r)))
    (ash r -5)))

(defun %bc-get-str (xp xoff xn out end top-p digits-width rems)
  "Basecase convert XP[XOFF..+XN) into base58 ASCII ending at END in OUT.
When TOP-P is true, omits leading `'1'`s and returns exact start index.
When TOP-P is nil, fills leading `'1'`s to DIGITS-WIDTH and returns (- END
DIGITS-WIDTH)."
  (declare (type limb-array xp rems)
           (type u8-array out)
           (type limb-index xoff xn end digits-width)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((count 0)
        (n xn)
        (pos end))
    (declare (type limb-index count n pos))
    (loop while (plusp n)
          do (setf (aref rems count) (%divrem-1-base58 xp xoff n))
             (incf count)
             (setf n (mpn-normalize xp xoff n)))
    (let* ((full (if (and top-p (plusp count)) (1- count) count))
           (g 0))
      (declare (type limb-index full g))
      #+(and avx512vbmi avx512dq avx512ifma)
      (when (and (>= full 8) +has-avx512dq+ +has-avx512ifma+
                 (eq +best-implementation+ :avx512))
        (loop while (<= (+ g 8) full)
              do (decf pos 80)
                 (%emit-8-groups-simd rems g out pos)
                 (incf g 8)))
      (loop while (< g full)
            do (setf pos (%emit-group-scalar (aref rems g) out pos t))
               (incf g))
      (when (and top-p (plusp count))
        (setf pos (%emit-group-scalar (aref rems (1- count)) out pos nil))))
    (if top-p
        pos
        (let ((target (- end digits-width)))
          (when (> pos target)
            (fill out (char-code #\1) :start target :end pos))
          target))))

(declaim (inline %pad-ones))
(defun %pad-ones (out start target)
  "Fill OUT from TARGET to START with `1' digits, and return TARGET."
  (declare (type u8-array out)
           (type fixnum start target))
  (when (> start target)
    (fill out (char-code #\1) :start target :end start))
  target)

(declaim (inline %below-power-p))
(defun %below-power-p (xp xoff xn entry)
  "Return true if XP[XOFF..+XN) is less than the power of 58 in ENTRY.  This is
checked without dividing."
  (declare (type limb-array xp)
           (type limb-index xoff xn)
           (type pow58-entry entry))
  (let ((shift (pow58-entry-shift entry))
        (bn (pow58-entry-nlimbs entry)))
    (declare (type limb-index shift bn))
    (or (<= xn shift)
        (< (- xn shift) bn)
        (and (= (- xn shift) bn)
             (< (mpn-cmp xp (+ xoff shift) (pow58-entry-limbs entry) 0 bn)
                0)))))

(defun %dc-get-str-split (xp xoff xn powtab level out end top-p work woff
                          scratch soff rems)
  "Divide XP by the power of 58 at LEVEL and convert the two halves.  The
parameters are those of %DC-GET-STR."
  (declare (type limb-array xp work scratch rems)
           (type simple-vector powtab)
           (type u8-array out)
           (type fixnum level)
           (type limb-index xoff xn end woff soff)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; Divide XP[XOFF+SHIFT..+UN) by powtab[level] using WORK[WOFF..)
  (let* ((entry (svref powtab level))
         (digits (pow58-entry-digits entry))
         (shift (pow58-entry-shift entry))
         (bn (pow58-entry-nlimbs entry))
         (un (- xn shift))
         (q-off (+ woff un 2))
         (next-woff (+ q-off (- un bn) 2)))
    (declare (type pow58-entry entry)
             (type limb-index digits shift bn un q-off next-woff))
    (mpn-copy work woff xp (+ xoff shift) un)
    (multiple-value-bind (qn rn)
        (mpn-div-qr-unnorm-preinv work q-off work woff un
                                  (pow58-entry-norm entry)
                                  (pow58-entry-cnt entry)
                                  (pow58-entry-dinv entry)
                                  bn
                                  (%pow58-ensure-mu-inv entry scratch soff)
                                  scratch soff
                                  (pow58-entry-dp-ntt entry)
                                  (pow58-entry-ip-ntt entry))
      (declare (type limb-index qn rn))
      ;; Low half = concat(xp[xoff..+shift), work[woff..+rn))
      (mpn-copy xp (+ xoff shift) work woff rn)
      (let* ((low-ln (if (plusp rn)
                         (+ shift rn)
                         (mpn-normalize xp xoff shift)))
             (high-end (- end digits))
             (low-start (%dc-get-str xp xoff low-ln powtab (1- level)
                                     out end nil work next-woff
                                     scratch soff rems)))
        (declare (type limb-index low-ln high-end))
        (%pad-ones out low-start high-end)
        (cond ((plusp qn)
               (%dc-get-str work q-off qn powtab (1- level) out high-end
                            top-p work next-woff scratch soff rems))
              (top-p high-end)
              (t (%pad-ones out high-end (- end (* 2 digits)))))))))

(defun %dc-get-str (xp xoff xn powtab level out end top-p work woff
                    scratch soff rems)
  "Divide-and-conquer Base58 ASCII conversion of XP[XOFF..+XN) ending at END
in OUT using preallocated WORK[WOFF..).  XP is overwritten.  Returns first
written character index."
  (declare (type limb-array xp work scratch rems)
           (type simple-vector powtab)
           (type u8-array out)
           (type fixnum level)
           (type limb-index xoff xn end woff soff)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (< level 0)
    (return-from %dc-get-str
      (%bc-get-str xp xoff xn out end top-p +base58-leaf-digits+ rems)))
  (let* ((entry (svref powtab level))
         (width (* 2 (pow58-entry-digits entry))))
    (cond
      ((zerop xn)
       (if top-p end (%pad-ones out end (- end width))))
      ((%below-power-p xp xoff xn entry)
       (let ((low-start (%dc-get-str xp xoff xn powtab (1- level) out end
                                     top-p work woff scratch soff rems)))
         (if top-p
             low-start
             (%pad-ones out low-start (- end width)))))
      (t (%dc-get-str-split xp xoff xn powtab level out end top-p work woff
                            scratch soff rems)))))

(defun %powtab-level (powtab ndigits)
  "Return the index of the largest power in POWTAB with fewer than NDIGITS
digits, or -1 if there is none."
  (declare (type simple-vector powtab)
           (type fixnum ndigits)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for k of-type fixnum from (1- (length powtab)) downto -1
        when (or (< k 0)
                 (< (pow58-entry-digits (svref powtab k)) ndigits))
          return k))

(defun %dc-get-str-from-top (xp xn powtab level out size rems)
  "Allocate the work areas and convert XP[0..XN) to digits ending at SIZE in
OUT, starting at LEVEL of POWTAB.  Return the index of the first digit."
  (declare (type limb-array xp rems)
           (type simple-vector powtab)
           (type u8-array out)
           (type fixnum level)
           (type limb-index xn size)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((work (make-array (+ (* 6 xn) 128) :element-type 'limb))
        (scratch (make-array (%base58-div-scratch-limbs xn)
                             :element-type 'limb)))
    #+(and avx512ifma avx512vbmi avx512dq)
    (let ((max-prod (* 2 (pow58-entry-nlimbs (svref powtab level)))))
      (declare (type limb-index max-prod))
      (multiple-value-bind (*ntt-buf1* *ntt-buf2* *ntt-buf3*)
          (%ntt-prealloc-bufs max-prod)
        (declare (ignorable *ntt-buf1* *ntt-buf2* *ntt-buf3*))
        (%dc-get-str xp 0 xn powtab level out size t work 0 scratch 0 rems)))
    #-(and avx512ifma avx512vbmi avx512dq)
    (%dc-get-str xp 0 xn powtab level out size t work 0 scratch 0 rems)))

(defun %mpn-get-str (xp xn ndigits out size)
  "Convert XP[0..XN), of at most NDIGITS digits, to digits ending at SIZE in
OUT.  Return the index of the first one."
  (declare (type limb-array xp)
           (type u8-array out)
           (type limb-index xn ndigits size)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((rems (make-array +base58-leaf-rems+ :element-type 'limb))
         (powtab (and (> ndigits +base58-leaf-digits+)
                      (%ensure-powtab ndigits)))
         (level (if powtab (%powtab-level powtab ndigits) -1)))
    (declare (type fixnum level))
    (if (< level 0)
        (%bc-get-str xp 0 xn out size t +base58-leaf-digits+ rems)
        (%dc-get-str-from-top xp xn powtab level out size rems))))

(defun %encode-base58-mpn (input zeros)
  "Encode non-all-zero INPUT starting with ZEROS zero bytes as Base58."
  (declare (type u8-array input)
           (type limb-index zeros)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (length input))
         (nz (- n zeros))
         (xp-cap (max 1 (ceiling nz 8)))
         (xp (make-array xp-cap :element-type 'limb))
         (xn (mpn-import-be-bytes input zeros n xp))
         (bits (+ (* 64 (1- xn)) (integer-length (aref xp (1- xn)))))
         (ndigits (+ 2 (ceiling (* bits 10000) 58579)))
         (size (+ zeros ndigits))
         (out (make-array size :element-type '(unsigned-byte 8)))
         (start (%mpn-get-str xp xn ndigits out size))
         (total (+ zeros (- size start))))
    (declare (type limb-index n nz xp-cap xn bits ndigits size start total))
    (fill out (char-code #\1) :end zeros)
    (unless (= start zeros)
      (replace out out :start1 zeros :start2 start :end2 size))
    (if (= total size)
        out
        (sb-kernel:%shrink-vector out total))))


;;; Decode: Base58 digits (0..57) -> MPN -> Big-Endian Bytes

#+(and avx512vbmi avx512dq)
(declaim (inline %pack-80-digits-simd))

#+(and avx512vbmi avx512dq)
(defun %pack-80-digits-simd (digits p out)
  "Convert 80 Base58 digit values in DIGITS[P..+80) into 8 10-digit 64-bit
limbs (< 58^10) in OUT[0..8)."
  (declare (type u8-array digits)
           (type limb-index p)
           (type limb-array out))
  ;; Vector pack operands.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((v0 (avx512bw:u8.64-aref digits p))
         (v1 (avx512bw:u8.64-aref-masked-z (low-bits-mask 16) digits (+ p 64)))
         (hi0123 (avx512vbmi:u8.64-permi2 +b58-dec-hi0123+ v0 v1))
         (hi4 (avx512bw:u64.8! (avx512vbmi:u8.64-permi2 +b58-dec-hi4+ v0 v1)))
         (lo0123 (avx512vbmi:u8.64-permi2 +b58-dec-lo0123+ v0 v1))
         (lo4 (avx512bw:u64.8! (avx512vbmi:u8.64-permi2 +b58-dec-lo4+ v0 v1)))
         (mb +b58-dec-mul-bytes+)
         (mw +b58-dec-mul-words+)
         (v58 (avx512bw:u64.8 58))
         (v5p5 (avx512bw:u64.8 +base58-5p5+)))
    (flet ((eval5 (d0123 d4)
             (declare (type avx512bw:u8.64 d0123)
                      (type avx512bw:u64.8 d4))
             (let* ((s1 (avx512bw:s16.32-maddubs d0123 mb))
                    (s2 (avx512bw:u64.8! (avx512bw:s16.32-madd s1 mw))))
               (avx512bw:u64.8+ (avx512dq:u64.8-mullo s2 v58) d4))))
      (declare (inline eval5))
      (let* ((hi5 (eval5 hi0123 hi4))
             (lo5 (eval5 lo0123 lo4))
             (val10 (avx512bw:u64.8+ (avx512dq:u64.8-mullo hi5 v5p5) lo5)))
        (setf (avx512bw:u64.8-aref out 0) val10)
        nil))))

(defun %bc-set-str (digits start len rp roff chunks)
  "Convert Base58 digit values DIGITS[START..+LEN) into RP[ROFF..+RN).
Returns normalized limb length RN >= 0."
  (declare (type u8-array digits)
           (type limb-index start len roff)
           (type limb-array rp chunks)
           #-(and avx512vbmi avx512dq) (ignore chunks)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((pos start)
        (end (+ start len))
        (rn 0))
    (declare (type limb-index pos end rn))
    #+(and avx512vbmi avx512dq)
    (when (and (>= len 80) +has-avx512dq+ (eq +best-implementation+ :avx512))
      (loop while (<= (+ pos 80) end)
            do (%pack-80-digits-simd digits pos chunks)
               (dotimes (k 8)
                 (let ((g (aref chunks k)))
                   (declare (type limb g))
                   (if (zerop rn)
                       (when (plusp g)
                         (setf (aref rp roff) g rn 1))
                       (let ((top (mpn-mul-1c rp roff rp roff rn
                                              +base58-big-base+ g)))
                         (declare (type limb top))
                         (when (plusp top)
                           (setf (aref rp (+ roff rn)) top)
                           (incf rn))))))
               (incf pos 80)))
    (loop while (< pos end)
          do (let ((take (min 10 (- end pos)))
                   (g 0))
               (declare (type (integer 1 10) take)
                        (type (and fixnum unsigned-byte) g))
               (dotimes (j take)
                 (setf g (+ (* g 58) (aref digits (+ pos j)))))
               (let ((base (aref +base58-small-powers+ take)))
                 (declare (type limb base))
                 (if (zerop rn)
                     (when (plusp g)
                       (setf (aref rp roff) g rn 1))
                     (let ((top (mpn-mul-1c rp roff rp roff rn base g)))
                       (declare (type limb top))
                       (when (plusp top)
                         (setf (aref rp (+ roff rn)) top)
                         (incf rn)))))
               (incf pos take)))
    rn))

(defun %mul-by-power (rp at work woff hn entry scratch soff)
  "Write to RP from AT on the product of WORK[WOFF..+HN) and the power of 58
in ENTRY."
  (declare (type limb-array rp work scratch)
           (type limb-index at woff hn soff)
           (type pow58-entry entry)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((bn (pow58-entry-nlimbs entry)))
    (declare (type limb-index bn))
    (flet ((multiply ()
             (if (>= hn bn)
                 (mpn-mul rp at work woff hn (pow58-entry-limbs entry) 0 bn
                          scratch soff)
                 (mpn-mul rp at (pow58-entry-limbs entry) 0 bn work woff hn
                          scratch soff))))
      #+(and avx512ifma avx512vbmi avx512dq)
      (let* ((rn (+ hn bn))
             (lntt (when (and (>= hn +ntt-mul-threshold+)
                              (>= bn +ntt-mul-threshold+))
                     (%pow58-ensure-limbs-ntt entry))))
        (if (and lntt
                 (<= (* 2 rn) (ntt-precomp-k lntt))
                 (> (* 4 rn) (ntt-precomp-k lntt)))
            (mpn-mul-ntt-precomp rp at work woff hn lntt rn)
            (multiply)))
      #-(and avx512ifma avx512vbmi avx512dq)
      (multiply))))

(defun %add-low-half (rp roff pn work woff ln shift)
  "Add the low half, WORK[WOFF..+LN), to the number of PN limbs at ROFF of RP,
whose lowest SHIFT limbs are not set yet.  Return the length of the sum."
  (declare (type limb-array rp work)
           (type limb-index roff pn woff ln shift)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((copy-low (min ln shift)))
    (declare (type limb-index copy-low))
    (mpn-copy rp roff work woff copy-low)
    (when (< copy-low shift)
      (mpn-zero rp (+ roff copy-low) (- shift copy-low))))
  (when (> ln shift)
    (let* ((at (+ roff shift))
           (rest-ln (- ln shift))
           (hi-pn (- pn shift))
           (c (if (>= hi-pn rest-ln)
                  (mpn-add rp at rp at hi-pn work (+ woff shift) rest-ln)
                  (progn
                    (when (> rest-ln hi-pn)
                      (mpn-zero rp (+ roff pn) (- rest-ln hi-pn)))
                    (mpn-add-n rp at rp at work (+ woff shift) rest-ln)))))
      (when (plusp c)
        (let ((out-len (max pn ln)))
          (setf (aref rp (+ roff out-len)) c)
          (return-from %add-low-half (1+ out-len))))))
  (mpn-normalize rp roff (max pn ln)))

(defun %dc-set-str (digits start len powtab level rp roff work woff
                    scratch soff chunks)
  "Divide-and-conquer Base58 digit conversion DIGITS[START..+LEN) -> RP[ROFF..).
Uses WORK[WOFF..) sequentially (high child first, then low child reusing the
same slice) and returns normalized limb length RN."
  (declare (type u8-array digits)
           (type simple-vector powtab)
           (type fixnum level)
           (type limb-index start len roff woff soff)
           (type limb-array rp work scratch chunks)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop while (and (>= level 0)
                   (<= len (pow58-entry-digits (svref powtab level))))
        do (decf level))
  (when (< level 0)
    (return-from %dc-set-str (%bc-set-str digits start len rp roff chunks)))
  (let* ((entry (svref powtab level))
         (low-len (pow58-entry-digits entry))
         (high-len (- len low-len))
         (shift (pow58-entry-shift entry))
         (bn (pow58-entry-nlimbs entry))
         (high-cap (+ (ceiling (* high-len 58580) 640000) 4))
         (low-cap (+ (ceiling (* low-len 58580) 640000) 4))
         (hn (%dc-set-str digits start high-len powtab (1- level)
                          work woff work (+ woff high-cap) scratch soff
                          chunks)))
    (declare (type pow58-entry entry)
             (type limb-index low-len high-len shift bn high-cap low-cap hn))
    (when (zerop hn)
      (return-from %dc-set-str
        (%dc-set-str digits (+ start high-len) low-len powtab (1- level)
                     rp roff work woff scratch soff chunks)))
    ;; Compute RP[ROFF+SHIFT..) <- HP * entry, then reuse WORK[WOFF..) for LP.
    (%mul-by-power rp (+ roff shift) work woff hn entry scratch soff)
    (let ((pn (+ shift (mpn-normalize rp (+ roff shift) (+ hn bn))))
          (ln (%dc-set-str digits (+ start high-len) low-len powtab (1- level)
                           work woff work (+ woff low-cap)
                           scratch soff chunks)))
      (declare (type limb-index pn ln))
      (%add-low-half rp roff pn work woff ln shift))))

(defun %mpn-decode-base58 (digits ones end)
  "Decode validated Base58 digit values DIGITS[ONES..END) (preceded by ONES
leading `'1'` bytes) into a big-endian octet vector."
  (declare (type u8-array digits)
           (type limb-index ones end)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((nd (- end ones))
         (max-limbs (+ (ceiling (* nd 58580) 640000) 8))
         (rp (make-array max-limbs :element-type 'limb))
         (chunks (if (>= nd 80)
                     (make-array 8 :element-type 'limb)
                     +empty-limb-array+))
         (rn
           (if (<= nd +base58-leaf-digits+)
               (%bc-set-str digits ones nd rp 0 chunks)
               (let* ((powtab (%ensure-powtab nd))
                      (level (1- (length powtab)))
                      (work (make-array (+ (* 2 max-limbs) 256)
                                        :element-type 'limb))
                      (scratch
                       (make-array (%base58-mul-scratch-limbs max-limbs)
                                   :element-type 'limb)))
                 (declare (type fixnum level))
                 #+(and avx512ifma avx512vbmi avx512dq)
                 (multiple-value-bind (*ntt-buf1* *ntt-buf2* *ntt-buf3*)
                     (%ntt-prealloc-bufs max-limbs)
                   (declare (ignorable *ntt-buf1* *ntt-buf2* *ntt-buf3*))
                   (%dc-set-str digits ones nd powtab level rp 0 work 0
                                scratch 0 chunks))
                 #-(and avx512ifma avx512vbmi avx512dq)
                 (%dc-set-str digits ones nd powtab level rp 0 work 0
                              scratch 0 chunks)))))
    (declare (type limb-index nd max-limbs rn))
    (when (zerop rn)
      (return-from %mpn-decode-base58
        (make-array ones :element-type '(unsigned-byte 8) :initial-element 0)))
    (let* ((bitlen (+ (* 64 (1- rn)) (integer-length (aref rp (1- rn)))))
           (nbytes (ceiling bitlen 8))
           (bytes (make-array (+ ones nbytes) :element-type '(unsigned-byte 8)
                                              :initial-element 0)))
      (declare (type limb-index bitlen nbytes))
      (mpn-export-be-bytes rp rn bytes ones nbytes)
      bytes)))


;;; Load-Time Precomputation (Powtab, Mu Inverses, NTT Twiddles up to 64 KiB)

(defconstant +base58-precompute-bytes+ 65536)

(defun %precompute-base58-tables ()
  "Populate *BASE58-POWTAB*, all `mu-inv` slots up to +BASE58-PRECOMPUTE-BYTES+,
and AVX-512 NTT twiddle stages so the first encode/decode pays zero setup cost."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((max-digits (+ 2
                        (ceiling (* +base58-precompute-bytes+ 8 10000) 58579)))
         (powtab (%ensure-powtab max-digits))
         (max-bn (loop for i below (length powtab)
                       maximize (pow58-entry-nlimbs (svref powtab i))))
         (scratch (make-array (%base58-div-scratch-limbs (* 2 max-bn))
                              :element-type 'limb :initial-element 0)))
    (declare (type limb-index max-digits max-bn))
    #+(and avx512ifma avx512vbmi avx512dq)
    (multiple-value-bind (*ntt-buf1* *ntt-buf2* *ntt-buf3*)
        (%ntt-prealloc-bufs (* 2 max-bn))
      (declare (ignorable *ntt-buf1* *ntt-buf2* *ntt-buf3*))
      (dotimes (i (length powtab))
        (let ((e (svref powtab i)))
          (%pow58-ensure-mu-inv e scratch 0)
          (%pow58-ensure-limbs-ntt e))))
    #-(and avx512ifma avx512vbmi avx512dq)
    (dotimes (i (length powtab))
      (%pow58-ensure-mu-inv (svref powtab i) scratch 0))))

(%precompute-base58-tables)

;;; base58.cl ends here

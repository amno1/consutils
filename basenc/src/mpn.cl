;;; mpn.cl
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

;;; Mutable little-endian 64-bit limb (`mpn`) arithmetic in pure Common Lisp
;;; with SB-BIGNUM primitives and AVX-512 IFMA / VBMI acceleration.
;;; Algorithms mirror GMP's linear primitives, Toom-22 / Toom-33 multiplication
;;; and squaring, Moller-Granlund preinverted division (udiv_qrnnd_preinv,
;;; udiv_qr_3by2, sbpi1_div_qr, dcpi1_div_qr), and 52-bit-limb IFMA basecase.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))
;; 64-bit limb return values box when crossing non-inline call boundaries.
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))

(deftype limb () '(unsigned-byte 64))
(deftype limb-array () '(simple-array (unsigned-byte 64) (*)))
(deftype u8-array () '(simple-array (unsigned-byte 8) (*)))
(deftype limb-index () '(integer 0 #.most-positive-fixnum))

(defconstant +limb-mask+ #xffffffffffffffff)
(defconstant +limb52-mask+ #xfffffffffffff)

(sb-ext:define-load-time-global +empty-limb-array+
  (make-array 0 :element-type 'limb))
(declaim (type limb-array +empty-limb-array+))

(defconstant +karatsuba-mul-threshold+ 24)
(defconstant +karatsuba-sqr-threshold+ 32)
(defconstant +toom3-mul-threshold+ 84)
(defconstant +toom3-sqr-threshold+ 104)
(defconstant +ifma-karatsuba-mul-threshold+ 64)
(defconstant +ifma-karatsuba-sqr-threshold+ 64)
(defconstant +ifma-toom3-mul-threshold+ 160)
(defconstant +ifma-toom3-sqr-threshold+ 160)
(defconstant +ifma-mul-threshold+ 8)
(defconstant +ntt-mul-threshold+ 384)
(defconstant +ntt-sqr-threshold+ 384)
(defconstant +dc-div-qr-threshold+ 16)

#+(and avx512ifma avx512vbmi avx512dq)
(declaim (ftype (function (limb-array limb-index limb-array limb-index
                                      limb-index
                           limb-array limb-index limb-index limb-array
                                      limb-index)
                          null)
                mpn-mul-ntt)
         (ftype (function (limb-array limb-index limb-array limb-index
                                      limb-index
                           limb-array limb-index)
                          null)
                mpn-sqr-ntt))


;;; Linear limb primitives (offsets in LIMB-ARRAY)

(declaim (inline mpn-zero mpn-copy mpn-cmp mpn-normalize %clz64
                 mpn-invert-limb mpn-udiv-qrnnd-preinv mpn-udiv-qr-3by2))

(defun mpn-zero (rp roff n)
  (declare (type limb-array rp) (type limb-index roff n))
  (fill rp 0 :start roff :end (+ roff n))
  nil)

(defun mpn-copy (rp roff xp xoff n)
  (declare (type limb-array rp xp) (type limb-index roff xoff n))
  (unless (and (eq rp xp) (= roff xoff))
    (replace rp xp :start1 roff :end1 (+ roff n) :start2 xoff
             :end2 (+ xoff n)))
  nil)

(defun mpn-cmp (xp xoff yp yoff n)
  "Compare XP[XOFF..XOFF+N) and YP[YOFF..YOFF+N): 1, -1, or 0."
  (declare (type limb-array xp yp) (type limb-index xoff yoff n))
  (loop for i of-type fixnum from (1- n) downto 0
        for a of-type limb = (aref xp (+ xoff i))
        for b of-type limb = (aref yp (+ yoff i))
        do (when (> a b) (return-from mpn-cmp 1))
           (when (< a b) (return-from mpn-cmp -1)))
  0)

(defun mpn-normalize (xp xoff n)
  "Return effective limb length <= N with leading zero limbs stripped."
  (declare (type limb-array xp) (type limb-index xoff n))
  (loop while (and (plusp n) (zerop (aref xp (+ xoff (1- n)))))
        do (decf n))
  n)

(defun mpn-add-1 (rp roff xp xoff n s1)
  "RP[ROFF..+N) <- XP[XOFF..+N) + S1; return carry (0 or 1)."
  (declare (type limb-array rp xp) (type limb-index roff xoff n)
           (type limb s1))
  (let ((c s1))
    (declare (type limb c))
    (dotimes (i n (if (plusp c) 1 0))
      (multiple-value-bind (sum cy)
          (sb-bignum:%add-with-carry (aref xp (+ xoff i)) c 0)
        (setf (aref rp (+ roff i)) sum
              c cy)
        (when (zerop cy)
          (let ((rest (- n (1+ i))))
            (when (plusp rest)
              (mpn-copy rp (+ roff i 1) xp (+ xoff i 1) rest)))
          (return 0))))))

(defun mpn-sub-1 (rp roff xp xoff n s1)
  "RP[ROFF..+N) <- XP[XOFF..+N) - S1; return borrow (0 or 1)."
  (declare (type limb-array rp xp) (type limb-index roff xoff n)
           (type limb s1))
  (when (zerop n)
    (return-from mpn-sub-1 (if (zerop s1) 0 1)))
  (multiple-value-bind (diff cybar)
      (sb-bignum:%subtract-with-borrow (aref xp xoff) s1 1)
    (setf (aref rp roff) diff)
    (when (= cybar 1)
      (when (> n 1)
        (mpn-copy rp (1+ roff) xp (1+ xoff) (1- n)))
      (return-from mpn-sub-1 0)))
  (loop for i of-type fixnum from 1 below n
        for x of-type limb = (aref xp (+ xoff i))
        do (cond ((plusp x)
                  (setf (aref rp (+ roff i)) (1- x))
                  (let ((rest (- n (1+ i))))
                    (when (plusp rest)
                      (mpn-copy rp (+ roff i 1) xp (+ xoff i 1) rest)))
                  (return-from mpn-sub-1 0))
                 (t
                  (setf (aref rp (+ roff i)) +limb-mask+))))
  1)

(defun mpn-add-n (rp roff xp xoff yp yoff n)
  "RP[ROFF..+N) <- XP[XOFF..+N) + YP[YOFF..+N); return carry (0 or 1)."
  (declare (type limb-array rp xp yp) (type limb-index roff xoff yoff n))
  (let ((c 0))
    (declare (type bit c))
    (dotimes (i n c)
      (multiple-value-bind (sum cy)
          (sb-bignum:%add-with-carry (aref xp (+ xoff i))
                                     (aref yp (+ yoff i))
                                     c)
        (setf (aref rp (+ roff i)) sum
              c cy)))))

(defun mpn-sub-n (rp roff xp xoff yp yoff n)
  "RP[ROFF..+N) <- XP[XOFF..+N) - YP[YOFF..+N); return borrow (0 or 1)."
  (declare (type limb-array rp xp yp) (type limb-index roff xoff yoff n))
  (let ((cybar 1))
    (declare (type bit cybar))
    (dotimes (i n (the bit (- 1 cybar)))
      (multiple-value-bind (diff next-cybar)
          (sb-bignum:%subtract-with-borrow (aref xp (+ xoff i))
                                           (aref yp (+ yoff i))
                                           cybar)
        (setf (aref rp (+ roff i)) diff
              cybar next-cybar)))))

(defun mpn-add (rp roff ap aoff an bp boff bn)
  "RP[ROFF..+AN) <- AP[AOFF..+AN) + BP[BOFF..+BN), AN >= BN >= 0; return carry."
  (declare (type limb-array rp ap bp) (type limb-index roff aoff an boff bn))
  (let ((c (mpn-add-n rp roff ap aoff bp boff bn))
        (rem (- an bn)))
    (declare (type bit c) (type limb-index rem))
    (if (plusp rem)
        (mpn-add-1 rp (+ roff bn) ap (+ aoff bn) rem c)
        c)))

(defun mpn-sub (rp roff ap aoff an bp boff bn)
  "RP[ROFF..+AN) <- AP[AOFF..+AN) - BP[BOFF..+BN), AN >= BN >= 0; return
borrow."
  (declare (type limb-array rp ap bp) (type limb-index roff aoff an boff bn))
  (let ((b (mpn-sub-n rp roff ap aoff bp boff bn))
        (rem (- an bn)))
    (declare (type bit b) (type limb-index rem))
    (if (plusp rem)
        (mpn-sub-1 rp (+ roff bn) ap (+ aoff bn) rem b)
        b)))

(declaim (inline mpn-mul-1c mpn-mul-1))
(defun mpn-mul-1c (rp roff xp xoff n s1 carry)
  "RP[ROFF..+N) <- XP[XOFF..+N) * S1 + CARRY; return carry limb."
  (declare (type limb-array rp xp) (type limb-index roff xoff n)
           (type limb s1 carry))
  (let ((c carry))
    (declare (type limb c))
    (dotimes (i n c)
      (multiple-value-bind (hi lo)
          (sb-bignum:%multiply-and-add (aref xp (+ xoff i)) s1 c)
        (setf (aref rp (+ roff i)) lo
              c hi)))))

(defun mpn-mul-1 (rp roff xp xoff n s1)
  "RP[ROFF..+N) <- XP[XOFF..+N) * S1; return carry limb."
  (declare (type limb-array rp xp) (type limb-index roff xoff n)
           (type limb s1))
  (mpn-mul-1c rp roff xp xoff n s1 0))
(declaim (notinline mpn-mul-1))

(declaim (inline mpn-addmul-1 mpn-submul-1))

(defun mpn-addmul-1 (rp roff xp xoff n s1)
  "RP[ROFF..+N) <- RP[ROFF..+N) + XP[XOFF..+N) * S1; return carry limb."
  (declare (type limb-array rp xp) (type limb-index roff xoff n)
           (type limb s1))
  (let ((c 0))
    (declare (type limb c))
    (dotimes (i n c)
      (multiple-value-bind (hi lo)
          (sb-bignum:%multiply-and-add (aref xp (+ xoff i)) s1 c)
        (multiple-value-bind (sum cy)
            (sb-bignum:%add-with-carry (aref rp (+ roff i)) lo 0)
          (setf (aref rp (+ roff i)) sum
                c (the limb (+ hi cy))))))))

(defun mpn-submul-1 (rp roff xp xoff n s1)
  "RP[ROFF..+N) <- RP[ROFF..+N) - XP[XOFF..+N) * S1; return borrow limb."
  (declare (type limb-array rp xp) (type limb-index roff xoff n)
           (type limb s1))
  (let ((b 0))
    (declare (type limb b))
    (dotimes (i n b)
      (multiple-value-bind (hi lo)
          (sb-bignum:%multiply-and-add (aref xp (+ xoff i)) s1 b)
        (multiple-value-bind (diff cybar)
            (sb-bignum:%subtract-with-borrow (aref rp (+ roff i)) lo 1)
          (setf (aref rp (+ roff i)) diff
                b (the limb (+ hi (the bit (- 1 cybar))))))))))

(defun mpn-lshift (rp roff xp xoff n cnt)
  "Left-shift XP[XOFF..+N) by CNT (0..63) into RP[ROFF..+N); return carry out."
  (declare (type limb-array rp xp) (type limb-index roff xoff n)
           (type (integer 0 63) cnt))
  (when (zerop n)
    (return-from mpn-lshift 0))
  (when (zerop cnt)
    (mpn-copy rp roff xp xoff n)
    (return-from mpn-lshift 0))
  (let* ((tnc (- 64 cnt))
         (high (aref xp (+ xoff (1- n))))
         (ret (ash high (- tnc))))
    (declare (type (integer 1 63) cnt tnc)
             (type limb high ret))
    (loop for i of-type fixnum from (1- n) downto 1
          for low of-type limb = (aref xp (+ xoff (1- i)))
          do (setf (aref rp (+ roff i))
                   (logior (ldb (byte 64 0) (ash high cnt))
                           (ash low (- tnc)))
                   high low))
    (setf (aref rp roff) (ldb (byte 64 0) (ash high cnt)))
    ret))

(defun mpn-rshift (rp roff xp xoff n cnt)
  "Right-shift XP[XOFF..+N) by CNT (0..63) into RP[ROFF..+N); return low bits
shifted out positioned at MSB."
  (declare (type limb-array rp xp) (type limb-index roff xoff n)
           (type (integer 0 63) cnt))
  (when (zerop n)
    (return-from mpn-rshift 0))
  (when (zerop cnt)
    (mpn-copy rp roff xp xoff n)
    (return-from mpn-rshift 0))
  (let* ((tnc (- 64 cnt))
         (low (aref xp xoff))
         (ret (ldb (byte 64 0) (ash low tnc))))
    (declare (type (integer 1 63) cnt tnc)
             (type limb low ret))
    (loop for i of-type fixnum from 0 below (1- n)
          for high of-type limb = (aref xp (+ xoff (1+ i)))
          do (setf (aref rp (+ roff i))
                   (logior (ash low (- cnt))
                           (ldb (byte 64 0) (ash high tnc)))
                   low high))
    (setf (aref rp (+ roff (1- n))) (ash low (- cnt)))
    ret))

(defun %divexact-by3 (rp roff xp xoff n)
  "Exact division RP[ROFF..+N) <- XP[XOFF..+N) / 3 (GMP diveby3.c)."
  (declare (type limb-array rp xp) (type limb-index roff xoff n))
  (let ((c 0)
        (inv3 #xaaaaaaaaaaaaaaab))
    (declare (type limb c inv3))
    (dotimes (i n c)
      (let* ((x (aref xp (+ xoff i)))
             (s (ldb (byte 64 0) (- x c)))
             (borrow-in (if (> s x) 1 0))
             (q (ldb (byte 64 0) (* s inv3))))
        (declare (type limb x s q) (type bit borrow-in))
        (setf (aref rp (+ roff i)) q)
        (multiple-value-bind (hi lo) (sb-bignum:%multiply q 3)
          (declare (ignore lo))
          (setf c (+ hi borrow-in)))))))

(defun %clz64 (x)
  "Leading zero bits in non-zero 64-bit unsigned integer X."
  (declare (type (unsigned-byte 64) x))
  (- 64 (integer-length x)))


;;; Big-endian byte <-> little-endian 64-bit limb conversion

(defun mpn-import-be-bytes (input start end out)
  "Import big-endian INPUT[START..END) into little-endian 64-bit limbs OUT.
Returns normalized limb length."
  (declare (type u8-array input) (type limb-array out)
           (type limb-index start end))
  (let ((pos end)
        (lpos 0))
    (declare (type limb-index pos lpos))
    #+avx512vbmi
    (when (and (>= (- pos start) 64) (eq +best-implementation+ :avx512))
      (let ((rev +u8-reverse-64+))
        (declare (type avx512bw:u8.64 rev))
        ;; Raw pointers passed to SIMD vector loads/stores.
        (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
          (sb-sys:with-pinned-objects (input out)
            (loop with in-sap = (sb-sys:vector-sap input)
                  with out-sap = (sb-sys:vector-sap out)
                  while (>= (- pos start) 64)
                  do (decf pos 64)
                     (setf (avx512bw:u8.64-sap-ref out-sap (* 8 lpos))
                           (avx512vbmi:u8.64-permute
                            rev (avx512bw:u8.64-sap-ref in-sap pos)))
                     (incf lpos 8))))))
    ;; Unaligned pointers for reading remaining big-endian chunks.
    (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
      (sb-sys:with-pinned-objects (input)
        (loop with in-sap = (sb-sys:vector-sap input)
              while (>= (- pos start) 8)
              do (decf pos 8)
                 (let ((w 0))
                   (declare (type limb w))
                   (dotimes (k 8)
                     (setf w (logior (ash w 8)
                                     (sb-sys:sap-ref-8 in-sap (+ pos k)))))
                   (setf (aref out lpos) w)
                   (incf lpos)))))
    (when (> pos start)
      (let ((w 0))
        (declare (type limb w))
        (loop for p of-type fixnum from start below pos
              do (setf w (logior (ash w 8) (aref input p))))
        (setf (aref out lpos) w)
        (incf lpos)))
    (mpn-normalize out 0 lpos)))

(defun mpn-export-be-bytes (xp xn out start byte-len)
  "Write BYTE-LEN big-endian bytes of XP[0..XN) into OUT[START..+BYTE-LEN)."
  (declare (type limb-array xp) (type u8-array out)
           (type limb-index xn start byte-len))
  (let ((wpos (+ start byte-len))
        (lpos 0))
    (declare (type limb-index wpos lpos))
    #+avx512vbmi
    (when (and (>= xn 8) (>= (- wpos start) 64)
               (eq +best-implementation+ :avx512))
      (let ((rev +u8-reverse-64+))
        (declare (type avx512bw:u8.64 rev))
        ;; Raw pointers passed to SIMD vector loads/stores.
        (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
          (sb-sys:with-pinned-objects (xp out)
            (loop with xp-sap = (sb-sys:vector-sap xp)
                  with out-sap = (sb-sys:vector-sap out)
                  while (and (<= (+ lpos 8) xn) (>= (- wpos start) 64))
                  do (decf wpos 64)
                     (setf (avx512bw:u8.64-sap-ref out-sap wpos)
                           (avx512vbmi:u8.64-permute
                            rev (avx512bw:u8.64-sap-ref xp-sap (* 8 lpos))))
                     (incf lpos 8))))))
    (loop while (and (< lpos xn) (> wpos start))
          do (let ((limb (aref xp lpos))
                   (take (min 8 (- wpos start))))
               (declare (type limb limb) (type (integer 1 8) take))
               (dotimes (k take)
                 (decf wpos)
                 (setf (aref out wpos) (ldb (byte 8 0) limb)
                       limb (ash limb -8)))
               (incf lpos)))
    (loop while (> wpos start)
          do (decf wpos)
             (setf (aref out wpos) 0))))


;;; AVX-512 IFMA radix-2^52 basecase multiply

#+avx512ifma
(progn
  (declaim (inline %to-radix52 %from-radix52))

  (defun %to-radix52 (xp xoff xn dst doff)
    "Convert XN 64-bit limbs at XP[XOFF..) into little-endian 52-bit limbs at
DST[DOFF..), padded with 8 trailing zeros.  Returns exact 52-bit limb count."
    (declare (type limb-array xp dst) (type limb-index xoff xn doff))
    (let ((buf 0)
          (bits 0)
          (out doff))
      (declare (type limb buf)
               (type (integer 0 64) bits)
               (type limb-index out))
      (dotimes (i xn)
        (let* ((limb (aref xp (+ xoff i)))
               (need (- 52 bits))
               (w52 (logand +limb52-mask+
                            (logior buf (ldb (byte 64 0) (ash limb bits))))))
          (declare (type limb limb w52)
                   (type (integer 1 52) need))
          (setf (aref dst out) w52
                buf (ash limb (- need))
                bits (+ bits 12))
          (incf out)
          (when (>= bits 52)
            (setf (aref dst out) (logand +limb52-mask+ buf)
                  buf (ash buf -52)
                  bits (- bits 52))
            (incf out))))
      (when (plusp bits)
        (setf (aref dst out) buf)
        (incf out))
      (loop while (and (> out doff) (zerop (aref dst (1- out))))
            do (decf out))
      (fill dst 0 :start out :end (+ out 8))
      (- out doff)))

  (defun %from-radix52 (acc-lo lo-off acc-hi hi-off len rp roff rlen)
    "Propagate carries through ACC-LO[LO-OFF..+LEN) + ACC-HI[HI-OFF..)*2^52 and
pack into RLEN 64-bit limbs at RP[ROFF..+RLEN)."
    (declare (type limb-array acc-lo acc-hi rp)
             (type limb-index lo-off hi-off len roff rlen))
    (let ((carry 0)
          (buf 0)
          (bits 0)
          (opos roff)
          (oend (+ roff rlen)))
      (declare (type limb carry buf)
               (type (integer 0 64) bits)
               (type limb-index opos oend))
      (dotimes (k len)
        (let* ((sum (+ carry
                       (aref acc-lo (+ lo-off k))
                       (if (plusp k) (aref acc-hi (+ hi-off (1- k))) 0)))
               (w52 (logand +limb52-mask+ sum)))
          (declare (type limb sum w52))
          (setf carry (ash sum -52))
          (cond ((< bits 12)
                 (setf buf (logior buf (ash w52 bits))
                       bits (+ bits 52)))
                (t
                 (let ((need (- 64 bits)))
                   (when (< opos oend)
                     (setf (aref rp opos)
                           (logior buf (ldb (byte 64 0) (ash w52 bits))))
                     (incf opos))
                   (setf buf (ash w52 (- need))
                         bits (- bits 12)))))))
      (loop while (and (< opos oend) (or (plusp bits) (plusp carry)))
            do (let ((w52 (logand +limb52-mask+ carry)))
                 (setf carry (ash carry -52))
                 (if (< bits 12)
                     (setf buf (logior buf (ash w52 bits))
                           bits (+ bits 52))
                     (let ((need (- 64 bits)))
                       (setf (aref rp opos)
                             (logior buf (ldb (byte 64 0) (ash w52 bits))))
                       (incf opos)
                       (setf buf (ash w52 (- need))
                             bits (- bits 12))))))
      (when (and (< opos oend) (plusp bits))
        (setf (aref rp opos) buf)
        (incf opos))
      (loop while (< opos oend)
            do (setf (aref rp opos) 0)
               (incf opos))))

  (defun mpn-mul-ifma (rp roff ap aoff an bp boff bn scratch soff)
    "Multiply AP[AOFF..+AN) * BP[BOFF..+BN) into RP[ROFF..+AN+BN) via AVX-512
IFMA in radix 2^52.  Requires AN, BN <= 512 so 64-bit accumulators never
overflow."
    (declare (type limb-array rp ap bp scratch)
             (type limb-index roff aoff an boff bn soff))
    (let* ((u52-cap (+ (ceiling (* 64 an) 52) 8))
           (v52-cap (+ (ceiling (* 64 bn) 52) 40))
           (acc-cap (+ u52-cap (ceiling (* 64 bn) 52) 24))
           (need (+ soff u52-cap v52-cap (* 2 acc-cap)))
           (arena (if (<= need (length scratch))
                      scratch
                      (make-array need :element-type 'limb)))
           (uoff (if (eq arena scratch) soff 0))
           (voff (+ uoff u52-cap))
           (lo-off (+ voff v52-cap))
           (hi-off (+ lo-off acc-cap))
           (u52-len (%to-radix52 ap aoff an arena uoff))
           (v52-len (progn
                      (fill arena 0 :start voff :end (+ voff 16))
                      (%to-radix52 bp boff bn arena (+ voff 16))))
           (prod52 (+ u52-len v52-len)))
      (declare (type limb-index u52-cap v52-cap acc-cap need uoff voff
                     lo-off hi-off u52-len v52-len prod52))
      (when (or (zerop u52-len) (zerop v52-len))
        (mpn-zero rp roff (+ an bn))
        (return-from mpn-mul-ifma))
      ;; %to-radix52 wrote 8 trailing zeros; extend to 16 for 2-way p0
      ;; unrolling.
      (fill arena 0 :start (+ voff 24 v52-len) :end (+ voff 32 v52-len))
      (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
        (sb-sys:with-pinned-objects (arena)
          (loop with base-sap = (sb-sys:vector-sap arena)
                with u-sap = (sb-sys:sap+ base-sap (* 8 uoff))
                with v-sap = (sb-sys:sap+ base-sap (* 8 voff))
                with lo-sap = (sb-sys:sap+ base-sap (* 8 lo-off))
                with hi-sap = (sb-sys:sap+ base-sap (* 8 hi-off))
                with zero of-type avx512bw:u64.8 = (avx512bw:u64.8 0)
                with u-last of-type fixnum = (1- u52-len)
                for p0 of-type fixnum from 0 to prod52 by 16
                do (let ((alo0 zero) (ahi0 zero)
                         (alo1 zero) (ahi1 zero)
                         (i-lo (max 0 (+ (- p0 v52-len) 1)))
                         (i-hi (min u-last (+ p0 15))))
                     (declare (type avx512bw:u64.8 alo0 ahi0 alo1 ahi1)
                              (type fixnum i-lo i-hi))
                     (loop for i of-type fixnum from i-lo to i-hi
                           for vidx0 of-type fixnum = (+ 16 p0 (- i))
                           do (let ((va (avx512bw:u64.8
                                         (sb-sys:sap-ref-64
                                          u-sap (the fixnum (* 8 i)))))
                                    (vb0 (avx512bw:u64.8-sap-ref v-sap vidx0))
                                    (vb1 (avx512bw:u64.8-sap-ref v-sap
                                                                 (+ vidx0 8))))
                                (setf alo0
                                      (avx512ifma:u64.8-madd52lo alo0 va vb0)
                                      ahi0
                                      (avx512ifma:u64.8-madd52hi ahi0 va vb0)
                                      alo1
                                      (avx512ifma:u64.8-madd52lo alo1 va vb1)
                                      ahi1 (avx512ifma:u64.8-madd52hi ahi1 va
                                                                      vb1))))
                     (setf (avx512bw:u64.8-sap-ref lo-sap p0) alo0
                           (avx512bw:u64.8-sap-ref hi-sap p0) ahi0
                           (avx512bw:u64.8-sap-ref lo-sap (+ p0 8)) alo1
                           (avx512bw:u64.8-sap-ref hi-sap (+ p0 8)) ahi1)))))
      (%from-radix52 arena lo-off arena hi-off (1+ prod52)
                     rp roff (+ an bn)))))


;;; Basecase & Recursive Multiplication / Squaring

(defun mpn-mul-basecase (rp roff ap aoff an bp boff bn)
  "Schoolbook RP[ROFF..+AN+BN) <- AP[AOFF..+AN) * BP[BOFF..+BN), AN >= BN > 0."
  (declare (type limb-array rp ap bp) (type limb-index roff aoff an boff bn))
  (setf (aref rp (+ roff an))
        (mpn-mul-1 rp roff ap aoff an (aref bp boff)))
  (loop for j of-type fixnum from 1 below bn
        do (setf (aref rp (+ roff an j))
                 (mpn-addmul-1 rp (+ roff j) ap aoff an (aref bp (+ boff j)))))
  nil)

(defun mpn-sqr-basecase (rp roff xp xoff n)
  "Symmetric schoolbook squaring RP[ROFF..+2*N) <- XP[XOFF..+N)^2, N > 0."
  (declare (type limb-array rp xp) (type limb-index roff xoff n))
  (setf (aref rp roff) 0
        (aref rp (+ roff (1- (* 2 n)))) 0)
  (when (> n 1)
    (setf (aref rp (+ roff n))
          (mpn-mul-1 rp (1+ roff) xp (1+ xoff) (1- n) (aref xp xoff)))
    (loop for i of-type fixnum from 1 below (1- n)
          for rem of-type limb-index = (- n (1+ i))
          do (setf (aref rp (+ roff i n))
                   (mpn-addmul-1 rp (+ roff (* 2 i) 1) xp (+ xoff (1+ i))
                                 rem (aref xp (+ xoff i)))))
    (setf (aref rp (+ roff (1- (* 2 n))))
          (mpn-lshift rp (1+ roff) rp (1+ roff) (- (* 2 n) 2) 1)))
  (let ((c 0))
    (declare (type bit c))
    (dotimes (i n)
      (let ((xi (aref xp (+ xoff i)))
            (ridx (+ roff (* 2 i))))
        (declare (type limb xi) (type limb-index ridx))
        (multiple-value-bind (hi lo) (sb-bignum:%multiply xi xi)
          (multiple-value-bind (s0 c0)
              (sb-bignum:%add-with-carry (aref rp ridx) lo c)
            (multiple-value-bind (s1 c1)
                (sb-bignum:%add-with-carry (aref rp (1+ ridx)) hi c0)
              (setf (aref rp ridx) s0
                    (aref rp (1+ ridx)) s1
                    c c1)))))))
  nil)

(defun mpn-mul-balanced (rp roff ap aoff an bp boff bn scratch soff)
  "Multiply AP[AOFF..+AN) * BP[BOFF..+BN) into RP[ROFF..+AN+BN), AN >= BN > 0,
assuming BN > ceiling(AN/2) for Toom-22 and > 2*ceiling(AN/3) for Toom-33."
  (declare (type limb-array rp ap bp scratch)
           (type limb-index roff aoff an boff bn soff))
  (let ((toom3-thresh (if +has-avx512ifma+
                          +ifma-toom3-mul-threshold+
                          +toom3-mul-threshold+))
        (kara-thresh (if +has-avx512ifma+
                         +ifma-karatsuba-mul-threshold+
                         +karatsuba-mul-threshold+)))
    (declare (type limb-index toom3-thresh kara-thresh))
    (cond
      ((<= bn 1)
       (if (zerop bn)
           (mpn-zero rp roff an)
           (setf (aref rp (+ roff an))
                 (mpn-mul-1 rp roff ap aoff an (aref bp boff)))))
      #+(and avx512ifma avx512vbmi avx512dq)
      ((and +has-avx512ifma+ +has-avx512dq+
            (eq +best-implementation+ :avx512)
            (>= bn +ntt-mul-threshold+))
       (mpn-mul-ntt rp roff ap aoff an bp boff bn scratch soff))
      ((and (>= bn toom3-thresh) (> bn (* 2 (ceiling an 3))))
       (mpn-toom33-mul rp roff ap aoff an bp boff bn scratch soff))
      ((and (>= bn kara-thresh) (> bn (ceiling an 2)))
       (mpn-toom22-mul rp roff ap aoff an bp boff bn scratch soff))
      #+avx512ifma
      ((and +has-avx512ifma+ (>= bn +ifma-mul-threshold+) (<= an 256))
       (mpn-mul-ifma rp roff ap aoff an bp boff bn scratch soff))
      (t
       (mpn-mul-basecase rp roff ap aoff an bp boff bn)))))

(defun mpn-sqr (rp roff xp xoff n scratch soff)
  "Square XP[XOFF..+N) into RP[ROFF..+2*N)."
  (declare (type limb-array rp xp scratch)
           (type limb-index roff xoff n soff))
  (let ((toom3-thresh (if +has-avx512ifma+
                          +ifma-toom3-sqr-threshold+
                          +toom3-sqr-threshold+))
        (kara-thresh (if +has-avx512ifma+
                         +ifma-karatsuba-sqr-threshold+
                         +karatsuba-sqr-threshold+)))
    (declare (type limb-index toom3-thresh kara-thresh))
    (cond
      ((zerop n) nil)
      ((= n 1)
       (let ((x (aref xp xoff)))
         (multiple-value-bind (hi lo) (sb-bignum:%multiply x x)
           (setf (aref rp roff) lo
                 (aref rp (1+ roff)) hi))))
      #+(and avx512ifma avx512vbmi avx512dq)
      ((and +has-avx512ifma+ +has-avx512dq+
            (eq +best-implementation+ :avx512)
            (>= n +ntt-sqr-threshold+))
       (mpn-sqr-ntt rp roff xp xoff n scratch soff))
      ((>= n toom3-thresh)
       (mpn-toom3-sqr rp roff xp xoff n scratch soff))
      ((>= n kara-thresh)
       (mpn-toom2-sqr rp roff xp xoff n scratch soff))
      #+avx512ifma
      ((and +has-avx512ifma+ (>= n 16) (<= n 256))
       (mpn-mul-ifma rp roff xp xoff n xp xoff n scratch soff))
      (t
       (mpn-sqr-basecase rp roff xp xoff n))))
  nil)

(defun %abs-diff (dp doff ap aoff an bp boff bn)
  "DP[DOFF..+AN) <- |AP[AOFF..+AN) - BP[BOFF..+BN)|, AN >= BN >= 0.
Returns NIL if AP >= BP, T if AP < BP."
  (declare (type limb-array dp ap bp)
           (type limb-index doff aoff an boff bn))
  (cond
    ((> an bn)
     (let ((top-nz nil))
       (loop for i of-type fixnum from bn below an
             when (plusp (aref ap (+ aoff i)))
               do (setf top-nz t) (return))
       (if top-nz
           (progn (mpn-sub dp doff ap aoff an bp boff bn) nil)
           (if (< (mpn-cmp ap aoff bp boff bn) 0)
               (progn (mpn-sub-n dp doff bp boff ap aoff bn)
                      (when (> an bn) (mpn-zero dp (+ doff bn) (- an bn)))
                      t)
               (progn (mpn-sub-n dp doff ap aoff bp boff bn)
                      (when (> an bn) (mpn-zero dp (+ doff bn) (- an bn)))
                      nil)))))
    ((= an bn)
     (if (< (mpn-cmp ap aoff bp boff bn) 0)
         (progn (mpn-sub-n dp doff bp boff ap aoff bn) t)
         (progn (mpn-sub-n dp doff ap aoff bp boff bn) nil)))
    (t
     (let ((top-nz nil))
       (loop for i of-type fixnum from an below bn
             when (plusp (aref bp (+ boff i)))
               do (setf top-nz t) (return))
       (if top-nz
           (progn (mpn-sub dp doff bp boff bn ap aoff an) t)
           (if (< (mpn-cmp ap aoff bp boff an) 0)
               (progn (mpn-sub-n dp doff bp boff ap aoff an) t)
               (progn (mpn-sub-n dp doff ap aoff bp boff an) nil)))))))

(defun mpn-toom22-mul (rp roff ap aoff an bp boff bn scratch soff)
  "Karatsuba multiply RP[ROFF..+AN+BN) <- AP * BP with AN >= BN >
ceiling(AN/2)."
  (declare (type limb-array rp ap bp scratch)
           (type limb-index roff aoff an boff bn soff))
  (let* ((s (ash an -1))
         (n (- an s))                   ; n = ceiling(an / 2), n >= s >= 1
         (tlen (- bn n))                ; tlen >= 1
         (daoff soff)
         (dboff (+ daoff n))
         (vm1off (+ dboff n))
         (sumoff (+ vm1off (* 2 n)))
         (next-soff (+ sumoff (1+ (* 2 n))))
         (aneg (%abs-diff scratch daoff ap aoff n ap (+ aoff n) s))
         (bneg (%abs-diff scratch dboff bp boff n bp (+ boff n) tlen))
         (vm1-neg (not (eq aneg bneg)))
         (inf-len (+ s tlen)))
    (declare (type limb-index s n tlen daoff dboff vm1off sumoff next-soff
                   inf-len))
    ;; |a0 - a1| * |b0 - b1| -> scratch[vm1off..+2n)
    (mpn-mul-balanced scratch vm1off scratch daoff n scratch dboff n
                      scratch next-soff)
    ;; v0 = a0 * b0 -> rp[roff..+2n)
    (mpn-mul-balanced rp roff ap aoff n bp boff n scratch next-soff)
    ;; vinf = a1 * b1 -> rp[roff+2n..+an+bn)
    (if (>= s tlen)
        (mpn-mul-balanced rp (+ roff (* 2 n)) ap (+ aoff n) s bp (+ boff n)
                          tlen
                          scratch next-soff)
        (mpn-mul-balanced rp (+ roff (* 2 n)) bp (+ boff n) tlen ap (+ aoff n)
                          s
                          scratch next-soff))
    ;; sum[0..2n] = v0 + vinf
    (setf (aref scratch (+ sumoff (* 2 n)))
          (mpn-add scratch sumoff rp roff (* 2 n) rp (+ roff (* 2 n)) inf-len))
    ;; middle = v0 + vinf - (a0 - a1)(b0 - b1)
    (if vm1-neg
        (incf (aref scratch (+ sumoff (* 2 n)))
              (mpn-add-n scratch sumoff scratch sumoff scratch vm1off (* 2 n)))
        (mpn-sub-1 scratch (+ sumoff (* 2 n)) scratch (+ sumoff (* 2 n)) 1
                   (mpn-sub-n scratch sumoff scratch sumoff scratch vm1off
                              (* 2 n))))
    ;; Add middle[0..2n] into rp[roff+n..roff+an+bn)
    (let* ((rem-len (+ n inf-len))
           (sum-len (if (zerop (aref scratch (+ sumoff (* 2 n))))
                        (* 2 n)
                        (1+ (* 2 n))))
           (cy (mpn-add rp (+ roff n) rp (+ roff n) rem-len
                        scratch sumoff sum-len)))
      (declare (ignore cy))))
  nil)

(defun mpn-toom2-sqr (rp roff xp xoff n scratch soff)
  "Karatsuba square RP[ROFF..+2*N) <- XP[XOFF..+N)^2."
  (declare (type limb-array rp xp scratch)
           (type limb-index roff xoff n soff))
  (let* ((s (ash n -1))
         (lo (- n s))
         (doff soff)
         (vm1off (+ doff lo))
         (sumoff (+ vm1off (* 2 lo)))
         (next-soff (+ sumoff (1+ (* 2 lo)))))
    (declare (type limb-index s lo doff vm1off sumoff next-soff))
    (%abs-diff scratch doff xp xoff lo xp (+ xoff lo) s)
    (mpn-sqr scratch vm1off scratch doff lo scratch next-soff)
    (mpn-sqr rp roff xp xoff lo scratch next-soff)
    (mpn-sqr rp (+ roff (* 2 lo)) xp (+ xoff lo) s scratch next-soff)
    (setf (aref scratch (+ sumoff (* 2 lo)))
          (mpn-add scratch sumoff rp roff (* 2 lo) rp (+ roff (* 2 lo))
                   (* 2 s)))
    (let ((b (mpn-sub-n scratch sumoff scratch sumoff scratch vm1off
                        (* 2 lo))))
      (decf (aref scratch (+ sumoff (* 2 lo))) b))
    (let ((sum-len (if (zerop (aref scratch (+ sumoff (* 2 lo))))
                       (* 2 lo)
                       (1+ (* 2 lo)))))
      (mpn-add rp (+ roff lo) rp (+ roff lo) (+ lo (* 2 s))
               scratch sumoff sum-len)))
  nil)

(defun %eval-toom3-operand (ap aoff len n p1off pm1off p2off scratch)
  "Evaluate A(x) = a0 + a1*x + a2*x^2 at 1, -1, 2 into (N+1)-limb slots in
SCRATCH.  Returns T if A(-1) < 0, NIL otherwise."
  (declare (type limb-array ap scratch)
           (type limb-index aoff len n p1off pm1off p2off))
  (let* ((s (- len (* 2 n)))
         (a0 aoff)
         (a1 (+ aoff n))
         (a2 (+ aoff (* 2 n)))
         (tp p2off))
    (declare (type limb-index s a0 a1 a2 tp))
    ;; tp[0..n] = a0 + a2
    (setf (aref scratch (+ tp n))
          (mpn-add scratch tp ap a0 n ap a2 s))
    ;; p1 = (a0 + a2) + a1 (length n+1)
    (setf (aref scratch (+ p1off n))
          (+ (aref scratch (+ tp n))
             (mpn-add-n scratch p1off scratch tp ap a1 n)))
    ;; pm1 = |(a0 + a2) - a1| (length n+1)
    (let ((neg nil))
      (cond ((plusp (aref scratch (+ tp n)))
             (setf (aref scratch (+ pm1off n))
                   (- (aref scratch (+ tp n))
                      (mpn-sub-n scratch pm1off scratch tp ap a1 n)))
             (setf neg nil))
            ((< (mpn-cmp scratch tp ap a1 n) 0)
             (mpn-sub-n scratch pm1off ap a1 scratch tp n)
             (setf (aref scratch (+ pm1off n)) 0)
             (setf neg t))
            (t
             (mpn-sub-n scratch pm1off scratch tp ap a1 n)
             (setf (aref scratch (+ pm1off n)) 0)
             (setf neg nil)))
      ;; p2 = a0 + 2*a1 + 4*a2: build a1 + 2*a2 in p2, *2 + a0!
      (when (< s n)
        (mpn-zero scratch (+ p2off s) (- (1+ n) s)))
      (setf (aref scratch (+ p2off s))
            (mpn-lshift scratch p2off ap a2 s 1))
      (incf (aref scratch (+ p2off n))
            (mpn-add-n scratch p2off scratch p2off ap a1 n))
      (let ((c2 (mpn-lshift scratch p2off scratch p2off (1+ n) 1)))
        (declare (ignore c2))
        (incf (aref scratch (+ p2off n))
              (mpn-add-n scratch p2off scratch p2off ap a0 n)))
      neg)))

(defun %toom3-interpolate-and-store (rp roff total-len n v1off vm1off v2off
                                     vm1-neg scratch tmp-off)
  "Finish Toom-3 interpolation assuming RP[ROFF..+2*N) holds v0 and
RP[ROFF+4*N..+TOTAL-LEN) holds vinf, and add c1, c2, c3 at offsets N, 2N, 3N."
  (declare (type limb-array rp scratch)
           (type limb-index roff total-len n v1off vm1off v2off tmp-off))
  (let* ((wlen (+ (* 2 n) 2))
         (vinf-len (- total-len (* 4 n)))
         (w1off tmp-off)
         (w2off (+ w1off wlen))
         (c3off (+ w2off wlen))
         (c1off (+ c3off wlen))
         (c2off (+ c1off wlen)))
    (declare (type limb-index wlen vinf-len w1off w2off c3off c1off c2off))
    ;; w1 = (v1 - v(-1)) / 2;  w2 = (v1 + v(-1)) / 2 - v0
    (cond (vm1-neg
           (mpn-add-n scratch w1off scratch v1off scratch vm1off wlen)
           (mpn-sub-n scratch w2off scratch v1off scratch vm1off wlen))
          (t
           (mpn-sub-n scratch w1off scratch v1off scratch vm1off wlen)
           (mpn-add-n scratch w2off scratch v1off scratch vm1off wlen)))
    (mpn-rshift scratch w1off scratch w1off wlen 1)
    (mpn-rshift scratch w2off scratch w2off wlen 1)
    ;; w2 -= v0 (2n limbs)
    (mpn-sub scratch w2off scratch w2off wlen rp roff (* 2 n))
    ;; c3_tmp = (v2 - v0) / 2 - w1 - 2*w2  (= 3*c3 + 6*c4)
    (mpn-sub scratch c3off scratch v2off wlen rp roff (* 2 n))
    (mpn-rshift scratch c3off scratch c3off wlen 1)
    (mpn-sub-n scratch c3off scratch c3off scratch w1off wlen)
    ;; Subtract 2*w2 (reuse c2off temporarily for 2*w2)
    (mpn-lshift scratch c2off scratch w2off wlen 1)
    (mpn-sub-n scratch c3off scratch c3off scratch c2off wlen)
    ;; c3 = c3_tmp / 3 - 2*c4
    (%divexact-by3 scratch c3off scratch c3off wlen)
    (when (plusp vinf-len)
      ;; reuse c2off for 2*vinf (vinf-len <= 2n < wlen)
      (let ((c2v (mpn-lshift scratch c2off rp (+ roff (* 4 n)) vinf-len 1)))
        (setf (aref scratch (+ c2off vinf-len)) c2v)
        (mpn-sub scratch c3off scratch c3off wlen scratch c2off
                 (1+ vinf-len))))
    ;; c1 = w1 - c3
    (mpn-sub-n scratch c1off scratch w1off scratch c3off wlen)
    ;; c2 = w2 - c4
    (mpn-copy scratch c2off scratch w2off wlen)
    (when (plusp vinf-len)
      (mpn-sub scratch c2off scratch c2off wlen rp (+ roff (* 4 n)) vinf-len))
    ;; Add c1 at +n, c2 at +2n, c3 at +3n
    (flet ((add-coeff (coff rel-off)
             (let ((eff (mpn-normalize scratch coff wlen)))
               (when (plusp eff)
                 (mpn-add rp (+ roff rel-off)
                          rp (+ roff rel-off) (- total-len rel-off)
                          scratch coff eff)))))
      (add-coeff c1off n)
      (add-coeff c2off (* 2 n))
      (add-coeff c3off (* 3 n)))))

(defun mpn-toom33-mul (rp roff ap aoff an bp boff bn scratch soff)
  "Toom-3 multiply RP[ROFF..+AN+BN) <- AP * BP with AN >= BN > 2*ceiling(AN/3)."
  (declare (type limb-array rp ap bp scratch)
           (type limb-index roff aoff an boff bn soff))
  (let* ((n (ceiling an 3))
         (np1 (1+ n))
         (wlen (+ (* 2 n) 2))
         (ap1 soff)
         (am1 (+ ap1 np1))
         (ap2 (+ am1 np1))
         (bp1 (+ ap2 np1))
         (bm1 (+ bp1 np1))
         (bp2 (+ bm1 np1))
         (v1off (+ bp2 np1))
         (vm1off (+ v1off wlen))
         (v2off (+ vm1off wlen))
         (tmpoff (+ v2off wlen))
         (next-soff (+ tmpoff (* 5 wlen)))
         (aneg (%eval-toom3-operand ap aoff an n ap1 am1 ap2 scratch))
         (bneg (%eval-toom3-operand bp boff bn n bp1 bm1 bp2 scratch))
         (vm1-neg (not (eq aneg bneg)))
         (sa (- an (* 2 n)))
         (sb (- bn (* 2 n))))
    (declare (type limb-index n np1 wlen ap1 am1 ap2 bp1 bm1 bp2
                   v1off vm1off v2off tmpoff next-soff sa sb))
    ;; v0 = a0 * b0 -> rp[roff..+2n)
    (mpn-mul-balanced rp roff ap aoff n bp boff n scratch next-soff)
    ;; vinf = a2 * b2 -> rp[roff+4n..+an+bn)
    (if (>= sa sb)
        (mpn-mul-balanced rp (+ roff (* 4 n))
                          ap (+ aoff (* 2 n)) sa
                          bp (+ boff (* 2 n)) sb
                          scratch next-soff)
        (mpn-mul-balanced rp (+ roff (* 4 n))
                          bp (+ boff (* 2 n)) sb
                          ap (+ aoff (* 2 n)) sa
                          scratch next-soff))
    ;; Clear gap rp[roff+2n..+4n) before adding c1, c2, c3
    (mpn-zero rp (+ roff (* 2 n)) (* 2 n))
    ;; Evaluate v1, vm1, v2 ((n+1)x(n+1) each)
    (mpn-mul-balanced scratch v1off scratch ap1 np1 scratch bp1 np1
                      scratch next-soff)
    (mpn-mul-balanced scratch vm1off scratch am1 np1 scratch bm1 np1
                      scratch next-soff)
    (mpn-mul-balanced scratch v2off scratch ap2 np1 scratch bp2 np1
                      scratch next-soff)
    (%toom3-interpolate-and-store rp roff (+ an bn) n v1off vm1off v2off
                                  vm1-neg scratch tmpoff))
  nil)

(defun mpn-toom3-sqr (rp roff xp xoff len scratch soff)
  "Toom-3 squaring RP[ROFF..+2*LEN) <- XP[XOFF..+LEN)^2."
  (declare (type limb-array rp xp scratch)
           (type limb-index roff xoff len soff))
  (let* ((n (ceiling len 3))
         (np1 (1+ n))
         (wlen (+ (* 2 n) 2))
         (xp1 soff)
         (xm1 (+ xp1 np1))
         (xp2 (+ xm1 np1))
         (v1off (+ xp2 np1))
         (vm1off (+ v1off wlen))
         (v2off (+ vm1off wlen))
         (tmpoff (+ v2off wlen))
         (next-soff (+ tmpoff (* 5 wlen)))
         (s (- len (* 2 n))))
    (declare (type limb-index n np1 wlen xp1 xm1 xp2 v1off vm1off v2off
                   tmpoff next-soff s))
    (%eval-toom3-operand xp xoff len n xp1 xm1 xp2 scratch)
    (mpn-sqr rp roff xp xoff n scratch next-soff)
    (mpn-sqr rp (+ roff (* 4 n)) xp (+ xoff (* 2 n)) s scratch next-soff)
    (mpn-zero rp (+ roff (* 2 n)) (* 2 n))
    (mpn-sqr scratch v1off scratch xp1 np1 scratch next-soff)
    (mpn-sqr scratch vm1off scratch xm1 np1 scratch next-soff)
    (mpn-sqr scratch v2off scratch xp2 np1 scratch next-soff)
    (%toom3-interpolate-and-store rp roff (* 2 len) n v1off vm1off v2off
                                  nil scratch tmpoff))
  nil)

(defun mpn-mul (rp roff ap aoff an bp boff bn scratch soff)
  "General multiply RP[ROFF..+AN+BN) <- AP[AOFF..+AN) * BP[BOFF..+BN),
requiring AN >= BN >= 0."
  (declare (type limb-array rp ap bp scratch)
           (type limb-index roff aoff an boff bn soff))
  (cond
    ((zerop bn)
     (mpn-zero rp roff an))
    ((= bn 1)
     (setf (aref rp (+ roff an))
           (mpn-mul-1 rp roff ap aoff an (aref bp boff))))
    #+(and avx512ifma avx512vbmi avx512dq)
    ((and +has-avx512ifma+ +has-avx512dq+
          (eq +best-implementation+ :avx512)
          (>= bn +ntt-mul-threshold+)
          (>= (* 8 bn) an))
     (mpn-mul-ntt rp roff ap aoff an bp boff bn scratch soff))
    ((> bn (ceiling an 2))
     (mpn-mul-balanced rp roff ap aoff an bp boff bn scratch soff))
    (t
     ;; Unbalanced: multiply chunks of size BN of AP by BP, accumulating into
     ;; RP.
     (let* ((chunk bn)
            (tpoff soff)
            (next-soff (+ soff (* 2 bn) 4)))
       (declare (type limb-index chunk tpoff next-soff))
       (mpn-mul-balanced rp roff ap aoff chunk bp boff bn scratch next-soff)
       (loop with pos of-type limb-index = chunk
             while (< pos an)
             do (let ((take (min chunk (- an pos))))
                  (declare (type limb-index take))
                  ;; Recurse via mpn-mul when take < chunk so unbalanced tails
                  ;; never fall back below Toom-22 into IFMA/schoolbook.
                  (mpn-mul scratch tpoff bp boff bn
                           ap (+ aoff pos) take
                           scratch next-soff)
                  (let ((c (mpn-add-n rp (+ roff pos)
                                      rp (+ roff pos)
                                      scratch tpoff bn)))
                    (mpn-add-1 rp (+ roff pos bn)
                               scratch (+ tpoff bn) take c))
                  (incf pos take))))))
  nil)


;;; Division: Moller-Granlund preinverted 1-limb, 3-by-2, SBPI1, and DCPI1

(defun mpn-invert-limb (d)
  "Return (VALUES INV REM) for floor((2^128 - 1) / D) - 2^64, D >= 2^63."
  (declare (type limb d))
  (sb-bignum:%bigfloor (logxor d +limb-mask+) +limb-mask+ d))

(defun mpn-invert-pi1 (d1 d0)
  "Compute floor((2^192 - 1) / (D1*2^64 + D0)) - 2^64 for D1 >= 2^63."
  (declare (type limb d1 d0))
  ;; Rare <= 2-step bignum adjustment executed once per powtab level.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (v rem1) (mpn-invert-limb d1)
    (declare (type limb v rem1))
    (loop with rem = (+ (ash rem1 64) +limb-mask+)
          with vd0 = (+ (* v d0) (ash d0 64))
          while (> vd0 rem)
          do (decf v)
             (incf rem (+ (ash d1 64) d0)))
    v))

(defun mpn-udiv-qrnnd-preinv (nh nl d dinv)
  "Return (VALUES Q R) = (NH*2^64 + NL) div/mod D for NH < D, D >= 2^63."
  (declare (type limb nh nl d dinv))
  (multiple-value-bind (mh ml) (sb-bignum:%multiply nh dinv)
    (declare (type limb mh ml))
    (multiple-value-bind (ql cy) (sb-bignum:%add-with-carry ml nl 0)
      (let* ((qh (ldb (byte 64 0) (+ mh nh cy 1)))
             (r (ldb (byte 64 0) (- nl (ldb (byte 64 0) (* qh d))))))
        (declare (type limb qh r))
        (when (> r ql)
          (setf qh (ldb (byte 64 0) (- qh 1))
                r (ldb (byte 64 0) (+ r d))))
        (when (>= r d)
          (incf qh)
          (setf r (ldb (byte 64 0) (- r d))))
        (values qh r)))))

(defun mpn-udiv-qr-3by2 (u2 u1 u0 d1 d0 dinv)
  "Return (VALUES Q R1 R0) = (U2*B^2 + U1*B + U0) div/mod (D1*B + D0)
for (U2, U1) < (D1, D0), D1 >= 2^63."
  (declare (type limb u2 u1 u0 d1 d0 dinv))
  (multiple-value-bind (q1 q0) (sb-bignum:%multiply u2 dinv)
    (declare (type limb q1 q0))
    (multiple-value-bind (s0 c0) (sb-bignum:%add-with-carry q0 u1 0)
      (setf q0 s0
            q1 (ldb (byte 64 0) (+ q1 u2 c0))))
    (let ((r1 (ldb (byte 64 0) (- u1 (ldb (byte 64 0) (* q1 d1)))))
          (r0 0))
      (declare (type limb r1 r0))
      (multiple-value-bind (dlo cb1) (sb-bignum:%subtract-with-borrow u0 d0 1)
        (multiple-value-bind (dhi cb2)
            (sb-bignum:%subtract-with-borrow r1 d1 cb1)
          (declare (ignore cb2))
          (setf r0 dlo r1 dhi)))
      (multiple-value-bind (t1 t0) (sb-bignum:%multiply q1 d0)
        (multiple-value-bind (dlo cb1)
            (sb-bignum:%subtract-with-borrow r0 t0 1)
          (multiple-value-bind (dhi cb2)
              (sb-bignum:%subtract-with-borrow r1 t1 cb1)
            (declare (ignore cb2))
            (setf r0 dlo r1 dhi))))
      (setf q1 (ldb (byte 64 0) (+ q1 1)))
      (when (>= r1 q0)
        (setf q1 (ldb (byte 64 0) (- q1 1)))
        (multiple-value-bind (slo c1) (sb-bignum:%add-with-carry r0 d0 0)
          (multiple-value-bind (shi c2) (sb-bignum:%add-with-carry r1 d1 c1)
            (declare (ignore c2))
            (setf r0 slo r1 shi))))
      (when (or (> r1 d1) (and (= r1 d1) (>= r0 d0)))
        (setf q1 (ldb (byte 64 0) (+ q1 1)))
        (multiple-value-bind (dlo cb1)
            (sb-bignum:%subtract-with-borrow r0 d0 1)
          (multiple-value-bind (dhi cb2)
              (sb-bignum:%subtract-with-borrow r1 d1 cb1)
            (declare (ignore cb2))
            (setf r0 dlo r1 dhi))))
      (values q1 r1 r0))))

(defun mpn-divrem-1-preinv (qp qoff up uoff un d-norm cnt dinv)
  "Divide UP[UOFF..+UN) by unnormalized divisor D = D-NORM >> CNT, writing
quotient into QP[QOFF..+UN) (aliasing QP = UP supported) and returning the
unnormalized remainder < D."
  (declare (type limb-array qp up)
           (type limb-index qoff uoff un)
           (type limb d-norm dinv)
           (type (integer 0 63) cnt))
  (when (zerop un)
    (return-from mpn-divrem-1-preinv 0))
  (let* ((top (aref up (+ uoff (1- un))))
         (tnc (- 64 cnt))
         (r (if (zerop cnt) 0 (ash top (- tnc)))))
    (declare (type limb top r) (type (integer 1 64) tnc))
    (when (= r 0)
      (when (and (= un 1) (< (ldb (byte 64 0) (ash top cnt)) d-norm))
        (setf (aref qp qoff) 0)
        (return-from mpn-divrem-1-preinv top)))
    (loop for i of-type fixnum from (1- un) downto 0
          for cur of-type limb = (aref up (+ uoff i))
          for prev of-type limb = (if (plusp i) (aref up (+ uoff (1- i))) 0)
          for nl of-type limb = (if (zerop cnt)
                                    cur
                                    (logior (ldb (byte 64 0) (ash cur cnt))
                                            (ash prev (- tnc))))
          do (multiple-value-bind (q next-r)
                 (mpn-udiv-qrnnd-preinv r nl d-norm dinv)
               (setf (aref qp (+ qoff i)) q
                     r next-r)))
    (ash r (- cnt))))

(defun mpn-sbpi1-div-qr (qp qoff np noff nn dp doff dn dinv)
  "Schoolbook division with 2-limb inverse.  Requires NN >= DN >= 2 and
DP[DOFF+DN-1] >= 2^63.  Writes quotient into QP[QOFF..+NN-DN), leaves
remainder in NP[NOFF..+DN), and returns top quotient limb QH (0 or 1)."
  (declare (type limb-array qp np dp)
           (type limb-index qoff noff nn doff dn)
           (type limb dinv))
  (let* ((qn (- nn dn))
         (d1 (aref dp (+ doff (- dn 1))))
         (d0 (aref dp (+ doff (- dn 2))))
         (qh 0))
    (declare (type limb-index qn) (type limb d1 d0) (type bit qh))
    (when (>= (mpn-cmp np (+ noff qn) dp doff dn) 0)
      (mpn-sub-n np (+ noff qn) np (+ noff qn) dp doff dn)
      (setf qh 1))
    (loop for j of-type fixnum from (1- qn) downto 0
          for npj of-type limb-index = (+ noff j)
          for u2 of-type limb = (aref np (+ npj dn))
          for u1 of-type limb = (aref np (+ npj (1- dn)))
          for u0 of-type limb = (aref np (+ npj (- dn 2)))
          do (if (and (= u2 d1) (= u1 d0))
                 (let ((q +limb-mask+)
                       (b (mpn-submul-1 np npj dp doff dn +limb-mask+)))
                   (declare (type limb q b))
                   (when (> b u2)
                     (decf q)
                     (mpn-add-n np npj np npj dp doff dn))
                   (setf (aref np (+ npj dn)) 0
                         (aref qp (+ qoff j)) q))
                 (multiple-value-bind (q r1 r0)
                     (mpn-udiv-qr-3by2 u2 u1 u0 d1 d0 dinv)
                   (declare (type limb q r1 r0))
                   (let ((b (if (> dn 2)
                                (mpn-submul-1 np npj dp doff (- dn 2) q)
                                0)))
                     (declare (type limb b))
                     (multiple-value-bind (dlo cb1)
                         (sb-bignum:%subtract-with-borrow r0 b 1)
                       (multiple-value-bind (dhi cb2)
                           (sb-bignum:%subtract-with-borrow r1 0 cb1)
                         (setf (aref np (+ npj (- dn 2))) dlo
                               (aref np (+ npj (1- dn))) dhi
                               (aref np (+ npj dn)) 0)
                         (when (zerop cb2)
                           (setf q (ldb (byte 64 0) (- q 1)))
                           (mpn-add-n np npj np npj dp doff dn))))
                     (setf (aref qp (+ qoff j)) q)))))
    qh))

(declaim (notinline mpn-addmul-1 mpn-submul-1))

(declaim (inline %dcpi1-take-product))
(defun %dcpi1-take-product (np at high dp doff n high-n carry qp qat qn
                            scratch soff)
  "Subtract the product in SCRATCH from the N limbs at AT of NP.  With a CARRY
of the quotient also subtract HIGH-N limbs of DP at HIGH.  Then add DP back
until the remainder is not negative, taking one from the QN quotient limbs at
QAT of QP each time."
  (declare (type limb-array np dp qp scratch)
           (type limb-index at high doff n high-n qat qn soff)
           (type bit carry))
  (let ((borrow (mpn-sub-n np at np at scratch soff n)))
    (declare (type (integer 0 3) borrow))
    (when (plusp carry)
      (let ((b2 (mpn-sub-n np high np high dp doff high-n)))
        (declare (type bit b2))
        (setf borrow (+ borrow b2))))
    ;; At most once or twice.
    (loop while (plusp borrow)
          do (decf borrow (mpn-add-n np at np at dp doff n))
             (mpn-sub-1 qp qat qp qat qn 1))))

(defun mpn-dcpi1-div-qr-n (qp qoff np noff dp doff n dinv scratch soff)
  "Divide NP[NOFF..+2*N) by DP[DOFF..+N), requiring N >= 2, DP normalized,
and NP[NOFF+N..+2*N) < DP[DOFF..+N).  Writes N-limb quotient to QP[QOFF..+N),
leaves remainder in NP[NOFF..+N), and returns carry bit (0)."
  (declare (type limb-array qp np dp scratch)
           (type limb-index qoff noff doff n soff)
           (type limb dinv))
  (when (< n +dc-div-qr-threshold+)
    (return-from mpn-dcpi1-div-qr-n
      (mpn-sbpi1-div-qr qp qoff np noff (* 2 n) dp doff n dinv)))
  (let* ((lo (ash n -1))
         (hi (- n lo))
         (next-soff (+ soff n 4)))
    (declare (type limb-index lo hi next-soff))
    ;; 1. Compute high HI quotient limbs using top 2*HI of NP and top HI of DP.
    (let ((qh (mpn-dcpi1-div-qr-n qp (+ qoff lo)
                                  np (+ noff (* 2 lo))
                                  dp (+ doff lo) hi dinv
                                  scratch next-soff)))
      (declare (type bit qh))
      ;; Subtract Q_hi * dp[0..lo) -> scratch[soff..+n) from np[noff+lo..+n)
      (if (>= hi lo)
          (mpn-mul-balanced scratch soff qp (+ qoff lo) hi dp doff lo
                            scratch next-soff)
          (mpn-mul-balanced scratch soff dp doff lo qp (+ qoff lo) hi
                            scratch next-soff))
      ;; Take the product off the middle and top limbs.
      (%dcpi1-take-product np (+ noff lo) (+ noff n) dp doff n lo qh
                           qp (+ qoff lo) hi scratch soff))
    ;; 2. Compute low LO quotient limbs using top 2*LO of remaining NP[0..lo+n)
    ;;    (which is np[noff+hi..noff+hi+2*lo)) and top LO of DP (dp[doff+hi..)).
    (let ((q0h (if (>= lo +dc-div-qr-threshold+)
                   (mpn-dcpi1-div-qr-n qp qoff
                                       np (+ noff hi)
                                       dp (+ doff hi) lo dinv
                                       scratch next-soff)
                   (if (>= lo 2)
                       (mpn-sbpi1-div-qr qp qoff
                                         np (+ noff hi) (* 2 lo)
                                         dp (+ doff hi) lo dinv)
                       ;; N is at least 16 here, so LO is at least 8 and we
                       ;; never get to this branch.
                       0))))
      (declare (type bit q0h))
      ;; Multiply Q_lo (lo) * dp[0..hi) -> scratch[soff..+n)
      (if (>= hi lo)
          (mpn-mul-balanced scratch soff dp doff hi qp qoff lo
                            scratch next-soff)
          (mpn-mul-balanced scratch soff qp qoff lo dp doff hi
                            scratch next-soff))
      (%dcpi1-take-product np noff (+ noff lo) dp doff n hi q0h
                           qp qoff lo scratch soff)))
  0)

(defun mpn-dcpi1-div-qr (qp qoff np noff nn dp doff dn dinv scratch soff)
  "General preinverted division QP[QOFF..+NN-DN), NP[NOFF..+DN) <-
NP[NOFF..+NN) div/mod DP[DOFF..+DN).  Requires NN >= DN >= 2, DP normalized.
Returns top quotient limb QH (0 or 1)."
  (declare (type limb-array qp np dp scratch)
           (type limb-index qoff noff nn doff dn soff)
           (type limb dinv))
  (when (or (< dn +dc-div-qr-threshold+) (< (- nn dn) +dc-div-qr-threshold+))
    (return-from mpn-dcpi1-div-qr
      (mpn-sbpi1-div-qr qp qoff np noff nn dp doff dn dinv)))
  (let* ((qn (- nn dn))
         (qh 0))
    (declare (type limb-index qn) (type bit qh))
    ;; Ensure top DN limbs of NP are < DP
    (when (>= (mpn-cmp np (+ noff qn) dp doff dn) 0)
      (mpn-sub-n np (+ noff qn) np (+ noff qn) dp doff dn)
      (setf qh 1))
    ;; Step down from the top in chunks of DN limbs while QN is at least DN.
    (loop while (>= qn dn)
          do (decf qn dn)
             (mpn-dcpi1-div-qr-n qp (+ qoff qn)
                                 np (+ noff qn)
                                 dp doff dn dinv scratch soff))
    ;; Remaining QN < DN quotient limbs: divide (QN + DN) by DN
    (when (plusp qn)
      (if (< qn +dc-div-qr-threshold+)
          (mpn-sbpi1-div-qr qp qoff np noff (+ qn dn) dp doff dn dinv)
          ;; Divide top 2*QN limbs by top QN limbs of DP, then adjust by
          ;; DP[0..DN-QN).
          (let* ((k (- dn qn))
                 (next-soff (+ soff dn 4))
                 (cy (mpn-dcpi1-div-qr-n qp qoff
                                         np (+ noff k)
                                         dp (+ doff k) qn dinv
                                         scratch next-soff)))
            (declare (type limb-index k next-soff) (type bit cy))
            (if (>= k qn)
                (mpn-mul-balanced scratch soff dp doff k qp qoff qn
                                  scratch next-soff)
                (mpn-mul-balanced scratch soff qp qoff qn dp doff k
                                  scratch next-soff))
            (let ((b (mpn-sub-n np noff np noff scratch soff dn)))
              (declare (type (integer 0 3) b))
              (when (plusp cy)
                (incf b (mpn-sub-n np (+ noff qn) np (+ noff qn) dp doff k)))
              (loop while (plusp b)
                    do (decf b (mpn-add-n np noff np noff dp doff dn))
                       (when (plusp (mpn-sub-1 qp qoff qp qoff qn 1))
                         (decf cy)))))))
    qh))

(defun mpn-div-qr-unnorm (qp qoff np noff nn dp-norm cnt dinv dn scratch soff)
  "Divide unnormalized NP[NOFF..+NN) by normalized DP-NORM[0..DN) (= DP << CNT)
with 2-limb inverse DINV.  Requires NN >= DN >= 1 and CNT in 0..63.
Writes quotient to QP[QOFF..] (up to NN - DN + 1 limbs), leaves unnormalized
remainder in NP[NOFF..+DN), and returns (VALUES QN RN)."
  (declare (type limb-array qp np dp-norm scratch)
           (type limb-index qoff noff nn dn soff)
           (type (integer 0 63) cnt)
           (type limb dinv))
  (when (< nn dn)
    (return-from mpn-div-qr-unnorm (values 0 (mpn-normalize np noff nn))))
  (when (= dn 1)
    (let ((r (mpn-divrem-1-preinv qp qoff np noff nn (aref dp-norm 0) cnt
                                  dinv)))
      (setf (aref np noff) r)
      (return-from mpn-div-qr-unnorm
        (values (mpn-normalize qp qoff nn) (if (zerop r) 0 1)))))
  (let* ((carry (if (plusp cnt) (mpn-lshift np noff np noff nn cnt) 0))
         (un (if (plusp carry)
                 (progn (setf (aref np (+ noff nn)) carry) (1+ nn))
                 nn))
         (qn (- un dn))
         (qh (mpn-dcpi1-div-qr qp qoff np noff un dp-norm 0 dn dinv scratch
                               soff)))
    (declare (type limb carry) (type limb-index un qn) (type bit qh))
    (setf (aref qp (+ qoff qn)) qh)
    (when (plusp cnt)
      (mpn-rshift np noff np noff dn cnt))
    (values (mpn-normalize qp qoff (1+ qn))
            (mpn-normalize np noff dn))))

;;; mpn.cl ends here

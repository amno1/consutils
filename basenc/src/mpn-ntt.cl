;;; mpn-ntt.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received copies of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; 2-prime AVX-512 IFMA Number Theoretic Transform (NTT) multiplier and
;;; squarer over 32-bit chunks (2 per 64-bit limb).
;;;
;;; Primes (< 2^50, supporting sizes up to K = 2^28 chunks = 512 MiB input):
;;;   p1 = 1125871452684289 = 4194198 * 2^28 + 1  (g1 = 7)
;;;   p2 = 1125872257990657 = 4194201 * 2^28 + 1  (g2 = 5)
;;;
;;; Forward passes use DIF (natural -> bit-reversed) with Shoup modular
;;; multiplication (52-bit radix via VPMADD52HUQ/LUQ), pointwise uses 52-bit
;;; Montgomery multiplication, and inverse passes use DIT (bit-reversed ->
;;; natural) folded with K^-1 * 2^52 scaling into the Garner CRT pass.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))

(defstruct (ntt-precomp (:copier nil))
  (k 0 :type limb-index :read-only t)
  (log-len 0 :type (integer 3 25) :read-only t)
  (hat1 +empty-limb-array+ :type limb-array :read-only t)
  (hat2 +empty-limb-array+ :type limb-array :read-only t))

#+(and avx512ifma avx512vbmi avx512dq)
(progn
  (defconstant +ntt-p1+ 1125871452684289)
  (defconstant +ntt-p1-pinv+ 1125871452684287)
  (defconstant +ntt-g1+ 7)

  (defconstant +ntt-p2+ 1125872257990657)
  (defconstant +ntt-p2-pinv+ 1125872257990655)
  (defconstant +ntt-g2+ 5)

  (defconstant +ntt-inv-p1-p2+ 1398067)
  (defconstant +ntt-inv-p1-p2-sh+ 5592405)

  (defconstant +ntt-max-log+ 26)
  (defconstant +ntt-l2-block+ 4096)

  (sb-ext:define-load-time-global +ntt-perm-2+
    (bytes->u8.64 (lambda (i)
                    (multiple-value-bind (lane b) (floor i 8)
                      (+ (* 8 (logxor lane 2)) b)))))

  (sb-ext:define-load-time-global +ntt-perm-1+
    (bytes->u8.64 (lambda (i)
                    (multiple-value-bind (lane b) (floor i 8)
                      (+ (* 8 (logxor lane 1)) b)))))

  (declaim (type avx512bw:u8.64 +ntt-perm-2+ +ntt-perm-1+))

  (defun %ntt-mod-mul (a b p)
    (declare (type limb a b p))
    (rem (* a b) p))

  (defun %ntt-mod-pow (base exp p)
    (declare (type limb base exp p))
    (loop with res of-type limb = 1
          with b of-type limb = (rem base p)
          with e of-type limb = exp
          while (plusp e)
          do (when (oddp e)
               (setf res (%ntt-mod-mul res b p)))
             (setf b (%ntt-mod-mul b b p)
                   e (ash e -1))
          finally (return res)))

  (defun %ntt-shoup-factor (w p)
    (declare (type limb w p))
    (floor (ash w 52) p))

  (defstruct (ntt-prime-cache (:copier nil))
    (prime 0 :type limb :read-only t)
    (pinv 0 :type limb :read-only t)
    (g 0 :type limb :read-only t)
    (cnt 0 :type (integer 0 63) :read-only t)
    (pnorm 0 :type limb :read-only t)
    (dinv 0 :type limb :read-only t)
    (fwd-w (make-array +ntt-max-log+ :initial-element nil) :type simple-vector)
    (fwd-wsh (make-array +ntt-max-log+ :initial-element nil)
             :type simple-vector)
    (inv-w (make-array +ntt-max-log+ :initial-element nil) :type simple-vector)
    (inv-wsh (make-array +ntt-max-log+ :initial-element nil)
             :type simple-vector)
    (inv-k-mont (make-array (1+ +ntt-max-log+) :element-type 'limb
                            :initial-element 0)
     :type limb-array)
    (inv-k-mont-sh (make-array (1+ +ntt-max-log+) :element-type 'limb
                               :initial-element 0)
     :type limb-array))

  (defun %make-ntt-prime-cache (prime pinv g)
    (declare (type limb prime pinv g))
    (let* ((cnt (- 64 (integer-length prime)))
           (pnorm (the limb (ash prime cnt)))
           (dinv (mpn-invert-limb pnorm))
           (c (make-ntt-prime-cache :prime prime :pinv pinv :g g
                                    :cnt cnt :pnorm pnorm :dinv dinv))
           (r2 (rem (ash 1 52) prime)))
      (dotimes (m (1+ +ntt-max-log+))
        (let* ((k (ash 1 m))
               (invk (%ntt-mod-pow k (- prime 2) prime))
               (val (%ntt-mod-mul invk r2 prime)))
          (setf (aref (ntt-prime-cache-inv-k-mont c) m) val
                (aref (ntt-prime-cache-inv-k-mont-sh c) m)
                (%ntt-shoup-factor val prime))))
      c))

  (sb-ext:define-load-time-global *ntt-cache-1*
      (%make-ntt-prime-cache +ntt-p1+ +ntt-p1-pinv+ +ntt-g1+))

  (sb-ext:define-load-time-global *ntt-cache-2*
      (%make-ntt-prime-cache +ntt-p2+ +ntt-p2-pinv+ +ntt-g2+))

  (declaim (type ntt-prime-cache *ntt-cache-1* *ntt-cache-2*))

  (macrolet ((reduce-2p (x vp2)
               `(avx512bw:u64.8-min ,x (avx512bw:u64.8- ,x ,vp2)))
             (reduce-p (x vp)
               `(avx512bw:u64.8-min ,x (avx512bw:u64.8- ,x ,vp)))
             (sub-2p (a b vp2)
               (let ((d (gensym "D")))
                 `(let ((,d (avx512bw:u64.8- ,a ,b)))
                    (avx512bw:u64.8-min ,d (avx512bw:u64.8+ ,d ,vp2)))))
             (shoup-mul (u w wsh vp zero vmask52)
               (let ((q (gensym "Q"))
                     (lo (gensym "LO"))
                     (qp (gensym "QP")))
                 `(let* ((,q (avx512ifma:u64.8-madd52hi ,zero ,u ,wsh))
                         (,lo (avx512ifma:u64.8-madd52lo ,zero ,u ,w))
                         (,qp (avx512ifma:u64.8-madd52lo ,zero ,q ,vp)))
                    (avx512bw:u64.8-and (avx512bw:u64.8- ,lo ,qp) ,vmask52))))
             (mont-mul (a b vp vpinv zero)
               (let ((lo (gensym "LO"))
                     (hi (gensym "HI"))
                     (q (gensym "Q"))
                     (c (gensym "C")))
                 `(let* ((,lo (avx512ifma:u64.8-madd52lo ,zero ,a ,b))
                         (,hi (avx512ifma:u64.8-madd52hi ,zero ,a ,b))
                         (,q (avx512ifma:u64.8-madd52lo ,zero ,lo ,vpinv))
                         (,c (avx512bw:u64.8-shiftr
                              (avx512ifma:u64.8-madd52lo ,lo ,q ,vp) 52)))
                    (avx512ifma:u64.8-madd52hi (avx512bw:u64.8+ ,hi ,c) ,q
                                               ,vp))))
             (blend-lanes (mask-bits a-even b-odd zero)
               `(the avx512bw:u64.8
                     (avx512bw:u64.8-masked-or
                      (avx512bw:m64.8 ,mask-bits) ,b-odd ,a-even ,zero))))

    (defun %ntt-fill-twiddles-scalar (fw fwsh half p w-step)
      "Fill FW[0..HALF) with the powers of W-STEP modulo P and FWSH with their
Shoup factors, one element at a time."
      (declare (type limb-array fw fwsh)
               (type limb-index half)
               (type limb p w-step)
               (sb-ext:muffle-conditions sb-ext:compiler-note))
      (let ((cur 1))
        (declare (type limb cur))
        (dotimes (j half)
          (setf (aref fw j) cur
                (aref fwsh j) (%ntt-shoup-factor cur p)
                cur (%ntt-mod-mul cur w-step p)))))

    (defun %ntt-fill-twiddles-vec (fw half p w-step)
      "Fill FW[0..HALF) with the powers of W-STEP modulo P: the first eight one
by one, the rest eight at a time with the IFMA Shoup product."
      (declare (type limb-array fw)
               (type limb-index half)
               (type limb p w-step)
               (sb-ext:muffle-conditions sb-ext:compiler-note))
      (let ((cur 1))
        (declare (type limb cur))
        (dotimes (j 8)
          (setf (aref fw j) cur
                cur (%ntt-mod-mul cur w-step p)))
        (let* ((w8 cur)
               (w8sh (%ntt-shoup-factor w8 p))
               (vp (avx512bw:u64.8 p))
               (vw8 (avx512bw:u64.8 w8))
               (vw8sh (avx512bw:u64.8 w8sh))
               (zero (avx512bw:u64.8 0))
               (vmask52 (avx512bw:u64.8 +limb52-mask+)))
          (declare (type limb w8 w8sh))
          (sb-sys:with-pinned-objects (fw)
            (loop with fsap = (sb-sys:vector-sap fw)
                  for j of-type limb-index from 8 below half by 8
                  for prev = (avx512bw:u64.8-sap-ref fsap (- j 8))
                  do (setf (avx512bw:u64.8-sap-ref fsap j)
                           (reduce-p (shoup-mul prev vw8 vw8sh vp zero vmask52)
                                     vp)))))))

    (defun %ntt-fill-shoup-factors (fw fwsh half pnorm dinv sh-shift)
      "Fill FWSH[0..HALF) with the Shoup factors of FW[0..HALF), in O(1) per
element and without bignums: (w * 2^52) / p = ((w << SH-SHIFT) * 2^64) / PNORM."
      (declare (type limb-array fw fwsh)
               (type limb-index half)
               (type limb pnorm dinv)
               (type (integer 0 12) sh-shift)
               (sb-ext:muffle-conditions sb-ext:compiler-note))
      (dotimes (j half)
        (let ((w (aref fw j)))
          (declare (type limb w))
          (multiple-value-bind (q r)
              (mpn-udiv-qrnnd-preinv
               (the limb (ash (the (unsigned-byte 50) w) sh-shift))
               0 pnorm dinv)
            (declare (ignore r))
            (setf (aref fwsh j) q)))))

    (defun %ntt-fill-inverse-twiddles (fw fwsh iw iwsh half p)
      "Fill IW and IWSH with the inverse twiddles, using w^-j = p - w^(HALF-j)
modulo P for 0 < j < HALF."
      (declare (type limb-array fw fwsh iw iwsh)
               (type limb-index half)
               (type limb p)
               (sb-ext:muffle-conditions sb-ext:compiler-note))
      (setf (aref iw 0) 1
            (aref iwsh 0) (aref fwsh 0))
      (loop for j of-type limb-index from 1 below half
            for rev of-type limb-index = (- half j)
            do (setf (aref iw j) (the limb (- p (aref fw rev)))
                     (aref iwsh j)
                     (the limb (- +limb52-mask+ (aref fwsh rev))))))

    (defun %ntt-repeat-twiddles (half fw fwsh iw iwsh)
      "Repeat the HALF twiddles of each array to fill its first eight slots."
      (declare (type limb-index half)
               (type limb-array fw fwsh iw iwsh))
      (loop for j from half below 8
            do (let ((src (logand j (1- half))))
                 (setf (aref fw j) (aref fw src)
                       (aref fwsh j) (aref fwsh src)
                       (aref iw j) (aref iw src)
                       (aref iwsh j) (aref iwsh src)))))

    (defun %ntt-ensure-stage (cache stage)
      "Ensure stage STAGE (half = 2^STAGE) twiddle arrays exist in CACHE."
      ;; This runs once per stage.  The 64-bit limbs are boxed at the full
      ;; calls to the modular helpers.
      (declare (type ntt-prime-cache cache)
               (type (integer 1 25) stage)
               (sb-ext:muffle-conditions sb-ext:compiler-note))
      (let ((fwd (ntt-prime-cache-fwd-w cache)))
        (when (svref fwd stage)
          (return-from %ntt-ensure-stage))
        (let* ((p (ntt-prime-cache-prime cache))
               (sh-shift (- 52 (- 64 (ntt-prime-cache-cnt cache))))
               (half (ash 1 stage))
               (len (ash half 1))
               (w-step (%ntt-mod-pow (ntt-prime-cache-g cache)
                                     (floor (1- p) len) p))
               (vec-len (max 8 half))
               (fw (make-array vec-len :element-type 'limb :initial-element 0))
               (fwsh (make-array vec-len :element-type 'limb
                                         :initial-element 0))
               (iw (make-array vec-len :element-type 'limb :initial-element 0))
               (iwsh (make-array vec-len :element-type 'limb
                                         :initial-element 0)))
          (declare (type limb p w-step)
                   (type (integer 0 12) sh-shift)
                   (type limb-index half len vec-len))
          (cond
            ((< half 8)
             (%ntt-fill-twiddles-scalar fw fwsh half p w-step)
             (%ntt-fill-inverse-twiddles fw fwsh iw iwsh half p)
             (%ntt-repeat-twiddles half fw fwsh iw iwsh))
            (t
             (%ntt-fill-twiddles-vec fw half p w-step)
             (%ntt-fill-shoup-factors fw fwsh half
                                      (ntt-prime-cache-pnorm cache)
                                      (ntt-prime-cache-dinv cache) sh-shift)
             (%ntt-fill-inverse-twiddles fw fwsh iw iwsh half p)))
          (setf (svref (ntt-prime-cache-fwd-wsh cache) stage) fwsh
                (svref (ntt-prime-cache-inv-w cache) stage) iw
                (svref (ntt-prime-cache-inv-wsh cache) stage) iwsh)
          (sb-thread:barrier (:write))
          (setf (svref fwd stage) fw)))
      nil)

    (%ntt-ensure-stage *ntt-cache-1* 1)
    (%ntt-ensure-stage *ntt-cache-1* 2)
    (%ntt-ensure-stage *ntt-cache-2* 1)
    (%ntt-ensure-stage *ntt-cache-2* 2)

    (declaim (inline %ntt-dif-stage-vec %ntt-dif-radix4-vec %ntt-dif-sub8
                     %ntt-dit-stage-vec %ntt-dit-radix4-vec %ntt-dit-sub8))

    (defun %ntt-dif-stage-vec (buf-sap start total-len stage vp vp2 w wsh)
      "Run one DIF radix-2 stage (HALF = 2^STAGE >= 8) on [START,
START+TOTAL-LEN)."
      (declare (type sb-sys:system-area-pointer buf-sap)
               (type limb-index start total-len)
               (type (integer 3 25) stage)
               (type avx512bw:u64.8 vp vp2)
               (type limb-array w wsh))
      (let* ((half (ash 1 stage))
             (step (ash half 1))
             (zero (avx512bw:u64.8 0))
             (vmask52 (avx512bw:u64.8 +limb52-mask+))
             (end (+ start total-len)))
        (declare (type limb-index half step end))
        (sb-sys:with-pinned-objects (w wsh)
          (loop with w-sap = (sb-sys:vector-sap w)
                with wsh-sap = (sb-sys:vector-sap wsh)
                for blk of-type limb-index from start below end by step
                do (loop for j of-type limb-index from 0 below half by 8
                         for off0 of-type limb-index = (+ blk j)
                         for off1 of-type limb-index = (+ blk half j)
                         do (let* ((a (avx512bw:u64.8-sap-ref buf-sap off0))
                                   (b (avx512bw:u64.8-sap-ref buf-sap off1))
                                   (wv (avx512bw:u64.8-sap-ref w-sap j))
                                   (wshv (avx512bw:u64.8-sap-ref wsh-sap j))
                                   (sum (reduce-2p (avx512bw:u64.8+ a b) vp2))
                                   (diff (avx512bw:u64.8-
                                          (avx512bw:u64.8+ a vp2) b))
                                   (prod (shoup-mul diff wv wshv vp zero
                                                    vmask52)))
                              (setf (avx512bw:u64.8-sap-ref buf-sap off0) sum
                                    (avx512bw:u64.8-sap-ref buf-sap off1)
                                    prod)))))))

    (defun %ntt-dif-radix4-vec
        (buf-sap start total-len stage-hi vp vp2 w2 w2sh w1 w1sh)
      "Fused DIF radix-4 pass combining STAGE-HI (half = 2*Q) and STAGE-HI - 1
(half = Q >= 8)."
      (declare (type sb-sys:system-area-pointer buf-sap)
               (type limb-index start total-len)
               (type (integer 4 25) stage-hi)
               (type avx512bw:u64.8 vp vp2)
               (type limb-array w2 w2sh w1 w1sh))
      (let* ((q (ash 1 (1- stage-hi)))
             (q2 (ash q 1))
             (q3 (+ q2 q))
             (step (ash q 2))
             (zero (avx512bw:u64.8 0))
             (vmask52 (avx512bw:u64.8 +limb52-mask+))
             (end (+ start total-len)))
        (declare (type limb-index q q2 q3 step end))
        (sb-sys:with-pinned-objects (w2 w2sh w1 w1sh)
          (loop with w2-sap = (sb-sys:vector-sap w2)
                with w2sh-sap = (sb-sys:vector-sap w2sh)
                with w1-sap = (sb-sys:vector-sap w1)
                with w1sh-sap = (sb-sys:vector-sap w1sh)
                for blk of-type limb-index from start below end by step
                do (loop for j of-type limb-index from 0 below q by 8
                         for i0 of-type limb-index = (+ blk j)
                         for i1 of-type limb-index = (+ blk q j)
                         for i2 of-type limb-index = (+ blk q2 j)
                         for i3 of-type limb-index = (+ blk q3 j)
                         for qj of-type limb-index = (+ q j)
                         do (let* ((a0 (avx512bw:u64.8-sap-ref buf-sap i0))
                                   (a1 (avx512bw:u64.8-sap-ref buf-sap i1))
                                   (a2 (avx512bw:u64.8-sap-ref buf-sap i2))
                                   (a3 (avx512bw:u64.8-sap-ref buf-sap i3))
                                   (w20 (avx512bw:u64.8-sap-ref w2-sap j))
                                   (w20sh (avx512bw:u64.8-sap-ref w2sh-sap j))
                                   (w21 (avx512bw:u64.8-sap-ref w2-sap qj))
                                   (w21sh (avx512bw:u64.8-sap-ref w2sh-sap qj))
                                   (w1v (avx512bw:u64.8-sap-ref w1-sap j))
                                   (w1shv (avx512bw:u64.8-sap-ref w1sh-sap j))
                                   ;; Top stage (2*q):
                                   (t0 (reduce-2p (avx512bw:u64.8+ a0 a2) vp2))
                                   (t1 (reduce-2p (avx512bw:u64.8+ a1 a3) vp2))
                                   (d02 (avx512bw:u64.8-
                                         (avx512bw:u64.8+ a0 vp2) a2))
                                   (d13 (avx512bw:u64.8-
                                         (avx512bw:u64.8+ a1 vp2) a3))
                                   (t2 (shoup-mul d02 w20 w20sh vp zero
                                                  vmask52))
                                   (t3 (shoup-mul d13 w21 w21sh vp zero
                                                  vmask52))
                                   ;; Bottom stage (q):
                                   (b0 (reduce-2p (avx512bw:u64.8+ t0 t1) vp2))
                                   (dt01 (avx512bw:u64.8-
                                          (avx512bw:u64.8+ t0 vp2) t1))
                                   (b1 (shoup-mul dt01 w1v w1shv vp zero
                                                  vmask52))
                                   (b2 (reduce-2p (avx512bw:u64.8+ t2 t3) vp2))
                                   (dt23 (avx512bw:u64.8-
                                          (avx512bw:u64.8+ t2 vp2) t3))
                                   (b3 (shoup-mul dt23 w1v w1shv vp zero
                                                  vmask52)))
                              (setf (avx512bw:u64.8-sap-ref buf-sap i0) b0
                                    (avx512bw:u64.8-sap-ref buf-sap i1) b1
                                    (avx512bw:u64.8-sap-ref buf-sap i2) b2
                                    (avx512bw:u64.8-sap-ref buf-sap i3)
                                    b3)))))))

    (defun %ntt-dif-sub8 (buf-sap start total-len vp vp2 w4 w4sh w2 w2sh)
      "Fused DIF stages HALF = 4, 2, 1 across [START, START+TOTAL-LEN) in ZMM."
      (declare (type sb-sys:system-area-pointer buf-sap)
               (type limb-index start total-len)
               (type avx512bw:u64.8 vp vp2 w4 w4sh w2 w2sh))
      (let ((zero (avx512bw:u64.8 0))
            (vmask52 (avx512bw:u64.8 +limb52-mask+))
            (p2 (the avx512bw:u8.64 +ntt-perm-2+))
            (p1 (the avx512bw:u8.64 +ntt-perm-1+))
            (end (+ start total-len)))
        (declare (type limb-index end))
        (loop for i of-type limb-index from start below end by 8
              do (let* ((x (avx512bw:u64.8-sap-ref buf-sap i))
                        ;; Stage half = 4: pairs (0..3, 4..7)
                        (y4 (avx512f:u64.8-alignr x x 4))
                        (s4 (reduce-2p (avx512bw:u64.8+ x y4) vp2))
                        (d4 (avx512bw:u64.8- (avx512bw:u64.8+ y4 vp2) x))
                        (m4 (shoup-mul d4 w4 w4sh vp zero vmask52))
                        (x2 (blend-lanes #x0F s4 m4 zero))
                        ;; Stage half = 2: pairs (0,1 vs 2,3) and (4,5 vs 6,7)
                        (y2 (avx512bw:u64.8!
                             (avx512vbmi:u8.64-permute p2
                                                       (avx512bw:u8.64! x2))))
                        (s2 (reduce-2p (avx512bw:u64.8+ x2 y2) vp2))
                        (d2 (avx512bw:u64.8- (avx512bw:u64.8+ y2 vp2) x2))
                        (m2 (shoup-mul d2 w2 w2sh vp zero vmask52))
                        (x1 (blend-lanes #x33 s2 m2 zero))
                        ;; Stage half = 1: pairs (0,1), (2,3), (4,5), (6,7),
                        ;; w0 = 1
                        (y1 (avx512bw:u64.8!
                             (avx512vbmi:u8.64-permute p1
                                                       (avx512bw:u8.64! x1))))
                        (s1 (reduce-2p (avx512bw:u64.8+ x1 y1) vp2))
                        (d1 (sub-2p y1 x1 vp2)))
                   (setf (avx512bw:u64.8-sap-ref buf-sap i)
                         (blend-lanes #x55 s1 d1 zero))))))

    (defun %ntt-dif (buf buf-len cache log-len)
      "In-place DIF forward NTT of length 2^LOG-LEN (>= 8) on BUF."
      (declare (type limb-array buf)
               (type limb-index buf-len)
               (type ntt-prime-cache cache)
               (type (integer 3 25) log-len)
               (ignore buf-len))
      (dotimes (s log-len)
        (when (>= s 3) (%ntt-ensure-stage cache s)))
      (let* ((p (the (unsigned-byte 52) (ntt-prime-cache-prime cache)))
             (p2 (the (unsigned-byte 53) (ash p 1)))
             (fw (ntt-prime-cache-fwd-w cache))
             (fwsh (ntt-prime-cache-fwd-wsh cache)))
        (sb-sys:with-pinned-objects (buf)
          (let ((buf-sap (sb-sys:vector-sap buf)))
            (labels ((dif-l2 (start len lg)
                       (declare (type limb-index start len)
                                (type (integer 3 25) lg))
                       (let ((vp (avx512bw:u64.8 p))
                             (vp2 (avx512bw:u64.8 p2))
                             (w4 (avx512bw:u64.8-aref
                                  (the limb-array (svref fw 2)) 0))
                             (w4sh (avx512bw:u64.8-aref
                                    (the limb-array (svref fwsh 2)) 0))
                             (w2 (avx512bw:u64.8-aref
                                  (the limb-array (svref fw 1)) 0))
                             (w2sh (avx512bw:u64.8-aref
                                    (the limb-array (svref fwsh 1)) 0)))
                         (let ((s (1- lg)))
                           (declare (type fixnum s))
                           (loop while (>= s 4)
                                 do (%ntt-dif-radix4-vec
                                     buf-sap start len s vp vp2
                                     (the limb-array (svref fw s))
                                     (the limb-array (svref fwsh s))
                                     (the limb-array (svref fw (1- s)))
                                     (the limb-array (svref fwsh (1- s))))
                                    (decf s 2))
                           (when (= s 3)
                             (%ntt-dif-stage-vec
                              buf-sap start len 3 vp vp2
                              (the limb-array (svref fw 3))
                              (the limb-array (svref fwsh 3)))))
                         (%ntt-dif-sub8 buf-sap start len vp vp2
                                        w4 w4sh w2 w2sh)))
                     (rec (start len lg)
                       (declare (type limb-index start len)
                                (type (integer 3 25) lg))
                       (cond
                         ((<= len +ntt-l2-block+)
                          (dif-l2 start len lg))
                         ((>= len (* 4 +ntt-l2-block+))
                          (let ((q (ash len -2))
                                (s (1- lg))
                                (vp (avx512bw:u64.8 p))
                                (vp2 (avx512bw:u64.8 p2)))
                            (%ntt-dif-radix4-vec
                             buf-sap start len s vp vp2
                             (the limb-array (svref fw s))
                             (the limb-array (svref fwsh s))
                             (the limb-array (svref fw (1- s)))
                             (the limb-array (svref fwsh (1- s))))
                            (let ((s2 (- lg 2)))
                              (rec start q s2)
                              (rec (+ start q) q s2)
                              (rec (+ start (* 2 q)) q s2)
                              (rec (+ start (* 3 q)) q s2))))
                         (t
                          (let ((half (ash len -1))
                                (s (1- lg))
                                (vp (avx512bw:u64.8 p))
                                (vp2 (avx512bw:u64.8 p2)))
                            (%ntt-dif-stage-vec
                             buf-sap start len s vp vp2
                             (the limb-array (svref fw s))
                             (the limb-array (svref fwsh s)))
                            (rec start half s)
                            (rec (+ start half) half s))))))
              (rec 0 (ash 1 log-len) log-len))))))

    (defun %ntt-dit-stage-vec (buf-sap start total-len stage vp vp2 iw iwsh)
      "Run one DIT radix-2 stage (HALF = 2^STAGE >= 8) on [START,
START+TOTAL-LEN)."
      (declare (type sb-sys:system-area-pointer buf-sap)
               (type limb-index start total-len)
               (type (integer 3 25) stage)
               (type avx512bw:u64.8 vp vp2)
               (type limb-array iw iwsh))
      (let* ((half (ash 1 stage))
             (step (ash half 1))
             (zero (avx512bw:u64.8 0))
             (vmask52 (avx512bw:u64.8 +limb52-mask+))
             (end (+ start total-len)))
        (declare (type limb-index half step end))
        (sb-sys:with-pinned-objects (iw iwsh)
          (loop with iw-sap = (sb-sys:vector-sap iw)
                with iwsh-sap = (sb-sys:vector-sap iwsh)
                for blk of-type limb-index from start below end by step
                do (loop for j of-type limb-index from 0 below half by 8
                         for off0 of-type limb-index = (+ blk j)
                         for off1 of-type limb-index = (+ blk half j)
                         do (let* ((a (avx512bw:u64.8-sap-ref buf-sap off0))
                                   (b (avx512bw:u64.8-sap-ref buf-sap off1))
                                   (wv (avx512bw:u64.8-sap-ref iw-sap j))
                                   (wshv (avx512bw:u64.8-sap-ref iwsh-sap j))
                                   (bw (shoup-mul b wv wshv vp zero vmask52))
                                   (u (reduce-2p (avx512bw:u64.8+ a bw) vp2))
                                   (v (sub-2p a bw vp2)))
                              (setf (avx512bw:u64.8-sap-ref buf-sap off0) u
                                    (avx512bw:u64.8-sap-ref buf-sap off1)
                                    v)))))))

    (defun %ntt-dit-radix4-vec (buf-sap start total-len stage-lo vp vp2
                                iw1 iw1sh iw2 iw2sh)
      "Fused DIT radix-4 pass combining STAGE-LO (half = Q >= 8) and
STAGE-LO + 1 (half = 2*Q)."
      (declare (type sb-sys:system-area-pointer buf-sap)
               (type limb-index start total-len)
               (type (integer 3 24) stage-lo)
               (type avx512bw:u64.8 vp vp2)
               (type limb-array iw1 iw1sh iw2 iw2sh))
      (let* ((q (ash 1 stage-lo))
             (q2 (ash q 1))
             (q3 (+ q2 q))
             (step (ash q 2))
             (zero (avx512bw:u64.8 0))
             (vmask52 (avx512bw:u64.8 +limb52-mask+))
             (end (+ start total-len)))
        (declare (type limb-index q q2 q3 step end))
        (sb-sys:with-pinned-objects (iw1 iw1sh iw2 iw2sh)
          (loop with iw1-sap = (sb-sys:vector-sap iw1)
                with iw1sh-sap = (sb-sys:vector-sap iw1sh)
                with iw2-sap = (sb-sys:vector-sap iw2)
                with iw2sh-sap = (sb-sys:vector-sap iw2sh)
                for blk of-type limb-index from start below end by step
                do (loop for j of-type limb-index from 0 below q by 8
                         for i0 of-type limb-index = (+ blk j)
                         for i1 of-type limb-index = (+ blk q j)
                         for i2 of-type limb-index = (+ blk q2 j)
                         for i3 of-type limb-index = (+ blk q3 j)
                         for qj of-type limb-index = (+ q j)
                         do (let* ((a0 (avx512bw:u64.8-sap-ref buf-sap i0))
                                   (a1 (avx512bw:u64.8-sap-ref buf-sap i1))
                                   (a2 (avx512bw:u64.8-sap-ref buf-sap i2))
                                   (a3 (avx512bw:u64.8-sap-ref buf-sap i3))
                                   (w1v (avx512bw:u64.8-sap-ref iw1-sap j))
                                   (w1shv (avx512bw:u64.8-sap-ref iw1sh-sap j))
                                   (w20 (avx512bw:u64.8-sap-ref iw2-sap j))
                                   (w20sh (avx512bw:u64.8-sap-ref iw2sh-sap j))
                                   (w21 (avx512bw:u64.8-sap-ref iw2-sap qj))
                                   (w21sh (avx512bw:u64.8-sap-ref iw2sh-sap
                                                                  qj))
                                   ;; Bottom stage (q):
                                   (u1 (shoup-mul a1 w1v w1shv vp zero
                                                  vmask52))
                                   (t0 (reduce-2p (avx512bw:u64.8+ a0 u1) vp2))
                                   (t1 (sub-2p a0 u1 vp2))
                                   (u3 (shoup-mul a3 w1v w1shv vp zero
                                                  vmask52))
                                   (t2 (reduce-2p (avx512bw:u64.8+ a2 u3) vp2))
                                   (t3 (sub-2p a2 u3 vp2))
                                   ;; Top stage (2*q):
                                   (v2 (shoup-mul t2 w20 w20sh vp zero
                                                  vmask52))
                                   (b0 (reduce-2p (avx512bw:u64.8+ t0 v2) vp2))
                                   (b2 (sub-2p t0 v2 vp2))
                                   (v3 (shoup-mul t3 w21 w21sh vp zero
                                                  vmask52))
                                   (b1 (reduce-2p (avx512bw:u64.8+ t1 v3) vp2))
                                   (b3 (sub-2p t1 v3 vp2)))
                              (setf (avx512bw:u64.8-sap-ref buf-sap i0) b0
                                    (avx512bw:u64.8-sap-ref buf-sap i1) b1
                                    (avx512bw:u64.8-sap-ref buf-sap i2) b2
                                    (avx512bw:u64.8-sap-ref buf-sap i3)
                                    b3)))))))

    (defun %ntt-dit-sub8 (buf-sap start total-len vp vp2 iw2 iw2sh iw4 iw4sh)
      "Fused DIT stages HALF = 1, 2, 4 across [START, START+TOTAL-LEN) in ZMM."
      (declare (type sb-sys:system-area-pointer buf-sap)
               (type limb-index start total-len)
               (type avx512bw:u64.8 vp vp2 iw2 iw2sh iw4 iw4sh))
      (let ((zero (avx512bw:u64.8 0))
            (vmask52 (avx512bw:u64.8 +limb52-mask+))
            (p1 (the avx512bw:u8.64 +ntt-perm-1+))
            (p2 (the avx512bw:u8.64 +ntt-perm-2+))
            (end (+ start total-len)))
        (declare (type limb-index end))
        (loop for i of-type limb-index from start below end by 8
              do (let* ((x (avx512bw:u64.8-sap-ref buf-sap i))
                        ;; Stage half = 1: w0 = 1
                        (y1 (avx512bw:u64.8!
                             (avx512vbmi:u8.64-permute p1
                                                       (avx512bw:u8.64! x))))
                        (s1 (reduce-2p (avx512bw:u64.8+ x y1) vp2))
                        (d1 (sub-2p y1 x vp2))
                        (x2 (blend-lanes #x55 s1 d1 zero))
                        ;; Stage half = 2: scale lanes 2,3,6,7
                        ;; (#xCC -> keep #x33)
                        (m2 (shoup-mul x2 iw2 iw2sh vp zero vmask52))
                        (t2 (blend-lanes #x33 x2 m2 zero))
                        (y2 (avx512bw:u64.8!
                             (avx512vbmi:u8.64-permute p2
                                                       (avx512bw:u8.64! t2))))
                        (s2 (reduce-2p (avx512bw:u64.8+ t2 y2) vp2))
                        (d2 (sub-2p y2 t2 vp2))
                        (x4 (blend-lanes #x33 s2 d2 zero))
                        ;; Stage half = 4: scale lanes 4..7 (#xF0 -> keep #x0F)
                        (m4 (shoup-mul x4 iw4 iw4sh vp zero vmask52))
                        (t4 (blend-lanes #x0F x4 m4 zero))
                        (y4 (avx512f:u64.8-alignr t4 t4 4))
                        (s4 (reduce-2p (avx512bw:u64.8+ t4 y4) vp2))
                        (d4 (sub-2p y4 t4 vp2)))
                   (setf (avx512bw:u64.8-sap-ref buf-sap i)
                         (blend-lanes #x0F s4 d4 zero))))))

    (defun %ntt-dit (buf buf-len cache log-len)
      "In-place DIT inverse NTT of length 2^LOG-LEN (>= 8) on BUF (unscaled)."
      (declare (type limb-array buf)
               (type limb-index buf-len)
               (type ntt-prime-cache cache)
               (type (integer 3 25) log-len)
               (ignore buf-len))
      (let* ((p (the (unsigned-byte 52) (ntt-prime-cache-prime cache)))
             (p2 (the (unsigned-byte 53) (ash p 1)))
             (iw (ntt-prime-cache-inv-w cache))
             (iwsh (ntt-prime-cache-inv-wsh cache)))
        (sb-sys:with-pinned-objects (buf)
          (let ((buf-sap (sb-sys:vector-sap buf)))
            (labels ((dit-l2 (start len lg)
                       (declare (type limb-index start len)
                                (type (integer 3 25) lg))
                       (let ((vp (avx512bw:u64.8 p))
                             (vp2 (avx512bw:u64.8 p2))
                             (iw2 (avx512bw:u64.8-aref
                                   (the limb-array (svref iw 1)) 0))
                             (iw2sh (avx512bw:u64.8-aref
                                     (the limb-array (svref iwsh 1)) 0))
                             (iw4 (avx512bw:u64.8-aref
                                   (the limb-array (svref iw 2)) 0))
                             (iw4sh (avx512bw:u64.8-aref
                                     (the limb-array (svref iwsh 2)) 0)))
                         (%ntt-dit-sub8 buf-sap start len vp vp2
                                        iw2 iw2sh iw4 iw4sh)
                         (let ((s 3))
                           (declare (type fixnum s))
                           (loop while (<= (1+ s) (1- lg))
                                 do (%ntt-dit-radix4-vec
                                     buf-sap start len s vp vp2
                                     (the limb-array (svref iw s))
                                     (the limb-array (svref iwsh s))
                                     (the limb-array (svref iw (1+ s)))
                                     (the limb-array (svref iwsh (1+ s))))
                                    (incf s 2))
                           (when (< s lg)
                             (%ntt-dit-stage-vec
                              buf-sap start len s vp vp2
                              (the limb-array (svref iw s))
                              (the limb-array (svref iwsh s)))))))
                     (rec (start len lg)
                       (declare (type limb-index start len)
                                (type (integer 3 25) lg))
                       (cond
                         ((<= len +ntt-l2-block+)
                          (dit-l2 start len lg))
                         ((>= len (* 4 +ntt-l2-block+))
                          (let ((q (ash len -2))
                                (s2 (- lg 2)))
                            (rec start q s2)
                            (rec (+ start q) q s2)
                            (rec (+ start (* 2 q)) q s2)
                            (rec (+ start (* 3 q)) q s2)
                            (let ((vp (avx512bw:u64.8 p))
                                  (vp2 (avx512bw:u64.8 p2)))
                              (%ntt-dit-radix4-vec
                               buf-sap start len s2 vp vp2
                               (the limb-array (svref iw s2))
                               (the limb-array (svref iwsh s2))
                               (the limb-array (svref iw (1+ s2)))
                               (the limb-array (svref iwsh (1+ s2)))))))
                         (t
                          (let ((half (ash len -1))
                                (s (1- lg)))
                            (rec start half s)
                            (rec (+ start half) half s)
                            (let ((vp (avx512bw:u64.8 p))
                                  (vp2 (avx512bw:u64.8 p2)))
                              (%ntt-dit-stage-vec
                               buf-sap start len s vp vp2
                               (the limb-array (svref iw s))
                               (the limb-array (svref iwsh s)))))))))
              (rec 0 (ash 1 log-len) log-len))))))

    (defun %ntt-pointwise-mont (a b n cache)
      "A[0..N) <- A[0..N) * B[0..N) * 2^-52 mod P (kept in [0, 2*P))."
      (declare (type limb-array a b)
               (type limb-index n)
               (type ntt-prime-cache cache))
      (let ((vp (avx512bw:u64.8 (ntt-prime-cache-prime cache)))
            (vpinv (avx512bw:u64.8 (ntt-prime-cache-pinv cache)))
            (zero (avx512bw:u64.8 0)))
        (sb-sys:with-pinned-objects (a b)
          (loop with a-sap = (sb-sys:vector-sap a)
                with b-sap = (sb-sys:vector-sap b)
                for i of-type limb-index from 0 below n by 8
                do (let ((va (avx512bw:u64.8-sap-ref a-sap i))
                         (vb (avx512bw:u64.8-sap-ref b-sap i)))
                     (setf (avx512bw:u64.8-sap-ref a-sap i)
                           (mont-mul va vb vp vpinv zero)))))))

    (defun %ntt-pointwise-sqr-mont (a n cache)
      "A[0..N) <- A[0..N)^2 * 2^-52 mod P (kept in [0, 2*P))."
      (declare (type limb-array a)
               (type limb-index n)
               (type ntt-prime-cache cache))
      (let ((vp (avx512bw:u64.8 (ntt-prime-cache-prime cache)))
            (vpinv (avx512bw:u64.8 (ntt-prime-cache-pinv cache)))
            (zero (avx512bw:u64.8 0)))
        (sb-sys:with-pinned-objects (a)
          (loop with a-sap = (sb-sys:vector-sap a)
                for i of-type limb-index from 0 below n by 8
                do (let ((va (avx512bw:u64.8-sap-ref a-sap i)))
                     (setf (avx512bw:u64.8-sap-ref a-sap i)
                           (mont-mul va va vp vpinv zero)))))))

    (defun %ntt-load-limbs-u32 (src soff nlimbs dst k)
      "Unpack SRC[SOFF..+NLIMBS) into 2*NLIMBS 32-bit chunks in DST[0..K),
zero-padding [2*NLIMBS..K)."
      (declare (type limb-array src dst)
               (type limb-index soff nlimbs k))
      (let* ((chunks (* 2 nlimbs))
             (vec-end (logandc2 chunks 7)))
        (declare (type limb-index chunks vec-end))
        (when (plusp vec-end)
          (sb-sys:with-pinned-objects (src dst)
            (loop with s-sap = (sb-sys:sap+ (sb-sys:vector-sap src) (* 8 soff))
                  with d-sap = (sb-sys:vector-sap dst)
                  for i of-type limb-index from 0 below vec-end by 8
                  do (setf (avx512bw:u64.8-sap-ref d-sap i)
                           (avx512ifma:u64.8-from-u32.8
                            (avx512bw:u32.8-sap-ref s-sap i))))))
        (loop for c of-type limb-index from vec-end below chunks by 2
              for sidx of-type limb-index = (+ soff (ash c -1))
              for v of-type limb = (aref src sidx)
              do (setf (aref dst c) (logand v #xffffffff)
                       (aref dst (1+ c)) (ash v -32)))
        (fill dst 0 :start chunks :end k))
      nil)

    (defun %ntt-crt-scale (c1 c2 n-chunks log-len)
      "Scale C1 by K^-1*2^52 mod P1 and C2 by K^-1*2^52 mod P2, then run Garner
CRT so C1[i] <- x1 < P1 and C2[i] <- k < P2 with exact coeff = x1 + k*P1."
      (declare (type limb-array c1 c2)
               (type limb-index n-chunks)
               (type (integer 3 25) log-len))
      (let* ((vp1 (avx512bw:u64.8 +ntt-p1+))
             (vp2 (avx512bw:u64.8 +ntt-p2+))
             (v-invk1 (avx512bw:u64.8 (aref (ntt-prime-cache-inv-k-mont
                                             *ntt-cache-1*) log-len)))
             (v-invk1sh (avx512bw:u64.8 (aref (ntt-prime-cache-inv-k-mont-sh
                                               *ntt-cache-1*) log-len)))
             (v-invk2 (avx512bw:u64.8 (aref (ntt-prime-cache-inv-k-mont
                                             *ntt-cache-2*) log-len)))
             (v-invk2sh (avx512bw:u64.8 (aref (ntt-prime-cache-inv-k-mont-sh
                                               *ntt-cache-2*) log-len)))
             (v-invp12 (avx512bw:u64.8 +ntt-inv-p1-p2+))
             (v-invp12sh (avx512bw:u64.8 +ntt-inv-p1-p2-sh+))
             (zero (avx512bw:u64.8 0))
             (vmask52 (avx512bw:u64.8 +limb52-mask+))
             (vec-chunks (logandc2 (+ n-chunks 7) 7)))
        (declare (type limb-index vec-chunks))
        (sb-sys:with-pinned-objects (c1 c2)
          (loop with s1 = (sb-sys:vector-sap c1)
                with s2 = (sb-sys:vector-sap c2)
                for i of-type limb-index from 0 below vec-chunks by 8
                do (let* ((a1 (avx512bw:u64.8-sap-ref s1 i))
                          (a2 (avx512bw:u64.8-sap-ref s2 i))
                          (x1 (reduce-p (shoup-mul a1 v-invk1 v-invk1sh vp1
                                                   zero vmask52) vp1))
                          (x2 (reduce-p (shoup-mul a2 v-invk2 v-invk2sh vp2
                                                   zero vmask52) vp2))
                          (diff (avx512bw:u64.8- (avx512bw:u64.8+ x2 vp2) x1))
                          (k (reduce-p (shoup-mul diff v-invp12 v-invp12sh vp2
                                                  zero vmask52) vp2)))
                     (setf (avx512bw:u64.8-sap-ref s1 i) x1
                           (avx512bw:u64.8-sap-ref s2 i) k)))))
      nil))

  (declaim (inline %ntt-carry-propagate-limbs))
  (defun %ntt-carry-propagate-limbs (c1 c2 rp roff rn)
    "Carry-propagate RN pairs of 32-bit CRT chunks (X1=C1[i], K=C2[i]) into
RP[ROFF..+RN) and return (VALUES ACC-LO ACC-HI) carry limbs above B^RN."
    (declare (type limb-array c1 c2 rp)
             (type limb-index roff rn))
    (let ((acc-lo 0)
          (acc-hi 0)
          (p1 +ntt-p1+))
      (declare (type limb acc-lo acc-hi p1))
      (dotimes (limb-idx rn)
        (let* ((cidx (* 2 limb-idx))
               (d0 0)
               (d1 0))
          (declare (type limb-index cidx) (type (unsigned-byte 32) d0 d1))
          (let ((x1 (aref c1 cidx))
                (k (aref c2 cidx)))
            (declare (type limb x1 k))
            (multiple-value-bind (phi plo) (sb-bignum:%multiply k p1)
              (multiple-value-bind (t0 cy0)
                  (sb-bignum:%add-with-carry plo x1 0)
                (multiple-value-bind (s0 cy1)
                    (sb-bignum:%add-with-carry acc-lo t0 0)
                  (let ((hi (the limb (+ acc-hi phi cy0 cy1))))
                    (setf d0 (logand s0 #xffffffff)
                          acc-lo (logior (ash s0 -32)
                                         (ash (logand hi #xffffffff) 32))
                          acc-hi (ash hi -32)))))))
          (let ((x1 (aref c1 (1+ cidx)))
                (k (aref c2 (1+ cidx))))
            (declare (type limb x1 k))
            (multiple-value-bind (phi plo) (sb-bignum:%multiply k p1)
              (multiple-value-bind (t0 cy0)
                  (sb-bignum:%add-with-carry plo x1 0)
                (multiple-value-bind (s0 cy1)
                    (sb-bignum:%add-with-carry acc-lo t0 0)
                  (let ((hi (the limb (+ acc-hi phi cy0 cy1))))
                    (setf d1 (logand s0 #xffffffff)
                          acc-lo (logior (ash s0 -32)
                                         (ash (logand hi #xffffffff) 32))
                          acc-hi (ash hi -32)))))))
          (setf (aref rp (+ roff limb-idx))
                (logior d0 (ash d1 32)))))
      (values acc-lo acc-hi)))

  (defun %ntt-carry-propagate (c1 c2 rp roff rn)
    "Carry-propagate 32-bit CRT chunks (X1=C1[i], K=C2[i]) -> RP[ROFF..+RN)."
    (declare (type limb-array c1 c2 rp)
             (type limb-index roff rn))
    (%ntt-carry-propagate-limbs c1 c2 rp roff rn)
    nil)

  (defun %ntt-carry-propagate-cyclic (c1 c2 rp roff m)
    "Carry-propagate 2*M cyclic CRT chunks into RP[ROFF..+M) mod (B^M - 1)."
    (declare (type limb-array c1 c2 rp)
             (type limb-index roff m))
    (multiple-value-bind (acc-lo acc-hi)
        (%ntt-carry-propagate-limbs c1 c2 rp roff m)
      (declare (type limb acc-lo acc-hi))
      ;; Fold the carry: (acc-lo + acc-hi * B) * B^M ==
      ;; acc-lo + acc-hi * B (mod B^M - 1).
      (let* ((c1 (mpn-add-1 rp roff rp roff m acc-lo))
             (c2 (if (plusp acc-hi)
                     (mpn-add-1 rp (1+ roff) rp (1+ roff) (1- m) acc-hi)
                     0))
             (cy (+ c1 c2)))
        (declare (type bit c1 c2) (type (integer 0 2) cy))
        (when (plusp cy)
          (when (plusp (mpn-add-1 rp roff rp roff m cy))
            (mpn-add-1 rp roff rp roff m 1)))))
    nil)

  (defvar *ntt-buf1* +empty-limb-array+)
  (defvar *ntt-buf2* +empty-limb-array+)
  (defvar *ntt-buf3* +empty-limb-array+)

  (defun %ntt-ensure-bufs (k)
    (declare (type limb-index k))
    (when (< (length *ntt-buf1*) k)
      (setf *ntt-buf1* (make-array k :element-type 'limb)
            *ntt-buf2* (make-array k :element-type 'limb)
            *ntt-buf3* (make-array k :element-type 'limb)))
    (values *ntt-buf1* *ntt-buf2* *ntt-buf3*))

  (defun %ntt-prealloc-bufs (max-prod-limbs)
    "Return (VALUES B1 B2 B3) sized once for NTT products up to MAX-PROD-LIMBS
limbs, or empty limb arrays when below the NTT threshold or NTT is unavailable."
    (declare (type limb-index max-prod-limbs))
    (if (and +has-avx512ifma+ +has-avx512dq+
             (eq +best-implementation+ :avx512)
             (>= max-prod-limbs (* 2 +ntt-mul-threshold+)))
        (let ((k (ash 1 (integer-length (1- (* 2 max-prod-limbs))))))
          (declare (type limb-index k))
          (values (make-array k :element-type 'limb)
                  (make-array k :element-type 'limb)
                  (make-array k :element-type 'limb)))
        (values +empty-limb-array+ +empty-limb-array+ +empty-limb-array+)))

  (defun mpn-mul-ntt (rp roff ap aoff an bp boff bn scratch soff)
    "Multiply AP[AOFF..+AN) * BP[BOFF..+BN) into RP[ROFF..+AN+BN) via 2-prime
AVX-512 IFMA NTT."
    (declare (type limb-array rp ap bp scratch)
             (type limb-index roff aoff an boff bn soff)
             (ignore scratch soff))
    (let* ((rn (+ an bn))
           (nchunks (* 2 rn))
           (log-len (integer-length (1- nchunks)))
           (k (ash 1 log-len)))
      (declare (type limb-index rn nchunks k)
               (type (integer 3 25) log-len))
      (multiple-value-bind (b1 b2 b3) (%ntt-ensure-bufs k)
        (let ((sqrp (and (eq ap bp) (= aoff boff) (= an bn))))
          ;; Prime 1: b1 <- c1
          (%ntt-load-limbs-u32 ap aoff an b1 k)
          (%ntt-dif b1 k *ntt-cache-1* log-len)
          (if sqrp
              (%ntt-pointwise-sqr-mont b1 k *ntt-cache-1*)
              (progn
                (%ntt-load-limbs-u32 bp boff bn b2 k)
                (%ntt-dif b2 k *ntt-cache-1* log-len)
                (%ntt-pointwise-mont b1 b2 k *ntt-cache-1*)))
          (%ntt-dit b1 k *ntt-cache-1* log-len)
          ;; Prime 2: b2 <- c2
          (%ntt-load-limbs-u32 ap aoff an b2 k)
          (%ntt-dif b2 k *ntt-cache-2* log-len)
          (if sqrp
              (%ntt-pointwise-sqr-mont b2 k *ntt-cache-2*)
              (progn
                (%ntt-load-limbs-u32 bp boff bn b3 k)
                (%ntt-dif b3 k *ntt-cache-2* log-len)
                (%ntt-pointwise-mont b2 b3 k *ntt-cache-2*)))
          (%ntt-dit b2 k *ntt-cache-2* log-len)
          ;; CRT + Carry
          (%ntt-crt-scale b1 b2 nchunks log-len)
          (%ntt-carry-propagate b1 b2 rp roff rn))))
    nil)

  (defun mpn-sqr-ntt (rp roff xp xoff n scratch soff)
    "Square XP[XOFF..+N) into RP[ROFF..+2*N) via 2-prime AVX-512 IFMA NTT."
    (declare (type limb-array rp xp scratch)
             (type limb-index roff xoff n soff))
    (mpn-mul-ntt rp roff xp xoff n xp xoff n scratch soff))

  (defun mpn-ntt-precompute (xp xoff xn k)
    "Precompute forward DIF NTTs of XP[XOFF..+XN) at transform length K."
    (declare (type limb-array xp) (type limb-index xoff xn k))
    (let ((log-len (integer-length (1- k)))
          (h1 (make-array k :element-type 'limb))
          (h2 (make-array k :element-type 'limb)))
      (declare (type (integer 3 25) log-len))
      (%ntt-load-limbs-u32 xp xoff xn h1 k)
      (%ntt-dif h1 k *ntt-cache-1* log-len)
      (%ntt-load-limbs-u32 xp xoff xn h2 k)
      (%ntt-dif h2 k *ntt-cache-2* log-len)
      (make-ntt-precomp :k k :log-len log-len :hat1 h1 :hat2 h2)))

  (declaim (inline %ntt-run-precomp))
  (defun %ntt-run-precomp (ap aoff an bp-precomp scale-chunks)
    (declare (type limb-array ap)
             (type limb-index aoff an scale-chunks)
             (type ntt-precomp bp-precomp))
    (let ((k (ntt-precomp-k bp-precomp))
          (log-len (ntt-precomp-log-len bp-precomp))
          (h1 (ntt-precomp-hat1 bp-precomp))
          (h2 (ntt-precomp-hat2 bp-precomp)))
      (declare (type limb-index k) (type (integer 3 25) log-len))
      (multiple-value-bind (b1 b2 b3) (%ntt-ensure-bufs k)
        (declare (ignore b3))
        (%ntt-load-limbs-u32 ap aoff an b1 k)
        (%ntt-dif b1 k *ntt-cache-1* log-len)
        (%ntt-pointwise-mont b1 h1 k *ntt-cache-1*)
        (%ntt-dit b1 k *ntt-cache-1* log-len)
        (%ntt-load-limbs-u32 ap aoff an b2 k)
        (%ntt-dif b2 k *ntt-cache-2* log-len)
        (%ntt-pointwise-mont b2 h2 k *ntt-cache-2*)
        (%ntt-dit b2 k *ntt-cache-2* log-len)
        (%ntt-crt-scale b1 b2 scale-chunks log-len)
        (values b1 b2))))

  (defun mpn-mul-ntt-precomp (rp roff ap aoff an bp-precomp rn)
    "Compute RP[ROFF..+RN) <- AP[AOFF..+AN) * BP using precomputed NTT
BP-PRECOMP."
    (declare (type limb-array rp ap)
             (type limb-index roff aoff an rn)
             (type ntt-precomp bp-precomp))
    (multiple-value-bind (b1 b2)
        (%ntt-run-precomp ap aoff an bp-precomp (* 2 rn))
      (%ntt-carry-propagate b1 b2 rp roff rn))
    nil)

  (defun mpn-mulmod-bnm1-ntt-precomp (rp roff ap aoff an bp-precomp)
    "Compute RP[ROFF..+K/2) <- (AP[AOFF..+AN) * BP) mod (B^(K/2) - 1) using
precomputed NTT BP-PRECOMP of length K."
    (declare (type limb-array rp ap)
             (type limb-index roff aoff an)
             (type ntt-precomp bp-precomp))
    (let ((k (ntt-precomp-k bp-precomp)))
      (declare (type limb-index k))
      (multiple-value-bind (b1 b2) (%ntt-run-precomp ap aoff an bp-precomp k)
        (%ntt-carry-propagate-cyclic b1 b2 rp roff (ash k -1))))
    nil))

;;; mpn-ntt.cl ends here

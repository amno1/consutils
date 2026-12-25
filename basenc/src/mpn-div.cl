;;; mpn-div.cl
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

;;; GMP-derived Newton approximate reciprocal (mpn-invertappr) and Barrett-style
;;; preinverted division (mpn-preinv-mu-div-qr, mpn-mu-div-qr) in O(M(N)) time.
;;; Combined with AVX-512 IFMA NTT multiplication and cached inverses per
;;; pow58-entry in base58.cl, large Base58 encoding drops from O(M(N) log^2 N)
;;; to O(M(N) log N).

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))

(defconstant +inv-newton-threshold+ 64)
(defconstant +mu-div-qr-threshold+ 192)
(defconstant +mu-div-qr-skew-threshold+ 64)

(defun mpn-add-nc (rp roff ap aoff bp boff n carry)
  "RP[ROFF..+N) <- AP[AOFF..+N) + BP[BOFF..+N) + CARRY (0 or 1); return carry."
  (declare (type limb-array rp ap bp)
           (type limb-index roff aoff boff n)
           (type bit carry))
  (let ((c carry))
    (declare (type bit c))
    (dotimes (i n c)
      (multiple-value-bind (sum cy)
          (sb-bignum:%add-with-carry (aref ap (+ aoff i))
                                     (aref bp (+ boff i))
                                     c)
        (setf (aref rp (+ roff i)) sum
              c cy)))))

(defun mpn-sub-nc (rp roff ap aoff bp boff n borrow)
  "RP[ROFF..+N) <- AP[AOFF..+N) - BP[BOFF..+N) - BORROW (0 or 1); return
borrow."
  (declare (type limb-array rp ap bp)
           (type limb-index roff aoff boff n)
           (type bit borrow))
  (let ((cybar (- 1 borrow)))
    (declare (type bit cybar))
    (dotimes (i n (the bit (- 1 cybar)))
      (multiple-value-bind (diff next-cybar)
          (sb-bignum:%subtract-with-borrow (aref ap (+ aoff i))
                                           (aref bp (+ boff i))
                                           cybar)
        (setf (aref rp (+ roff i)) diff
              cybar next-cybar)))))

(defun mpn-com (rp roff xp xoff n)
  "RP[ROFF..+N) <- bitwise complement of XP[XOFF..+N)."
  (declare (type limb-array rp xp)
           (type limb-index roff xoff n))
  (dotimes (i n nil)
    (setf (aref rp (+ roff i))
          (logxor +limb-mask+ (aref xp (+ xoff i))))))

(defun %ensure-div-arena (scratch soff need)
  (declare (type limb-array scratch)
           (type limb-index soff need))
  (if (<= (+ soff need) (length scratch))
      (values scratch soff)
      (values (make-array need :element-type 'limb :initial-element 0) 0)))

(defun mpn-bc-invertappr (ip ioff dp doff n scratch soff)
  "Basecase exact reciprocal IP[IOFF..+N) = floor((B^(2n)-1)/D) - B^n for
normalized DP[DOFF..+N).  Returns error bound E = 0."
  (declare (type limb-array ip dp scratch)
           (type limb-index ioff doff n soff))
  (cond
    ((= n 1)
     (setf (aref ip ioff) (mpn-invert-limb (aref dp doff)))
     0)
    (t
     (multiple-value-bind (xp xoff)
         (%ensure-div-arena scratch soff (+ (* 4 n) 64))
       (fill xp +limb-mask+ :start xoff :end (+ xoff n))
       (mpn-com xp (+ xoff n) dp doff n)
       (let ((dinv (mpn-invert-pi1 (aref dp (+ doff n -1))
                                   (aref dp (+ doff n -2)))))
         (mpn-dcpi1-div-qr ip ioff xp xoff (* 2 n) dp doff n dinv
                           xp (+ xoff (* 2 n))))
       0))))

(defun %newton-sizes (n)
  "The precisions of the Newton steps for an inverse of N limbs, the last step
(the full N) first.  The basecase handles the precision the list ends before."
  (declare (type limb-index n))
  (let ((sizes nil)
        (rn n))
    (declare (type limb-index rn))
    (loop do (push rn sizes)
             (setf rn (1+ (ash rn -1)))
          while (>= rn +inv-newton-threshold+))
    (values sizes rn)))

(declaim (inline %newton-product))
(defun %newton-product (xp xoff dp d-cur cur ip i-prev rn sc-off)
  "XP[XOFF..) <- DP[D-CUR..+CUR) * IP[I-PREV..+RN), plus B^RN times the top of
DP modulo B^(CUR+1)."
  (declare (type limb-array xp dp ip)
           (type limb-index xoff d-cur cur i-prev rn sc-off))
  (mpn-mul xp xoff dp d-cur cur ip i-prev rn xp sc-off)
  (mpn-add-n xp (+ xoff rn) xp (+ xoff rn) dp d-cur (1+ (- cur rn))))

(declaim (inline %newton-correct-up))
(defun %newton-correct-up (ip xp xoff dp d-cur cur rn i-prev err-off dp-end)
  "The residue in XP is positive: subtract DP from it as many times as needed,
leave the error term at XP[ERR-OFF..+RN), and lower the inverse IP by that
count."
  (declare (type limb-array ip xp dp)
           (type limb-index xoff d-cur cur rn i-prev err-off dp-end))
  (let* ((cy (aref xp (+ xoff cur)))
         (had-hi (plusp cy)))
    (declare (type limb cy))
    (incf cy)
    (when (and had-hi (zerop (mpn-sub-n xp xoff xp xoff dp d-cur cur)))
      (mpn-sub-n xp xoff xp xoff dp d-cur cur)
      (incf cy))
    (when (> (mpn-cmp xp xoff dp d-cur cur) 0)
      (mpn-sub-n xp xoff xp xoff dp d-cur cur)
      (incf cy))
    (let ((b-lo (if (> (mpn-cmp xp xoff dp d-cur (- cur rn)) 0) 1 0)))
      (mpn-sub-nc xp err-off dp (- dp-end rn) xp (+ xoff (- cur rn)) rn b-lo))
    (mpn-sub-1 ip i-prev ip i-prev rn cy)))

(declaim (inline %newton-correct-down))
(defun %newton-correct-down (ip xp xoff dp d-cur cur rn i-prev err-off)
  "The residue in XP is negative: add DP back if needed, raise the inverse IP,
and leave the complemented error term at XP[ERR-OFF..+RN)."
  (declare (type limb-array ip xp dp)
           (type limb-index xoff d-cur cur rn i-prev err-off))
  (mpn-sub-1 xp xoff xp xoff (1+ cur) 1)
  (unless (= (aref xp (+ xoff cur)) +limb-mask+)
    (mpn-add-1 ip i-prev ip i-prev rn 1)
    (mpn-add-n xp xoff xp xoff dp d-cur cur))
  (mpn-com xp err-off xp (+ xoff (- cur rn)) rn))

(declaim (inline %newton-extend))
(defun %newton-extend (ip xp xoff rn cur i-prev i-cur sc-off err-off)
  "Multiply the error term XP[ERR-OFF..+RN) by the inverse IP[I-PREV..+RN) and
add the product into the new low limbs of IP."
  (declare (type limb-array ip xp)
           (type limb-index xoff rn cur i-prev i-cur sc-off err-off))
  (mpn-mul xp xoff xp err-off rn ip i-prev rn xp sc-off)
  (let* ((overlap (- (* 2 rn) cur))
         (rem-c (- cur rn))
         (c1 (mpn-add-n xp (+ xoff rn) xp (+ xoff rn) xp err-off overlap))
         (c2 (mpn-add-nc ip i-cur
                         xp (+ xoff (- (* 3 rn) cur))
                         xp (+ xoff cur rn)
                         rem-c c1)))
    (declare (type limb-index overlap rem-c) (type bit c1 c2))
    (when (plusp c2)
      (mpn-add-1 ip i-prev ip i-prev rn c2))))

(defun %newton-step (ip dp xp xoff dp-end ip-end cur rn)
  "Raise the precision of the inverse IP from RN limbs to CUR limbs, using XP
from XOFF on as work space.  DP-END and IP-END are the ends of the divisor
and of the inverse.  Returns 1 if the result may be off by one more, else 0."
  (declare (type limb-array ip dp xp)
           (type limb-index xoff dp-end ip-end cur rn))
  (let* ((d-cur (- dp-end cur))
         (i-prev (- ip-end rn))
         (i-cur (- ip-end cur))
         (sc-off (+ xoff (* 2 cur) 16))
         (err-off (+ xoff (- (* 2 cur) rn))))
    (declare (type limb-index d-cur i-prev i-cur sc-off err-off))
    (%newton-product xp xoff dp d-cur cur ip i-prev rn sc-off)
    (if (< (aref xp (+ xoff cur)) 2)
        (%newton-correct-up ip xp xoff dp d-cur cur rn i-prev err-off dp-end)
        (%newton-correct-down ip xp xoff dp d-cur cur rn i-prev err-off))
    (%newton-extend ip xp xoff rn cur i-prev i-cur sc-off err-off)
    (if (> (aref xp (+ xoff (- (* 3 rn) cur) -1)) (- +limb-mask+ 7))
        1
        0)))

(defun mpn-ni-invertappr (ip ioff dp doff n scratch soff)
  "Newton approximate reciprocal IP[IOFF..+N) of normalized DP[DOFF..+N).
Returns E in {0, 1} such that D*(B^n + I) < B^(2n) <= D*(B^n + I + 1 + E)."
  (declare (type limb-array ip dp scratch)
           (type limb-index ioff doff n soff))
  (multiple-value-bind (sizes rn) (%newton-sizes n)
    (declare (type limb-index rn))
    ;; Start from the basecase inverse of the top RN limbs of DP.
    (let ((dp-end (+ doff n))
          (ip-end (+ ioff n)))
      (declare (type limb-index dp-end ip-end))
      (mpn-bc-invertappr ip (- ip-end rn) dp (- dp-end rn) rn scratch soff)
      (multiple-value-bind (xp xoff)
          (%ensure-div-arena scratch soff (+ (* 12 n) 512))
        (let ((cy 0))
          (declare (type limb cy))
          (dolist (cur sizes cy)
            (declare (type limb-index cur))
            (setf cy (%newton-step ip dp xp xoff dp-end ip-end cur rn)
                  rn cur)))))))

(defun mpn-invertappr (ip ioff dp doff n scratch soff)
  "Compute approximate inverse IP[IOFF..+N) of normalized DP[DOFF..+N)."
  (declare (type limb-array ip dp scratch)
           (type limb-index ioff doff n soff))
  (if (< n +inv-newton-threshold+)
      (mpn-bc-invertappr ip ioff dp doff n scratch soff)
      (mpn-ni-invertappr ip ioff dp doff n scratch soff)))

(defun mpn-mu-div-qr-choose-in (qn dn)
  "Choose inverse limb count IN <= DN following GMP mpn_mu_div_qr_choose_in."
  (declare (type limb-index qn dn))
  (cond
    ((> qn dn)
     (let ((b (1+ (floor (1- qn) dn))))
       (1+ (floor (1- qn) b))))
    ((> (* 3 qn) dn)
     (1+ (floor (1- qn) 2)))
    (t qn)))

(declaim (inline %mu-use-ntt-p))
(defun %mu-use-ntt-p ()
  "True when the products of the division may use the NTT kernels."
  #+(and avx512ifma avx512vbmi avx512dq)
  (and +has-avx512ifma+ +has-avx512dq+ (eq +best-implementation+ :avx512))
  #-(and avx512ifma avx512vbmi avx512dq) nil)

(declaim (inline %mu-arena-need))
(defun %mu-arena-need (dn in use-ntt dp-ntt)
  "How many limbs of work space the division needs for a divisor of DN limbs
and an inverse of IN limbs."
  (declare (type limb-index dn in)
           (type (or null ntt-precomp) dp-ntt)
           (ignorable dp-ntt))
  (let ((mul-need (+ (if (and use-ntt (>= in +ntt-mul-threshold+))
                         (* 4 dn)
                         (* 12 dn))
                     (* 2 in) 256))
        (ntt-need (if (and use-ntt dp-ntt)
                      (+ (the limb-index (ntt-precomp-k dp-ntt)) 256)
                      0)))
    (declare (type limb-index mul-need ntt-need))
    (max mul-need ntt-need)))

(declaim (inline %mu-estimate-quotient))
(defun %mu-estimate-quotient (qp qp-cur arena tp-off rp roff dn in
                              ip ip-cur in-init use-ntt ip-ntt sub-soff)
  "Add into QP[QP-CUR..+IN) the next IN quotient limbs estimated from the top
limbs of the remainder RP and the inverse IP.  ARENA is the work space."
  (declare (type limb-array qp rp ip arena)
           (type limb-index qp-cur tp-off roff dn in ip-cur in-init sub-soff)
           (type (or null ntt-precomp) ip-ntt)
           (ignorable use-ntt ip-ntt in-init))
  ;; arena[0..2*in) <- rp[dn-in..+in) * ip[ip-cur..+in)
  #+(and avx512ifma avx512vbmi avx512dq)
  (if (and use-ntt ip-ntt (= in in-init))
      (mpn-mul-ntt-precomp arena tp-off rp (+ roff (- dn in)) in
                           ip-ntt (* 2 in))
      (mpn-mul arena tp-off rp (+ roff (- dn in)) in
               ip ip-cur in arena sub-soff))
  #-(and avx512ifma avx512vbmi avx512dq)
  (mpn-mul arena tp-off rp (+ roff (- dn in)) in
           ip ip-cur in arena sub-soff)
  (mpn-add-n qp qp-cur arena (+ tp-off in) rp (+ roff (- dn in)) in))

#+(and avx512ifma avx512vbmi avx512dq)
(declaim (inline %mu-remainder-ntt))
#+(and avx512ifma avx512vbmi avx512dq)
(defun %mu-remainder-ntt (arena tp-off qp qp-cur np np-cur rp roff dn in
                          dp-ntt)
  "Compute RP*B^IN + NP[NP-CUR..) - DP*QP[QP-CUR..+IN) with the NTT product
modulo B^m-1, leave the low DN limbs in RP and return the limb above them."
  (declare (type limb-array arena qp np rp)
           (type limb-index tp-off qp-cur np-cur roff dn in)
           (type ntt-precomp dp-ntt))
  (let* ((m (ash (ntt-precomp-k dp-ntt) -1))
         (nmod-off (+ tp-off m))
         (n-len (+ dn in))
         (low-rp (min dn (- m in))))
    (declare (type limb-index m nmod-off n-len low-rp))
    (mpn-mulmod-bnm1-ntt-precomp arena tp-off qp qp-cur in dp-ntt)
    (mpn-copy arena nmod-off np np-cur in)
    (mpn-copy arena (+ nmod-off in) rp roff low-rp)
    (when (< n-len m)
      (mpn-zero arena (+ nmod-off n-len) (- m n-len)))
    (when (> n-len m)
      (let* ((hi-len (- dn low-rp))
             (c (mpn-add arena nmod-off arena nmod-off m
                         rp (+ roff low-rp) hi-len)))
        (declare (type limb-index hi-len) (type bit c))
        (when (plusp c)
          (mpn-add-1 arena nmod-off arena nmod-off m 1))))
    (let ((b (mpn-sub-n arena nmod-off arena nmod-off arena tp-off m)))
      (declare (type bit b))
      (when (plusp b)
        (mpn-sub-1 arena nmod-off arena nmod-off m 1)))
    (when (= (aref arena (+ nmod-off (1- m))) +limb-mask+)
      (mpn-zero arena nmod-off (1+ dn)))
    (mpn-copy rp roff arena nmod-off dn)
    (aref arena (+ nmod-off dn))))

(declaim (inline %mu-remainder-plain))
(defun %mu-remainder-plain (arena tp-off sub-soff qp qp-cur np np-cur rp roff
                            dp doff dn in)
  "Compute RP*B^IN + NP[NP-CUR..) - DP*QP[QP-CUR..+IN) with an ordinary
product, leave the low DN limbs in RP and return the limb above them."
  (declare (type limb-array arena qp np rp dp)
           (type limb-index tp-off sub-soff qp-cur np-cur roff doff dn in))
  (if (>= dn in)
      (mpn-mul arena tp-off dp doff dn qp qp-cur in arena sub-soff)
      (mpn-mul arena tp-off qp qp-cur in dp doff dn arena sub-soff))
  (let ((hi-r (ldb (byte 64 0)
                   (- (aref rp (+ roff (- dn in)))
                      (aref arena (+ tp-off dn)))))
        (cy 0))
    (declare (type limb hi-r) (type bit cy))
    (cond
      ((/= dn in)
       (setf cy (mpn-sub-n arena tp-off np np-cur arena tp-off in))
       (setf cy (mpn-sub-nc arena (+ tp-off in) rp roff arena (+ tp-off in)
                            (- dn in) cy))
       (mpn-copy rp roff arena tp-off dn))
      (t
       (setf cy (mpn-sub-n rp roff np np-cur arena tp-off in))))
    (ldb (byte 64 0) (- hi-r cy))))

(declaim (inline %mu-correct))
(defun %mu-correct (qp qp-cur rp roff dp doff dn in r)
  "Fix the quotient limbs QP[QP-CUR..+IN) and the remainder RP after the
estimate: the quotient was too small by one for each unit of the carry limb R,
and once more if RP is still not below DP."
  (declare (type limb-array qp rp dp)
           (type limb-index qp-cur roff doff dn in)
           (type limb r))
  (loop while (plusp r)
        do (mpn-add-1 qp qp-cur qp qp-cur in 1)
           (let ((b (mpn-sub-n rp roff rp roff dp doff dn)))
             (declare (type bit b))
             (setf r (ldb (byte 64 0) (- r b)))))
  (when (>= (mpn-cmp rp roff dp doff dn) 0)
    (mpn-add-1 qp qp-cur qp qp-cur in 1)
    (mpn-sub-n rp roff rp roff dp doff dn)))

(defun mpn-preinv-mu-div-qr (qp qoff rp roff np noff nn dp doff dn
                             ip ioff in-init scratch soff
                             &optional dp-ntt ip-ntt)
  "Divide NP[NOFF..+NN) by normalized DP[DOFF..+DN) using precomputed inverse
IP[IOFF..+IN-INIT).  Writes NN-DN limbs to QP[QOFF..), DN limbs to RP[ROFF..),
and returns top quotient limb QH (0 or 1).  NP is unmodified."
  (declare (type limb-array qp rp np dp ip scratch)
           (type limb-index qoff roff noff nn doff dn ioff in-init soff)
           (type (or null ntt-precomp) dp-ntt ip-ntt)
           #-(and avx512ifma avx512vbmi avx512dq) (ignore dp-ntt ip-ntt))
  (let* ((qn (- nn dn))
         (np-cur (+ noff qn))
         (qp-cur (+ qoff qn))
         (ip-cur ioff)
         (in in-init)
         (qh (if (>= (mpn-cmp np np-cur dp doff dn) 0) 1 0))
         (use-ntt (%mu-use-ntt-p)))
    (declare (type limb-index qn np-cur qp-cur ip-cur in)
             (type bit qh))
    (if (plusp qh)
        (mpn-sub-n rp roff np np-cur dp doff dn)
        (mpn-copy rp roff np np-cur dn))
    (multiple-value-bind (arena aoff)
        (%ensure-div-arena scratch soff (%mu-arena-need dn in use-ntt dp-ntt))
      (loop with tp-off of-type limb-index = aoff
            with sub-soff of-type limb-index = (+ aoff dn in 16)
            while (plusp qn)
            do (when (< qn in)
                 (incf ip-cur (- in qn))
                 (setf in qn))
               (decf np-cur in)
               (decf qp-cur in)
               (%mu-estimate-quotient qp qp-cur arena tp-off rp roff dn in
                                      ip ip-cur in-init use-ntt ip-ntt
                                      sub-soff)
               (decf qn in)
               (%mu-correct
                qp qp-cur rp roff dp doff dn in
                (cond
                  #+(and avx512ifma avx512vbmi avx512dq)
                  ((and use-ntt dp-ntt (>= in 128))
                   (%mu-remainder-ntt arena tp-off qp qp-cur np np-cur rp roff
                                      dn in dp-ntt))
                  (t
                   (%mu-remainder-plain arena tp-off sub-soff qp qp-cur np
                                        np-cur rp roff dp doff dn in))))))
    qh))

(defun mpn-compute-mu-inverse (dp doff dn in scratch soff)
  "Compute IN-limb preinverted inverse for normalized DP[DOFF..+DN) matching
GMP's mu_div_qr2 inverse selection (in+1 limbs rounded down to IN)."
  (declare (type limb-array dp scratch)
           (type limb-index doff dn in soff))
  (let ((ip (make-array in :element-type 'limb :initial-element 0)))
    (multiple-value-bind (arena aoff)
        (%ensure-div-arena scratch soff (+ (* 16 (1+ in)) 512))
      (let* ((raw-ip-off aoff)
             (tp-off (+ raw-ip-off in 2))
             (inv-soff (+ tp-off in 2)))
        (declare (type limb-index raw-ip-off tp-off inv-soff))
        (cond
          ((= dn in)
           (mpn-copy arena (1+ tp-off) dp doff in)
           (setf (aref arena tp-off) 1)
           (mpn-invertappr arena raw-ip-off arena tp-off (1+ in) arena
                           inv-soff)
           (mpn-copy ip 0 arena (1+ raw-ip-off) in))
          (t
           (let ((cy (mpn-add-1 arena tp-off dp (+ doff (- dn (1+ in))) (1+ in)
                                1)))
             (declare (type bit cy))
             (if (plusp cy)
                 (mpn-zero ip 0 in)
                 (progn
                   (mpn-invertappr arena raw-ip-off arena tp-off (1+ in) arena
                                   inv-soff)
                   (mpn-copy ip 0 arena (1+ raw-ip-off) in))))))))
    ip))

(defun mpn-mu-div-qr2 (qp qoff rp roff np noff nn dp doff dn scratch soff)
  (declare (type limb-array qp rp np dp scratch)
           (type limb-index qoff roff noff nn doff dn soff))
  (let* ((qn (- nn dn))
         (in (mpn-mu-div-qr-choose-in qn dn))
         (ip (mpn-compute-mu-inverse dp doff dn in scratch soff)))
    (mpn-preinv-mu-div-qr qp qoff rp roff np noff nn dp doff dn ip 0 in
                          scratch soff)))

(defun mpn-mu-div-qr (qp qoff rp roff np noff nn dp doff dn scratch soff)
  "Divide NP[NOFF..+NN) by normalized DP[DOFF..+DN) in O(M(N)) time, writing
NN-DN quotient limbs to QP[QOFF..), DN remainder limbs to RP[ROFF..), and
returning top quotient limb QH (0 or 1).  NP is unmodified."
  (declare (type limb-array qp rp np dp scratch)
           (type limb-index qoff roff noff nn doff dn soff))
  (let ((qn (- nn dn)))
    (declare (type limb-index qn))
    (if (< (+ qn +mu-div-qr-skew-threshold+) dn)
        (let* ((tail-len (- nn (1+ (* 2 qn))))
               (qh (mpn-mu-div-qr2 qp qoff
                                    rp (+ roff (- nn (1+ (* 2 qn))))
                                    np (+ noff (- nn (1+ (* 2 qn))))
                                   (1+ (* 2 qn))
                                    dp (+ doff (- dn (1+ qn))) (1+ qn)
                                    scratch soff)))
          (declare (type limb-index tail-len) (type bit qh))
          (multiple-value-bind (arena aoff)
              (%ensure-div-arena scratch soff (+ (* 4 dn) 256))
            (let ((ign (- dn (1+ qn)))
                  (sub-soff (+ aoff dn 16)))
              (declare (type limb-index ign sub-soff))
              (if (> ign qn)
                  (mpn-mul arena aoff dp doff ign qp qoff qn arena sub-soff)
                  (mpn-mul arena aoff qp qoff qn dp doff ign arena sub-soff))
              (let ((cy (if (plusp qh)
                            (mpn-add-n arena (+ aoff qn)
                                       arena (+ aoff qn) dp doff ign)
                            0)))
                (declare (type bit cy))
                (setf (aref arena (+ aoff (1- dn))) cy))
              (let* ((cy1 (mpn-sub-n rp roff np noff arena aoff tail-len))
                     (cy2 (mpn-sub-nc rp (+ roff tail-len)
                                      rp (+ roff tail-len)
                                      arena (+ aoff tail-len)
                                      (1+ qn) cy1)))
                (declare (type bit cy1 cy2))
                (when (plusp cy2)
                  (decf qh (mpn-sub-1 qp qoff qp qoff qn 1))
                  (mpn-add-n rp roff rp roff dp doff dn)))))
          qh)
        (mpn-mu-div-qr2 qp qoff rp roff np noff nn dp doff dn scratch soff))))

(defun mpn-div-qr-unnorm-preinv (qp qoff np noff nn dp-norm cnt dinv dn
                                 mu-inv scratch soff &optional dp-ntt ip-ntt)
  "Like MPN-DIV-QR-UNNORM, using MPN-PREINV-MU-DIV-QR (with MU-INV) or
MPN-MU-DIV-QR above threshold."
  (declare (type limb-array qp np dp-norm scratch)
           (type (or null limb-array) mu-inv)
           (type limb-index qoff noff nn dn soff)
           (type (integer 0 63) cnt)
           (type limb dinv)
           (type (or null ntt-precomp) dp-ntt ip-ntt))
  (when (< nn dn)
    (return-from mpn-div-qr-unnorm-preinv
                 (values 0 (mpn-normalize np noff nn))))
  (when (= dn 1)
    (let ((r (mpn-divrem-1-preinv qp qoff np noff nn (aref dp-norm 0) cnt
                                  dinv)))
      (setf (aref np noff) r)
      (return-from mpn-div-qr-unnorm-preinv
        (values (mpn-normalize qp qoff nn) (if (zerop r) 0 1)))))
  (let* ((carry (if (plusp cnt) (mpn-lshift np noff np noff nn cnt) 0))
         (un (if (plusp carry)
                 (progn (setf (aref np (+ noff nn)) carry) (1+ nn))
                 nn))
         (qn (- un dn)))
    (declare (type limb carry) (type limb-index un qn))
    (cond
      ((and (>= dn +mu-div-qr-threshold+) (>= qn +dc-div-qr-threshold+))
       (multiple-value-bind (arena aoff)
           (%ensure-div-arena scratch soff (+ dn 16))
         (let* ((sub-soff (+ aoff dn 8))
                (qh (if mu-inv
                        (mpn-preinv-mu-div-qr qp qoff arena aoff np noff un
                                              dp-norm 0 dn mu-inv 0
                                              (length mu-inv)
                                              arena sub-soff dp-ntt ip-ntt)
                        (mpn-mu-div-qr qp qoff arena aoff np noff un
                                       dp-norm 0 dn arena sub-soff))))
           (declare (type limb-index sub-soff) (type bit qh))
           (setf (aref qp (+ qoff qn)) qh)
           (if (plusp cnt)
               (mpn-rshift np noff arena aoff dn cnt)
               (mpn-copy np noff arena aoff dn)))))
      (t
       (let ((qh (mpn-dcpi1-div-qr qp qoff np noff un dp-norm 0 dn dinv
                                   scratch soff)))
         (declare (type bit qh))
         (setf (aref qp (+ qoff qn)) qh)
         (when (plusp cnt)
           (mpn-rshift np noff np noff dn cnt)))))
    (values (mpn-normalize qp qoff (1+ qn))
            (mpn-normalize np noff dn))))

;;; mpn-div.cl ends here

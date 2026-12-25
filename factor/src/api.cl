;;; api.cl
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
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Arbitrary-precision integer parsing and prime factorization:
;;; small-prime trial division, Baillie-PSW + deterministic Miller-Rabin
;;; primality testing, and Pollard-Brent rho factorization.

;;; Code:

(in-package :factor.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Precomputed small primes (up to 10007)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +small-prime-limit+ 10007)

  (defun %build-small-primes (limit)
    (declare (type (integer 2 65535) limit))
    ;; Run while compiling.
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (let ((composite (make-array (1+ limit) :element-type 'bit
                                            :initial-element 0)))
      (loop for p from 2 to (isqrt limit)
            when (zerop (sbit composite p))
              do (loop for m from (* p p) to limit by p
                       do (setf (sbit composite m) 1)))
      (let ((primes (loop for p from 2 to limit
                          when (zerop (sbit composite p))
                            collect p)))
        (make-array (length primes)
                    :element-type '(unsigned-byte 16)
                    :initial-contents primes)))))

(declaim (type (simple-array (unsigned-byte 16) (*)) *small-primes*))
(defparameter *small-primes* #.(%build-small-primes +small-prime-limit+)
  "Odd and even primes up to +SMALL-PRIME-LIMIT+.")

(declaim (type simple-vector *mr-32-bases* *mr-64-bases*
               *mr-deterministic-bases*))
(defparameter *mr-32-bases* #(2 7 61))
(defparameter *mr-64-bases* #(2 325 9375 28178 450775 9780504 1795265022))
(defparameter *mr-deterministic-bases*
  #(2 3 5 7 11 13 17 19 23 29 31 37))

;; All n < 3,317,044,064,679,887,385,961,981 are classified deterministically by
;; the first 12 prime Miller-Rabin bases (Sorenson & Webster 2015).
(defconstant +mr-12-bound+ 3317044064679887385961981)


;;; Parsing & formatting

(declaim (ftype (function (string) (values (or null (integer 0))))
                parse-positive-integer)
         (ftype (function ((integer 0) list t) (values simple-string))
                format-factors-line)
         (ftype (function ((integer 0)) (values boolean)) primep)
         (ftype (function ((integer 0)) (values list)) factorize))

(defun parse-positive-integer (input)
  "Parse INPUT as a GNU factor non-negative integer (` *\\+?[0-9]+').
Returns non-negative integer on success, or NIL if invalid."
  ;; The result is an arbitrary-precision integer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (input)
    (let ((len (length input))
          (i 0))
      (loop while (and (< i len) (char= (char input i) #\Space))
            do (incf i))
      (when (and (< i len) (char= (char input i) #\+))
        (incf i))
      (when (and (< i len)
                 (loop for j from i below len
                       always (decimal-digit-char-p (char input j) :ascii)))
        (values (parse-integer input :start i))))))

(defun format-factors-line (n factors exponents-p)
  "Format N and sorted ((prime . exp) ...) alist in GNU factor output format."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((*print-radix* nil))
    (with-output-to-string (out)
      (write n :stream out :base 10)
      (write-char #\: out)
      (dolist (pair factors)
        (let ((p (car pair))
              (e (cdr pair)))
          (cond
            (exponents-p
             (write-char #\Space out)
             (write p :stream out :base 10)
             (when (> e 1)
               (write-char #\^ out)
               (write e :stream out :base 10)))
            (t
             (dotimes (k e)
               (write-char #\Space out)
               (write p :stream out :base 10)))))))))


;;; Primality testing: deterministic Miller-Rabin + Selfridge strong Lucas

(declaim (inline %mulmod))
(defun %mulmod (a b n)
  "Return A times B modulo N, for A and B below N, without consing."
  (declare (type (unsigned-byte 64) a b n))
  ;; Words out of the full range are boxed where this is not inlined.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (high low) (sb-bignum:%multiply a b)
    (nth-value 1 (sb-bignum:%bigfloor high low n))))

(defun %mod-expt-word (base exp mod)
  "Compute (mod (expt BASE EXP) MOD) without consing for 64-bit MOD."
  (declare (type (unsigned-byte 64) base exp mod))
  ;; 64-bit results are boxed at non-inlined boundaries.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (= mod 1)
    (return-from %mod-expt-word 0))
  (loop with res of-type (unsigned-byte 64) = 1
        with b of-type (unsigned-byte 64) = (mod base mod)
        with e of-type (unsigned-byte 64) = exp
        while (plusp e)
        do (when (oddp e)
             (setf res (%mulmod res b mod)))
           (setf e (ash e -1))
           (when (plusp e)
             (setf b (%mulmod b b mod)))
        finally (return res)))

(defun %mr-witness-word-p (n d s a)
  "Return T if A witnesses that 64-bit odd N is composite."
  (declare (type (unsigned-byte 64) n d a)
           (type (integer 1 64) s))
  ;; 64-bit arithmetic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((base (mod a n)))
    (declare (type (unsigned-byte 64) base))
    (when (zerop base)
      (return-from %mr-witness-word-p nil))
    (let ((x (%mod-expt-word base d n))
          (n-1 (1- n)))
      (declare (type (unsigned-byte 64) x n-1))
      (when (or (= x 1) (= x n-1))
        (return-from %mr-witness-word-p nil))
      (dotimes (r (1- s) t)
        (setf x (%mulmod x x n))
        (when (= x n-1)
          (return-from %mr-witness-word-p nil))
        (when (= x 1)
          (return-from %mr-witness-word-p t))))))

(defun %mod-expt (base exp mod)
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with res = 1
        with b = (mod base mod)
        with e = exp
        while (plusp e)
        do (when (oddp e)
             (setf res (mod (* res b) mod)))
           (setf e (ash e -1))
           (when (plusp e)
             (setf b (mod (* b b) mod)))
        finally (return res)))

(defun %mr-witness-p (n d s a)
  "Return T if A witnesses that N is composite."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (zerop (mod a n))
    (return-from %mr-witness-p nil))
  (let ((x (%mod-expt a d n)))
    (when (or (= x 1) (= x (1- n)))
      (return-from %mr-witness-p nil))
    (dotimes (r (1- s) t)
      (setf x (mod (* x x) n))
      (when (= x (1- n))
        (return-from %mr-witness-p nil))
      (when (= x 1)
        (return-from %mr-witness-p t)))))

(declaim (inline %exact-isqrt %split-pow2 %halve-mod %lucas-double-v))
(defun %exact-isqrt (n)
  "Return (isqrt N) when N is a perfect square, otherwise NIL."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; A square ends in 0, 1, 4 or 9 in base 16, which most numbers do not.
  (case (logand n 15)
    ((0 1 4 9) (let ((sq (isqrt n)))
                 (when (= (* sq sq) n)
                   sq)))))

(defun %split-pow2 (k)
  "Return (values odd-part s) such that K = odd-part * 2^s for positive K."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; The lowest set bit says how many times 2 divides.
  (let ((s (1- (integer-length (logand k (- k))))))
    (values (ash k (- s)) s)))

(defun %jacobi-symbol (a n)
  "Jacobi symbol (A / N) for odd N > 1."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with cur = (mod a n)
        with tval = 1
        until (zerop cur)
        do (multiple-value-bind (odd tz) (%split-pow2 cur)
             (when (and (oddp tz) (case (logand n 7) ((3 5) t)))
               (setf tval (- tval)))
             (when (and (= (logand odd 3) 3) (= (logand n 3) 3))
               (setf tval (- tval)))
             (psetf cur (mod n odd)
                    n odd))
        finally (return (if (= n 1) tval 0))))

(defun %select-selfridge-d (n)
  "Return D from 5, -7, 9, -11, ... with Jacobi(D, N) = -1, or NIL if factor
found."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with mag = 5
        with sign = 1
        for d = (* mag sign)
        for j = (%jacobi-symbol d n)
        do (cond
             ((= j -1) (return d))
             ((and (zerop j) (< (gcd (abs d) n) n))
              (return nil)))
           (incf mag 2)
           (setf sign (- sign))))

(defun %halve-mod (x n)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mod (ash (if (oddp x) (+ x n) x) -1) n))

(defun %lucas-double-v (v qk n)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mod (- (* v v) (ash qk 1)) n))

(defun %lucas-chain (d q n m)
  "Compute Lucas sequence (values U_m V_m Q^m) modulo odd N."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with u = 1
        with v = 1
        with qmod = (mod q n)
        with qk = qmod
        for bit-idx from (- (integer-length m) 2) downto 0
        do (psetf u (mod (* u v) n)
                  v (%lucas-double-v v qk n)
                  qk (mod (* qk qk) n))
           (when (logbitp bit-idx m)
             (psetf u (%halve-mod (+ u v) n)
                    v (%halve-mod (+ (* d u) v) n)
                    qk (mod (* qk qmod) n)))
        finally (return (values u v qk))))

(defun %strong-lucas-p (n)
  "Selfridge strong Lucas probable prime test for odd N > 3 (not a square)."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (%exact-isqrt n)
    (return-from %strong-lucas-p nil))
  (let ((d (or (%select-selfridge-d n)
               (return-from %strong-lucas-p nil))))
    (multiple-value-bind (m s) (%split-pow2 (1+ n))
      (multiple-value-bind (u v qk)
          (%lucas-chain d (ash (- 1 d) -2) n m)
        (or (zerop u)
            (zerop v)
            (loop repeat (1- s)
                  do (setf v (%lucas-double-v v qk n)
                           qk (mod (* qk qk) n))
                  thereis (zerop v)))))))

(defun primep (n)
  "Return T if N is prime (deterministic for N < 2^81, Baillie-PSW above)."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (< n 2)
    (return-from primep nil))
  (loop for p across *mr-deterministic-bases*
        do (when (= n p) (return-from primep t))
           (when (zerop (mod n p)) (return-from primep nil)))
  (when (< n #.(* 37 37))
    (return-from primep t))
  (multiple-value-bind (d s) (%split-pow2 (1- n))
    (cond
      ((< n #.(ash 1 32))
       (loop for a across *mr-32-bases*
             never (%mr-witness-word-p n d s a)))
      ((< n #.(ash 1 64))
       (loop for a across *mr-64-bases*
             never (%mr-witness-word-p n d s a)))
      ((< n +mr-12-bound+)
       (loop for a across *mr-deterministic-bases*
             never (%mr-witness-p n d s a)))
      (t
       (and (not (%mr-witness-p n d s 2))
            (%strong-lucas-p n))))))


;;; Factorization: trial division + Pollard-Brent rho

(defun %insert-factor (alist prime exp)
  "Insert (PRIME . EXP) into sorted ascending ALIST, merging exponents."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((null alist) (list (cons prime exp)))
    ((< prime (caar alist)) (cons (cons prime exp) alist))
    ((= prime (caar alist))
     (incf (cdar alist) exp)
     alist)
    (t (cons (car alist) (%insert-factor (cdr alist) prime exp)))))

;; Pollard-Brent over N.  STEP names the function giving the next value after
;; Y, and ACCUMULATE the one multiplying into Q the difference of X and Y.
;; Both work modulo N on values of TYPE.
(defmacro %brent-attempt (n type step accumulate)
  "Run Brent's cycle search for a factor of N; return one, or NIL."
  `(let ((y 2) (q 1) (r 1))
     (declare (type ,type y q)
              (type (integer 1 #.(ash 1 50)) r))
     (loop
       (let ((x y) (ys y) (g 1))
         ;; Brent compares only past the first R steps of a round.
         (dotimes (i r)
           (setf y (,step y)))
         (loop for k of-type (integer 0 #.(ash 1 50)) from 0 below r by 128
               do (setf ys y)
                  (dotimes (j (min 128 (- r k)))
                    (setf y (,step y)
                          q (,accumulate q x y)))
                  (setf g (gcd q ,n))
               until (> g 1))
         (setf r (* 2 r))
         (when (= g ,n)
           ;; Q shared no factor with N before this batch, so one of the
           ;; differences in the batch does, and the loop ends.
           (loop (setf ys (,step ys)
                       g (gcd (abs (- x ys)) ,n))
                 (when (> g 1)
                   (return))))
         (when (> g 1)
           (return (and (< g ,n) g)))))))

(defun %pb-try-word (n c)
  "%PB-TRY-C where N fits in a word."
  (declare (type (unsigned-byte 64) n c))
  ;; The factor is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((c (mod c n)))
    (declare (type (unsigned-byte 64) c))
    (flet ((next (y)
             (declare (type (unsigned-byte 64) y))
             (let ((square (%mulmod y y n)))
               (if (>= square (- n c))
                   (- square (- n c))
                   (+ square c))))
           (times-difference (q x y)
             (declare (type (unsigned-byte 64) q x y))
             (%mulmod q (if (> x y) (- x y) (- y x)) n)))
      (declare (inline next times-difference))
      (%brent-attempt n (unsigned-byte 64) next times-difference))))

(defun %pb-try-big (n c)
  "%PB-TRY-C for a number of any size."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (flet ((next (y) (mod (+ (* y y) c) n))
         ;; The sign of the difference does not change the gcd.
         (times-difference (q x y) (mod (* q (- x y)) n)))
    (%brent-attempt n integer next times-difference)))

(defun %pb-try-c (n c)
  "Run one Pollard-Brent attempt on N with constant C; return factor or NIL."
  ;; The number is of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (typep n '(unsigned-byte 64))
      (%pb-try-word n c)
      (%pb-try-big n c)))

(defun %pollard-brent (n)
  "Find a non-trivial factor of odd composite N > 3."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (%exact-isqrt n)
      (loop for c from 1
            thereis (%pb-try-c n c))))

(defun %factor-composite (n acc)
  "Recursively factor odd N > 1 whose factors exceed +SMALL-PRIME-LIMIT+."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((<= n 1) acc)
    ((primep n) (%insert-factor acc n 1))
    (t
     (let ((d (%pollard-brent n)))
       (multiple-value-bind (q r) (truncate n d)
         (declare (ignore r))
         (if (= d q)
             (dolist (pair (%factor-composite d nil) acc)
               (setf acc (%insert-factor acc (car pair) (* 2 (cdr pair)))))
             (%factor-composite q (%factor-composite d acc))))))))

(defun %trial-divide-word (n start-idx acc)
  "Divide odd 64-bit N by primes from START-IDX onward; return (VALUES N ACC)."
  (declare (type (unsigned-byte 64) n)
           (type fixnum start-idx)
           (type list acc))
  ;; Final boxed N and list consing are expected.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((primes *small-primes*)
        (count (length *small-primes*)))
    (declare (type (simple-array (unsigned-byte 16) (*)) primes)
             (type fixnum count))
    (loop for idx of-type fixnum from start-idx below count
          for p of-type (unsigned-byte 16) = (aref primes idx)
          for p2 of-type fixnum = (* p p)
          while (<= p2 n)
          do (multiple-value-bind (q r) (truncate n p)
               (when (zerop r)
                 (let ((e 1))
                   (declare (type fixnum e))
                   (setf n q)
                   (loop
                     (multiple-value-bind (q2 r2) (truncate n p)
                       (unless (zerop r2) (return))
                       (setf n q2)
                       (incf e)))
                   (push (cons p e) acc)))))
    (values n acc)))

(defun factorize (n)
  "Return sorted ascending alist ((prime . exp) ...) of prime
factors of N >= 0."
  ;; Arbitrary-precision integer arithmetic: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (< n 2)
    (return-from factorize nil))
  (let ((acc nil))
    (when (evenp n)
      (multiple-value-bind (odd tz) (%split-pow2 n)
        (setf n odd)
        (push (cons 2 tz) acc)))
    (if (typep n '(unsigned-byte 64))
        (multiple-value-setq (n acc) (%trial-divide-word n 1 acc))
        (loop with primes = *small-primes*
              with count = (length *small-primes*)
              for idx of-type fixnum from 1 below count
              for p of-type (unsigned-byte 16) = (aref primes idx)
              while (<= (* p p) n)
              do (multiple-value-bind (q r) (truncate n p)
                   (when (zerop r)
                     (let ((e 1))
                       (declare (type fixnum e))
                       (setf n q)
                       (loop
                         (multiple-value-bind (q2 r2) (truncate n p)
                           (unless (zerop r2) (return))
                           (setf n q2)
                           (incf e)))
                       (push (cons p e) acc)
                       (when (typep n '(unsigned-byte 64))
                         (multiple-value-setq (n acc)
                           (%trial-divide-word n (1+ idx) acc))
                         (return)))))))
    (cond
      ((<= n 1) (nreverse acc))
      ((< n #.(* +small-prime-limit+ +small-prime-limit+))
       (nreverse (cons (cons n 1) acc)))
      (t (%factor-composite n (nreverse acc))))))

;;; api.cl ends here

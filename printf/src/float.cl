;;; float.cl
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

;;; printf's number conversions, exactly.  Every value is an integer
;;; (or rational) computation on bignums, rounded half to even as glibc
;;; does in the default rounding mode, so the output of %f %e %g %a on a
;;; long double is the same digit for digit.

;;; Code:

(in-package :printf.api)

(defstruct (flags (:constructor make-flags
                      (&key minus plus space hash zero group)))
  (minus nil :type boolean)
  (plus nil :type boolean)
  (space nil :type boolean)
  (hash nil :type boolean)
  (zero nil :type boolean)
  (group nil :type boolean))

(defun %write-padded (out prefix body width flags &key (zero-ok t))
  "Write PREFIX and BODY padded to WIDTH onto OUT."
  (let* ((len (+ (length prefix) (length body)))
         (pad (max 0 (- width len))))
    (cond ((zerop pad)
           (write-string prefix out)
           (write-string body out))
          ((flags-minus flags)
           (write-string prefix out)
           (write-string body out)
           (loop repeat pad do (write-char #\Space out)))
          ((and (flags-zero flags) zero-ok)
           (write-string prefix out)
           (loop repeat pad do (write-char #\0 out))
           (write-string body out))
          (t
           (loop repeat pad do (write-char #\Space out))
           (write-string prefix out)
           (write-string body out)))))

(defun %pad (prefix body width flags &key (zero-ok t))
  "PREFIX (sign, 0x) and BODY (strings) padded to WIDTH."
  (with-output-to-string (out)
    (%write-padded out prefix body width flags :zero-ok zero-ok)))

(defun %sign-prefix (negative flags)
  (cond (negative "-")
        ((flags-plus flags) "+")
        ((flags-space flags) " ")
        (t "")))


;;; Integers

(defun format-integer (value conv flags width precision)
  "%d %i %u %o %x %X of the integer VALUE.  Returns a string."
  (let* ((signed (or (char= conv #\d) (char= conv #\i)))
         (radix (case conv (#\o 8) ((#\x #\X) 16) (t 10)))
         (negative (and signed (< value 0)))
         (raw (if (and precision (zerop precision) (zerop value))
                  ""
                  (let ((s (write-to-string (abs value)
                                            :base radix :radix nil)))
                    (if (char= conv #\x) (nstring-downcase s) s))))
         (zeros (max 0 (- (or precision 0) (length raw))))
         (grouped (if (and (flags-group flags) (= radix 10))
                      (group-digits raw)
                      raw))
         (octal-zero-p (and (flags-hash flags)
                            (char= conv #\o)
                            (zerop zeros)
                            (or (zerop (length grouped))
                                (char/= (char grouped 0) #\0))))
         (prefix (cond (signed (%sign-prefix negative flags))
                       ((and (flags-hash flags)
                             (or (char= conv #\x) (char= conv #\X))
                             (/= value 0))
                        (if (char= conv #\x) "0x" "0X"))
                       (t "")))
         (body-len (+ (if octal-zero-p 1 0) zeros (length grouped)))
         (pad (max 0 (- (or width 0) (+ (length prefix) body-len))))
         (zero-pad-p (and (flags-zero flags) (null precision))))
    (flet ((write-digits (out)
             (when octal-zero-p (write-char #\0 out))
             (loop repeat zeros do (write-char #\0 out))
             (write-string grouped out)))
      (with-output-to-string (out)
        (cond ((or (zerop pad) (flags-minus flags))
               (write-string prefix out)
               (write-digits out)
               (loop repeat pad do (write-char #\Space out)))
              (zero-pad-p
               (write-string prefix out)
               (loop repeat pad do (write-char #\0 out))
               (write-digits out))
              (t
               (loop repeat pad do (write-char #\Space out))
               (write-string prefix out)
               (write-digits out)))))))


;;; Decimal conversions

(declaim (inline %value %digits))
(defun %value (ld)
  "The exact non-negative value of a finite long double."
  (* (long-double-mantissa ld) (expt 2 (long-double-exponent ld))))

(defun %digits (n)
  (write-to-string n :base 10 :radix nil))

(defun %write-fixed (out v precision hash &key strip)
  "Write V rounded to PRECISION decimals onto OUT.
When STRIP is true and not HASH, omit trailing fractional zeros and any bare
dot."
  (let* ((n (round (* v (expt 10 precision))))
         (s (%digits n))
         (len (length s))
         (lead-zeros (if (<= len precision) (- precision len) 0))
         (frac-start (if (<= len precision) 0 (- len precision)))
         (frac-end len))
    (when (and strip (not hash))
      (let ((last-nz (position-if-not (lambda (c) (char= c #\0))
                                      s :start frac-start :from-end t)))
        (if last-nz
            (setf frac-end (1+ last-nz))
            (setf frac-end frac-start
                  lead-zeros 0))))
    (if (<= len precision)
        (write-char #\0 out)
        (write-string s out :end frac-start))
    (when (or hash (plusp lead-zeros) (> frac-end frac-start))
      (write-char #\. out)
      (loop repeat lead-zeros do (write-char #\0 out))
      (write-string s out :start frac-start :end frac-end))))

(defun %scientific (v precision)
  "V >= 0 as PRECISION+1 significant digits.  Returns (VALUES DIGITS
   EXPONENT) with DIGITS a string of PRECISION+1 characters."
  (if (zerop v)
      (values (make-string (1+ precision) :initial-element #\0) 0)
      (let* ((num (numerator v)) (den (denominator v))
             (x (%log10-estimate (integer-length num) (integer-length den)))
             (low (expt 10 precision))
             (high (* 10 low)))
        (loop
          (let ((n (round (/ v (expt 10 (- x precision))))))
            (cond ((>= n high) (incf x))
                  ((< n low) (decf x))
                  (t (return (values (%digits n) x)))))))))

(defun %decimal-exponent (v)
  "floor(log10 V) for the rational V > 0, exactly."
  (let* ((x (%log10-estimate (integer-length (numerator v))
                             (integer-length (denominator v))))
         (p (expt 10 x)))
    (loop while (>= v (* p 10))
          do (incf x)
             (setf p (* p 10)))
    (loop while (< v p)
          do (decf x)
             (setf p (/ p 10)))
    x))

(defun %write-exponent (out x upper)
  (write-char (if upper #\E #\e) out)
  (write-char (if (< x 0) #\- #\+) out)
  (let ((ax (abs x)))
    (when (< ax 10) (write-char #\0 out))
    (princ ax out)))

(defun %write-e-digits (out d x precision hash upper &key strip)
  "Write scientific digits D (length >= 1) and exponent X onto OUT."
  (write-char (char d 0) out)
  (let ((end (if (and strip (not hash))
                 (let ((nz (position-if-not (lambda (c) (char= c #\0))
                                            d :start 1 :from-end t)))
                   (if nz (1+ nz) 1))
                 (length d))))
    (when (or hash (and (> end 1) (> precision 0)))
      (write-char #\. out)
      (when (> end 1)
        (write-string d out :start 1 :end end))))
  (%write-exponent out x upper))

(defun %write-g-body (out v precision hash upper)
  "Write V in %g form (without sign) onto OUT."
  (let ((p (cond ((null precision) 6)
                 ((zerop precision) 1)
                 (t precision))))
    (multiple-value-bind (d x) (%scientific v (1- p))
      (cond
        ;; glibc quirk: with #, a carry that moves the value from the last
        ;; fixed-notation exponent to the first one of the exponent notation
        ;; leaves no zeros after the point
        ((and hash (plusp v) (= x p) (= (%decimal-exponent v) (1- p)))
         (write-char (char d 0) out)
         (write-char #\. out)
         (%write-exponent out x upper))
        ((and (< x p) (>= x -4))
         (%write-fixed out v (- p 1 x) hash :strip t))
        (t
         (%write-e-digits out d x (1- p) hash upper :strip t))))))

(defun %write-hex-body (out m e precision hash upper)
  "Write %a body after the 0x/0X prefix onto OUT."
  (if (zerop m)
      (progn
        (write-char #\0 out)
        (cond ((and precision (> precision 0))
               (write-char #\. out)
               (loop repeat precision do (write-char #\0 out)))
              (hash (write-char #\. out)))
        (write-char (if upper #\P #\p) out)
        (write-string "+0" out))
      (let* ((exp2 (+ e 60))
             (keep m) (frac-digits 15))
        (when (and precision (< precision 15))
          (let ((shift (* 4 (- 15 precision))))
            (setf keep (round (/ m (expt 2 shift)))
                  frac-digits precision)))
        (let* ((fbits (* 4 frac-digits))
               (lead (ash keep (- fbits)))
               (frac (ldb (byte fbits 0) keep))
               (hex-chars (if upper "0123456789ABCDEF" "0123456789abcdef")))
          (when (>= lead 16)
            (setf lead 1 exp2 (+ exp2 4)))
          (let* ((emit (if (null precision)
                           (loop with trim = 0
                                 while (and (< trim frac-digits)
                                            (zerop (ldb (byte 4 (* 4 trim))
                                                        frac)))
                                 do (incf trim)
                                 finally (return (- frac-digits trim)))
                           frac-digits))
                 (extra (if (and precision (> precision 15))
                            (- precision 15)
                            0)))
            (write-char (char hex-chars lead) out)
            (when (or (plusp emit) (plusp extra) hash)
              (write-char #\. out)
              (loop for idx from (1- frac-digits) downto (- frac-digits emit)
                    do (write-char (char hex-chars
                                         (ldb (byte 4 (* 4 idx)) frac))
                                   out))
              (loop repeat extra do (write-char #\0 out)))
            (write-char (if upper #\P #\p) out)
            (write-char (if (< exp2 0) #\- #\+) out)
            (princ (abs exp2) out))))))

(defun %localize (body group)
  "Return BODY, a number in C form, with the locale's decimal point, and its
integer part grouped if GROUP."
  (let* ((dot (position #\. body))
         (point (when dot (cached-decimal-point *point*)))
         (need-point (and point (string/= point "."))))
    (when (and (not group) (not need-point))
      (return-from %localize body))
    (let* ((end (or dot
                    (position-if-not
                     (lambda (c) (decimal-digit-char-p c :ascii))
                     body)
                    (length body)))
           (whole (if group
                      (group-digits (subseq body 0 end))
                      (subseq body 0 end))))
      (with-output-to-string (out)
        (write-string whole out)
        (cond (need-point
               (write-string point out)
               (write-string body out :start (1+ dot)))
              (t
               (write-string body out :start end)))))))

(defun %finite-body (ld lower upper flags precision)
  "Return the finite LD as the conversion LOWER prints it, without sign
   (and without 0x for %a)."
  (let ((v (%value ld))
        (hash (flags-hash flags)))
    (with-output-to-string (out)
      (ecase lower
        (#\f (%write-fixed out v (or precision 6) hash))
        (#\e (let ((p (or precision 6)))
               (multiple-value-bind (d x) (%scientific v p)
                 (%write-e-digits out d x p hash upper))))
        (#\g (%write-g-body out v precision hash upper))
        (#\a (%write-hex-body out (long-double-mantissa ld)
                              (long-double-exponent ld)
                              precision hash upper))))))

(defun format-float (ld conv flags width precision)
  "%f %F %e %E %g %G %a %A of the long double LD.  Returns a string."
  (let* ((upper (uppercase-char-p conv :ascii))
         (lower (char-downcase conv))
         (sign (%sign-prefix (long-double-sign ld) flags))
         (width (or width 0))
         (special (case (long-double-kind ld)
                    (:inf (if upper "INF" "inf"))
                    (:nan (if upper "NAN" "nan")))))
    (if special
        (%pad sign special width flags :zero-ok nil)
        (let ((body (%finite-body ld lower upper flags precision)))
          (if (char= lower #\a)
              ;; the 0x prefix is part of the body; zero padding goes after it
              (%pad (concatenate 'string sign (if upper "0X" "0x"))
                    (%localize body nil) width flags)
              (let ((text (%localize body (flags-group flags))))
                (%pad sign text
                      ;; glibc counts a UTF-8 separator of several bytes as
                      ;; one column here, though not for integers.
                      (if (utf8-locale-p)
                          (+ width (count-if
                                    (lambda (c) (<= 128 (char-code c) 191))
                                    text))
                          width)
                      flags)))))))

;;; float.cl ends here

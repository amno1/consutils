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

(declaim (optimize (speed 3) (safety 1)))

(defstruct (flags (:constructor make-flags
                      (&key minus plus space hash zero group)))
  (minus nil :type boolean)
  (plus nil :type boolean)
  (space nil :type boolean)
  (hash nil :type boolean)
  (zero nil :type boolean)
  (group nil :type boolean))

(declaim (ftype (function (string string fixnum flags &key (:zero-ok t))
                          (values simple-string &optional))
                %pad)
         (ftype (function (t flags) (values simple-string &optional))
                %sign-prefix)
         (ftype (function ((integer -9223372036854775808 18446744073709551615)
                           (member #\d #\i #\o #\u #\x #\X)
                           flags (or null fixnum) (or null fixnum))
                          (values simple-string &optional))
                format-integer)
         (ftype (function (t) (values rational &optional)) %value)
         (ftype (function (integer) (values simple-string &optional)) %digits)
         (ftype (function (rational (integer 0 #.most-positive-fixnum))
                          (values simple-string simple-string &optional))
                %fixed-digits)
         (ftype (function (rational (integer 0 #.most-positive-fixnum))
                          (values simple-string integer &optional))
                %scientific)
         (ftype (function (rational) (values integer &optional))
                %decimal-exponent)
         (ftype (function (fixnum t) (values simple-string &optional))
                %exponent-string)
         (ftype (function (string) (values simple-string &optional))
                %strip-zeros)
         (ftype (function (integer integer (or null fixnum) t)
                          (values simple-string &optional))
                %hex-body)
         (ftype (function (t (member #\a #\A #\e #\E #\f #\F #\g #\G)
                           flags (or null fixnum) (or null fixnum))
                          (values simple-string &optional))
                format-float))

(defun %pad (prefix body width flags &key (zero-ok t))
  "PREFIX (sign, 0x) and BODY (strings) padded to WIDTH: spaces on the
   left, on the right with -, zeros between with 0."
  (with-cstrings (prefix body)
    (let ((len (+ (length prefix) (length body))))
      (cond ((>= len width) (concatenate 'string prefix body))
            ((flags-minus flags)
             (concatenate 'string prefix body
                          (make-string (- width len) :initial-element #\Space)))
            ((and (flags-zero flags) zero-ok)
             (concatenate 'string prefix
                          (make-string (- width len) :initial-element #\0)
                          body))
            (t (concatenate 'string
                            (make-string (- width len) :initial-element #\Space)
                            prefix body))))))

(defun %sign-prefix (negative flags)
  (cond (negative "-")
        ((flags-plus flags) "+")
        ((flags-space flags) " ")
        (t "")))


;;; Integers

(defun format-integer (value conv flags width precision)
  "%d %i %u %o %x %X of the integer VALUE.  Returns a string."
  ;; Formats 64-bit signed or unsigned values and exact rationals: generic
  ;; arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((signed (or (char= conv #\d) (char= conv #\i)))
         (radix (case conv (#\o 8) ((#\x #\X) 16) (t 10)))
         (negative (and signed (< value 0)))
         (digits (if (and precision (zerop precision) (zerop value))
                     ""
                     (let ((s (write-to-string (abs value) :base radix
                                               :radix nil)))
                       (if (char= conv #\x) (string-downcase s)
                           (string-upcase s)))))
         ;; The precision counts digits, not separators, and the zeros it
         ;; adds are not grouped.
         (zeros (max 0 (- (or precision 0) (length digits))))
         (digits (concatenate 'string
                              (make-string zeros :initial-element #\0)
                              (if (and (flags-group flags) (= radix 10))
                                  (group-digits digits)
                                  digits)))
         (prefix (cond (signed (%sign-prefix negative flags))
                       ((and (flags-hash flags)
                             (or (char= conv #\x) (char= conv #\X))
                             (/= value 0))
                        (if (char= conv #\x) "0x" "0X"))
                       (t ""))))
    (when (and (flags-hash flags) (char= conv #\o)
               (or (zerop (length digits)) (char/= (char digits 0) #\0)))
      (setf digits (concatenate 'string "0" digits)))
    (%pad prefix digits (or width 0) flags :zero-ok (null precision))))


;;; Decimal conversions

(defun %value (ld)
  "The exact non-negative value of a finite long double."
  ;; Exact arithmetic on unbounded integers and rationals: generic arithmetic is
  ;; intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (* (long-double-mantissa ld) (expt 2 (long-double-exponent ld))))

(defun %digits (n)
  (write-to-string n :base 10 :radix nil))

(defun %fixed-digits (v precision)
  "Digits of the rational V >= 0 rounded to PRECISION decimals, as
   (VALUES INTEGER-PART-STRING FRACTION-STRING)."
  ;; Exact arithmetic on unbounded integers and rationals: generic arithmetic is
  ;; intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (round (* v (expt 10 precision))))
         (s (%digits n))
         (s (if (<= (length s) precision)
                (concatenate 'string (make-string (- (1+ precision) (length s))
                                                  :initial-element #\0) s)
                s)))
    (values (subseq s 0 (- (length s) precision))
            (subseq s (- (length s) precision)))))

(defun %scientific (v precision)
  "V >= 0 as PRECISION+1 significant digits.  Returns (VALUES DIGITS
   EXPONENT) with DIGITS a string of PRECISION+1 characters."
  ;; Exact arithmetic on unbounded integers and rationals: generic arithmetic is
  ;; intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (zerop v)
      (values (make-string (1+ precision) :initial-element #\0) 0)
      (let* ((num (numerator v)) (den (denominator v))
             (x (floor (* (- (integer-length num) (integer-length den))
                          0.30102999566398d0)))
             (low (expt 10 precision))
             (high (* 10 low)))
        (loop
          (let ((n (round (/ v (expt 10 (- x precision))))))
            (cond ((>= n high) (incf x))
                  ((< n low) (decf x))
                  (t (return (values (%digits n) x)))))))))

(defun %decimal-exponent (v)
  "floor(log10 V) for the rational V > 0, exactly."
  ;; Exact arithmetic on unbounded integers and rationals: generic arithmetic is
  ;; intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((x (floor (* (- (integer-length (numerator v))
                        (integer-length (denominator v)))
                     0.30102999566398d0))))
    (loop while (>= v (expt 10 (1+ x))) do (incf x))
    (loop while (< v (expt 10 x)) do (decf x))
    x))

(defun %exponent-string (x upper)
  (format nil "~a~a~2,'0d" (if upper "E" "e") (if (< x 0) "-" "+") (abs x)))

(defun %strip-zeros (s)
  "Remove trailing zeros of the fraction in S (and the point if nothing is
left)."
  (with-cstrings (s)
    (if (find #\. s)
        (let ((end (length s)))
          (loop while (char= (char s (1- end)) #\0) do (decf end))
          (when (char= (char s (1- end)) #\.) (decf end))
          (subseq s 0 end))
        s)))

(defun %hex-body (m e precision hash)
  "The part of %a after the sign: 0x8p-3 style."
  ;; Exact arithmetic on unbounded integers and rationals: generic arithmetic is
  ;; intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (zerop m)
      (format nil "0x0~ap+0"
              (cond ((and precision (> precision 0))
                     (concatenate 'string "."
                                  (make-string precision :initial-element #\0)))
                    (hash ".")
                    (t "")))
      (let* ((exp2 (+ e 60))
             (keep m) (frac-digits 15))
        (when (and precision (< precision 15))
          (let ((shift (* 4 (- 15 precision))))
            (setf keep (let ((q (/ m (expt 2 shift)))) (round q))
                  frac-digits precision)))
        (let* ((fbits (* 4 frac-digits))
               (lead (ash keep (- fbits)))
               (frac (ldb (byte fbits 0) keep)))
          (when (>= lead 16)
            (setf lead 1 exp2 (+ exp2 4)))
          (let* ((fs (if (zerop frac-digits) ""
                         (string-downcase
                          (format nil "~v,'0x" frac-digits frac))))
                 (fs (if (and (null precision) (plusp (length fs)))
                         (string-right-trim "0" fs)
                         fs))
                 (fs (if (and precision (> precision 15))
                         (concatenate 'string fs
                                      (make-string (- precision 15)
                                                   :initial-element #\0))
                         fs)))
            (format nil "0x~(~x~)~a~ap~a~d" lead
                    (if (or (plusp (length fs)) hash) "." "")
                    fs (if (< exp2 0) "-" "+") (abs exp2)))))))

(defun %f-body (v precision hash)
  "Return V as %f prints it, without sign."
  ;; V is an exact rational.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((p (or precision 6)))
    (multiple-value-bind (i f) (%fixed-digits v p)
      (format nil "~a~a~a" i (if (or (> p 0) hash) "." "") f))))

(defun %e-body (v precision hash upper)
  "Return V as %e prints it, without sign."
  ;; V is an exact rational.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((p (or precision 6)))
    (multiple-value-bind (d x) (%scientific v p)
      (format nil "~a~a~a~a" (char d 0)
              (if (or (> p 0) hash) "." "")
              (subseq d 1) (%exponent-string x upper)))))

(defun %g-unstripped (v p hash upper)
  "Return V as %g with the precision P prints it, trailing zeros still on."
  ;; V is an exact rational.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (d x) (%scientific v (1- p))
    (cond
      ;; glibc quirk: with #, a carry that moves the value from the last
      ;; fixed-notation exponent to the first one of the exponent notation
      ;; leaves no zeros after the point
      ((and hash (plusp v) (= x p) (= (%decimal-exponent v) (1- p)))
       (format nil "~a.~a" (char d 0) (%exponent-string x upper)))
      ((and (< x p) (>= x -4))
       (multiple-value-bind (i f) (%fixed-digits v (- p 1 x))
         (format nil "~a~a~a" i
                 (if (or (plusp (length f)) hash) "." "")
                 f)))
      (t
       (format nil "~a~a~a~a" (char d 0)
               (if (or (> p 1) hash) "." "")
               (subseq d 1)
               (%exponent-string x upper))))))

(defun %g-body (v precision hash upper)
  "Return V as %g prints it, without sign."
  ;; V is an exact rational.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((p (cond ((null precision) 6)
                  ((zerop precision) 1)
                  (t precision)))
         (s (%g-unstripped v p hash upper))
         (epos (position-if (lambda (c) (find c "eE")) s)))
    (cond (hash s)
          ;; strip zeros of the mantissa, keep the exponent
          (epos (concatenate 'string
                             (%strip-zeros (subseq s 0 epos))
                             (subseq s epos)))
          (t (%strip-zeros s)))))

(defun %decimal-point ()
  "Return the locale's decimal point, asked for once a run."
  ;; The string comes from the C library.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if *point*
      (or (car *point*)
          (setf (car *point*) (nth-value 0 (locale-numeric))))
      (nth-value 0 (locale-numeric))))

(defun %localize (body group)
  "Return BODY, a number in C form, with the locale's decimal point, and its
integer part grouped if GROUP."
  (declare (type string body))
  ;; Strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((end (or (position-if-not #'digit-char-p body) (length body)))
         (whole (subseq body 0 end))
         (rest (subseq body end))
         (point (%decimal-point))
         (dot (position #\. rest)))
    (concatenate 'string
                 (if group (group-digits whole) whole)
                 (if dot
                     (concatenate 'string (subseq rest 0 dot) point
                                  (subseq rest (1+ dot)))
                     rest))))

(defun %finite-body (ld lower upper flags precision)
  "Return the finite LD as the conversion LOWER prints it, without sign."
  ;; V is an exact rational.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((v (%value ld))
        (hash (flags-hash flags)))
    (ecase lower
      (#\f (%f-body v precision hash))
      (#\e (%e-body v precision hash upper))
      (#\g (%g-body v precision hash upper))
      (#\a (%hex-body (long-double-mantissa ld) (long-double-exponent ld)
                      precision hash)))))

(defun format-float (ld conv flags width precision)
  "%f %F %e %E %g %G %a %A of the long double LD.  Returns a string."
  ;; Formats 64-bit signed or unsigned values and exact rationals: generic
  ;; arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((upper (upper-case-p conv))
         (lower (char-downcase conv))
         (sign (%sign-prefix (long-double-sign ld) flags))
         (width (or width 0))
         (special (case (long-double-kind ld)
                    (:inf "inf")
                    (:nan "nan"))))
    (if special
        (%pad sign (if upper (string-upcase special) special) width flags
              :zero-ok nil)
        (let ((body (%finite-body ld lower upper flags precision)))
          (when (and upper (char/= lower #\f))
            (setf body (string-upcase body)))
          (if (char= lower #\a)
              ;; the 0x prefix is part of the body; zero padding goes after it
              (%pad (concatenate 'string sign (subseq body 0 2))
                    (%localize (subseq body 2) nil) width flags)
              (let ((text (%localize body (flags-group flags))))
                (%pad sign text
                      ;; glibc counts a separator of several bytes as one
                      ;; column here, though not for integers.
                      (+ width (count-if (lambda (c) (<= 128 (char-code c) 191))
                                         text))
                      flags)))))))

;;; float.cl ends here

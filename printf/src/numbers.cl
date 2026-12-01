;;; numbers.cl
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

;;; Turning argument strings into numbers, as vstrtoimax, vstrtoumax and
;;; vstrtold do in printf.c.
;;;
;;; The integers are strtoimax(s, &end, 0) with the 64-bit clamping.  The
;;; floating point numbers are long doubles (the x87 80-bit format, 64
;;; bits of mantissa): SBCL has no such type, so a LONG-DOUBLE here is
;;; the exact value as sign, mantissa and exponent, and the rounding of
;;; strtold is done on exact rationals.

;;; Code:

(in-package :printf.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +intmax-max+ (1- (expt 2 63)))
(defconstant +intmax-min+ (- (expt 2 63)))
(defconstant +uintmax-max+ (1- (expt 2 64)))

(deftype byte8 () '(unsigned-byte 8))

(declaim
         (ftype (function (byte8) (values boolean &optional)) %space-p)
         (ftype (function (octets) (values boolean (integer 0) fixnum
                                           &optional)) %scan-integer)
         (ftype (function (octets t)
                          (values integer (or null keyword) (or null octets)
                                  &optional))
                parse-integer-argument)
         (ftype
          (function (octets fixnum simple-string) (values boolean &optional))
          %starts-with-ci))

(defun %space-p (b)
  (or (= b 32) (<= 9 b 13)))

(defun %scan-integer (s)
  "strtol-like scan of the octets S with base 0.  Returns (VALUES
   NEGATIVE-P MAGNITUDE END) where END is S's start when nothing parsed."
  ;; Exact arithmetic on unbounded integers and rationals: generic arithmetic is
  ;; intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (length s)) (i 0) (neg nil))
    (declare (type fixnum n i))
    (loop while (and (< i n) (%space-p (aref s i))) do (incf i))
    (when (and (< i n) (find (aref s i) '(43 45)))
      (setf neg (= (aref s i) 45))
      (incf i))
    (let ((base 10))
      (declare (type (member 8 10 16) base))
      (cond
        ((and (< (1+ i) n) (= (aref s i) 48) (find (aref s (1+ i)) '(120 88))
              (< (+ i 2) n) (%hexp (aref s (+ i 2))))
         (setf base 16 i (+ i 2)))
        ((and (< i n) (= (aref s i) 48))
         (setf base 8)))
      (let ((v 0) (any nil))
        (declare (type (integer 0) v))
        (loop while (and (< i n)
                         (let ((d (%hexp (aref s i)))) (and d (< d base))))
              do (setf v (+ (* v base) (the (integer 0 15) (%hexp (aref s i))))
                       any t)
                 (incf i))
        (if any
            (values neg v i)
            ;; "0x" with no hex digit parses the 0; nothing at all parses
            ;; nothing
            (if (= base 8)
                (values neg 0 i)
                (values nil 0 0)))))))

(defun parse-integer-argument (s signed)
  "vstrtoimax (SIGNED) or vstrtoumax of the octets S, character
   constants included.  Returns (VALUES VALUE PROBLEM TRAILING) where
   PROBLEM is NIL, :EXPECTED-NUMERIC, :RANGE or :NOT-COMPLETE, and
   TRAILING the ignored octets after a character constant."
  ;; Exact arithmetic on unbounded integers and rationals: generic arithmetic is
  ;; intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (length s)))
    (declare (type fixnum n))
    (if (and (> n 1) (or (= (aref s 0) 34) (= (aref s 0) 39)))
        ;; 'c : the value of the character after the quote
        (let* ((b (aref s 1))
               (len 1)
               (val b))
          (when (and (utf8-locale-p) (>= b #xC2))
            (let* ((want (cond ((< b #xE0) 2) ((< b #xF0) 3) (t 4)))
                   (end (min n (+ 1 want))))
              (when (= (- end 1) want)
                (let ((str (ignore-errors
                             (sb-ext:octets-to-string
                              s :start 1 :end end
                              :external-format '(:utf-8
                                                 :replacement #\?)))))
                  (when (and str (= (length str) 1) (char/= (char str 0) #\?))
                    (setf val (char-code (char str 0)) len want))))))
          (values val nil (and (< (+ 1 len) n) (subseq s (+ 1 len)))))
        (multiple-value-bind (neg mag end) (%scan-integer s)
          (cond
            ((zerop end) (values 0 :expected-numeric nil))
            (t
             (let* ((v (if neg (- mag) mag))
                    (range-p nil))
               (if signed
                   (cond ((> v +intmax-max+) (setf v +intmax-max+ range-p t))
                         ((< v +intmax-min+) (setf v +intmax-min+ range-p t)))
                   (cond
                     ((> mag +uintmax-max+) (setf v +uintmax-max+ range-p t))
                     (neg (setf v (ldb (byte 64 0) v)))))
               (cond (range-p (values v :range nil))
                     ((< end n) (values (if signed v (ldb (byte 64 0) v))
                                        :not-complete nil))
                     (t (values (if signed v (ldb (byte 64 0) v)) nil
                                nil))))))))))


;;; Long doubles

(defstruct
    (long-double (:constructor make-long-double (kind sign mantissa exponent)))
  "KIND is :FINITE (value MANTISSA * 2^EXPONENT, zero included), :INF or
   :NAN.  SIGN is true for negative."
  kind sign (mantissa 0) (exponent 0))

(defconstant +ld-min-exponent+ -16445
  "Exponent of the least significant bit of the smallest denormal.")
(defconstant +ld-max-exponent+ 16320
  "Largest exponent for a 64-bit mantissa with the top bit set.")

(declaim (ftype (function (t rational) (values t (or null keyword) &optional))
                %round-to-long-double)
         (ftype (function (octets) (values t (or null keyword) (or null octets)
                                           &optional))
                parse-long-double))

(defun %round-to-long-double (sign rational)
  "Round the non-negative RATIONAL to 64 bits of mantissa (nearest even),
   with the long double exponent range.  Returns (VALUES LONG-DOUBLE
   PROBLEM): PROBLEM is :RANGE for an overflow, for a denormal that is
   not exact and for an underflow to zero."
  ;; Exact arithmetic on unbounded integers and rationals: generic arithmetic is
  ;; intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (zerop rational)
      (values (make-long-double :finite sign 0 0) nil)
      (let* ((num (numerator rational)) (den (denominator rational))
             ;; exponent so that 2^63 <= rational / 2^e2 < 2^64
             (e2 (- (- (integer-length num) (integer-length den)) 64)))
        (when (< (/ rational (expt 2 e2)) (expt 2 63)) (incf e2))
        (when (>= (/ rational (expt 2 e2)) (expt 2 64)) (incf e2))
        (let ((denormal (< e2 +ld-min-exponent+)))
          (when denormal (setf e2 +ld-min-exponent+))
          (let* ((q (/ rational (expt 2 e2)))
                 (m (round q))
                 (exact (= q m)))
            (when (= m (expt 2 64)) (setf m (expt 2 63)) (incf e2))
            (cond ((> e2 +ld-max-exponent+)
                   (values (make-long-double :inf sign 0 0) :range))
                  ((zerop m)
                   (values (make-long-double :finite sign 0 0) :range))
                  (t (values (make-long-double :finite sign m e2)
                             (and denormal (not exact) :range)))))))))

(defun %starts-with-ci (s i word)
  (declare (type octets s)
           (type fixnum i)
           (type simple-string word))
  (and (<= (+ i (length word)) (length s))
       (loop for k from 0 below (length word)
             always (let ((b (aref s (+ i k))))
                      ;; WORD is lower case ASCII
                      (= (if (<= 65 b 90) (+ b 32) b)
                         (char-code (char word k)))))))

(defun %skip-space-sign (s)
  "Return the index after the blanks and sign of S, and true if negative."
  ;; Indexes are returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (type octets s))
  (loop with i of-type fixnum = 0
        while (and (< i (length s)) (%space-p (aref s i)))
        do (incf i)
        finally (return
                  (if (and (< i (length s)) (find (aref s i) '(43 45)))
                      (values (1+ i) (= (aref s i) 45))
                      (values i nil)))))

(defun %nan-end (s i)
  "Return where a NaN, with its (payload), that begins at I of S ends."
  ;; Indexes are returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (type octets s)
           (type fixnum i))
  (let ((end (+ i 3)))
    (when (and (< end (length s)) (= (aref s end) 40))
      (let ((close (position 41 s :start end)))
        (when (and close
                   (every (lambda (b)
                            (or (<= 48 b 57) (<= 65 b 90)
                                (<= 97 b 122) (= b 95)))
                          (subseq s (1+ end) close)))
          (setf end (1+ close)))))
    end))

(defun %special-long-double (s i negative)
  "Return an infinity or NaN named at I of S and where it ends, or NIL."
  ;; Indexes are returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (type octets s)
           (type fixnum i))
  (cond ((%starts-with-ci s i "infinity")
         (values (make-long-double :inf negative 0 0) (+ i 8)))
        ((%starts-with-ci s i "inf")
         (values (make-long-double :inf negative 0 0) (+ i 3)))
        ((%starts-with-ci s i "nan")
         (values (make-long-double :nan negative 0 0) (%nan-end s i)))))

(declaim (inline %radix-digit))
(defun %radix-digit (byte radix)
  "Return the value of BYTE as a digit of RADIX, or NIL."
  (declare (type byte8 byte)
           (type (member 10 16) radix))
  (let ((digit (%hexp byte)))
    (and digit (< digit radix) digit)))

(defun %scan-digits (s i radix mantissa)
  "Add the digits of RADIX from I of S to MANTISSA.

Returns the mantissa, the index after the digits and how many there were."
  (declare (type octets s)
           (type fixnum i)
           (type (member 10 16) radix))
  ;; Mantissas are integers of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with j of-type fixnum = i
        for digit = (and (< j (length s)) (%radix-digit (aref s j) radix))
        while digit
        do (setf mantissa (+ (* mantissa radix) digit))
           (incf j)
        finally (return (values mantissa j (- j i)))))

(defun %scan-mantissa (s i radix)
  "Read digits of RADIX with at most one point from I of S.

Returns the mantissa, the end, minus the number of fraction digits and true if
there was any digit."
  (declare (type octets s)
           (type fixnum i)
           (type (member 10 16) radix))
  ;; Mantissas are integers of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (mantissa end digits) (%scan-digits s i radix 0)
    (if (not (and (< end (length s)) (= (aref s end) 46)))
        (values mantissa end 0 (plusp digits))
        (multiple-value-bind (all stop more)
            (%scan-digits s (1+ end) radix mantissa)
          ;; A point without a digit on either side is not part of it.
          (if (plusp (+ digits more))
              (values all stop (- more) t)
              (values mantissa end 0 nil))))))

(defun %scan-ld-number (s i)
  "Read the digits of the number at I of S.

Returns true if it is hexadecimal, the mantissa, the scale, the end and true
if it is a number at all."
  (declare (type octets s)
           (type fixnum i))
  ;; Mantissas are integers of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((hex (and (< (1+ i) (length s))
                  (= (aref s i) 48)
                  (find (aref s (1+ i)) '(120 88)))))
    (multiple-value-bind (mantissa end scale any)
        (%scan-mantissa s (if hex (+ i 2) i) (if hex 16 10))
      (cond ((and hex (not any))
             ;; "0x" alone: the 0 is the number
             (values nil 0 0 (1+ i) t))
            (t (values (and hex t) mantissa scale end any))))))

(defun %scan-ld-exponent (s i hex)
  "Return the exponent at I of S and the index after it, or 0 and I."
  ;; Indexes are returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (type octets s)
           (type fixnum i))
  (let ((n (length s))
        (j (1+ i)))
    (if (not (and (< i n) (find (aref s i) (if hex '(112 80) '(101 69)))))
        (values 0 i)
        (let ((negative (and (< j n) (= (aref s j) 45))))
          (when (and (< j n) (find (aref s j) '(43 45)))
            (incf j))
          (loop with value of-type (integer 0 100000000) = 0
                with k of-type fixnum = j
                while (and (< k n) (<= 48 (aref s k) 57))
                do (setf value (min 100000000
                                    (+ (* value 10) (- (aref s k) 48))))
                   (incf k)
                finally (return
                          (if (= k j)
                              (values 0 i)
                              (values (if negative (- value) value) k))))))))

(defun %long-double-from (negative mantissa scale exponent hex)
  "Return the long double for what was read, and :RANGE if it is out of it."
  ;; Exact arithmetic on unbounded integers and rationals.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((bits (integer-length mantissa))
         (power (if hex (+ (* 4 scale) exponent) (+ scale exponent)))
         ;; hopeless magnitudes are found without building the number
         (size (if hex (+ power bits) (+ power (* 0.30103 bits))))
         (high (if hex 17000 5000))
         (low (if hex -17000 -5100)))
    (cond
      ((zerop mantissa) (values (make-long-double :finite negative 0 0) nil))
      ((> size high) (values (make-long-double :inf negative 0 0) :range))
      ((< size low) (values (make-long-double :finite negative 0 0) :range))
      (t (%round-to-long-double
          negative (* mantissa (expt (if hex 2 10) power)))))))

(defun %strtold (s)
  "Read the number at the start of the octets S.

Returns the long double, a problem or NIL and the index after the number, which
is NIL if there is none."
  (declare (type octets s))
  ;; Exact arithmetic on unbounded integers and rationals.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (i negative) (%skip-space-sign s)
    (multiple-value-bind (special end) (%special-long-double s i negative)
      (if special
          (values special nil end)
          (multiple-value-bind (hex mantissa scale stop any)
              (%scan-ld-number s i)
            (if (not any)
                (values (make-long-double :finite nil 0 0) nil nil)
                (multiple-value-bind (exponent after)
                    (%scan-ld-exponent s stop hex)
                  (multiple-value-bind (ld problem)
                      (%long-double-from negative mantissa scale exponent hex)
                    (values ld problem after)))))))))

(defun %locale-strtold (s)
  "strtold of S, taking the locale's decimal point as well as a period: of the
two readings, the one that goes further."
  (declare (type octets s))
  ;; The values are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (ld problem end) (%strtold s)
    (let* ((point (nth-value 0 (locale-numeric)))
           (code (and point (= (length point) 1) (char-code (char point 0))))
           (at (and code (/= code 46) (position code s))))
      (if at
          (let ((copy (copy-seq s)))
            (setf (aref copy at) 46)
            (multiple-value-bind (ld2 problem2 end2) (%strtold copy)
              (if (and end2 (> end2 (or end 0)))
                  (values ld2 problem2 end2)
                  (values ld problem end))))
          (values ld problem end)))))

(defun parse-long-double (s)
  "strtold of the octets S.  Returns (VALUES LONG-DOUBLE PROBLEM TRAILING)
   as PARSE-INTEGER-ARGUMENT does."
  ;; Exact arithmetic on unbounded integers and rationals: generic arithmetic is
  ;; intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (and (> (length s) 1) (or (= (aref s 0) 34) (= (aref s 0) 39)))
      (multiple-value-bind (v problem trailing) (parse-integer-argument s t)
        (declare (ignore problem))
        (values (make-long-double :finite (< v 0) (abs v) 0) nil trailing))
      (multiple-value-bind (ld problem end) (%locale-strtold s)
        (values ld
                (cond ((null end) :expected-numeric)
                      (problem)
                      ((< end (length s)) :not-complete))
                nil))))

;;; numbers.cl ends here

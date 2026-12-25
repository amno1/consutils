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

(defconstant +2^63+ (ash 1 63))
(defconstant +2^64+ (ash 1 64))
(defconstant +log10-2+ 0.30102999566398d0)

(defun %log10-estimate (num-bits den-bits)
  "Approximate floor(log10 (2^(NUM-BITS - DEN-BITS)))."
  (floor (* (- num-bits den-bits) +log10-2+)))

(defun %digit-weight (ch radix)
  "Return numeric weight of ASCII character CH in RADIX (8, 10, or 16), or
NIL."
  (ecase radix
    (8 (octal-digit-char-p ch))
    (10 (and (decimal-digit-char-p ch :ascii)
             (- (char-code ch) #.(char-code #\0))))
    (16 (hex-digit-char-p ch))))

(defun %char-constant-p (s)
  "Return true if octet vector S begins with a character-constant quote."
  (and (> (length s) 1)
       (or (= (aref s 0) #.(char-code #\"))
           (= (aref s 0) #.(char-code #\')))))

(defun %skip-space-sign (s)
  "Return the index after the blanks and sign of S, and true if negative."
  (let* ((n (length s))
         (i (or (position-if-not
                 (lambda (b) (whitespace-char-p (code-char b) :ascii))
                 s)
                n)))
    (if (and (< i n)
             (or (= (aref s i) #.(char-code #\+))
                 (= (aref s i) #.(char-code #\-))))
        (values (1+ i) (= (aref s i) #.(char-code #\-)))
        (values i nil))))

(defun %scan-integer (s)
  "strtol-like scan of the octets S with base 0.  Returns (VALUES
   NEGATIVE-P MAGNITUDE END) where END is S's start when nothing parsed."
  (let ((n (length s)))
    (multiple-value-bind (i neg) (%skip-space-sign s)
      (let ((base 10))
        (cond
          ((and (< (1+ i) n)
                (= (aref s i) #.(char-code #\0))
                (or (= (aref s (1+ i)) #.(char-code #\x))
                    (= (aref s (1+ i)) #.(char-code #\X)))
                (< (+ i 2) n)
                (hex-digit-char-p (code-char (aref s (+ i 2)))))
           (setf base 16 i (+ i 2)))
          ((and (< i n) (= (aref s i) #.(char-code #\0)))
           (setf base 8)))
        (let ((v 0) (any nil))
          (loop for d = (and (< i n)
                             (%digit-weight (code-char (aref s i)) base))
                while d
                do (when (<= v +ulong-max+)
                     (setf v (+ (* v base) d)))
                   (setf any t)
                   (incf i))
          ;; A leading 0 is a digit itself, so only base 10 can find none.
          (if any
              (values neg v i)
              (values nil 0 0)))))))

(defun parse-integer-argument (s signed)
  "vstrtoimax (SIGNED) or vstrtoumax of the octets S, character
   constants included.  Returns (VALUES VALUE PROBLEM TRAILING) where
   PROBLEM is NIL, :EXPECTED-NUMERIC, :RANGE or :NOT-COMPLETE, and
   TRAILING the ignored octets after a character constant."
  (let ((n (length s)))
    (if (%char-constant-p s)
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
                              :external-format +utf8-replacement-format+))))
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
                   (cond ((> v +long-max+) (setf v +long-max+ range-p t))
                         ((< v (- -1 +long-max+))
                          (setf v (- -1 +long-max+) range-p t)))
                   (cond
                     ((> mag +ulong-max+) (setf v +ulong-max+ range-p t))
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

(defun %round-to-long-double (sign rational)
  "Round the non-negative RATIONAL to 64 bits of mantissa (nearest even),
   with the long double exponent range.  Returns (VALUES LONG-DOUBLE
   PROBLEM): PROBLEM is :RANGE for an overflow, for a denormal that is
   not exact and for an underflow to zero."
  (if (zerop rational)
      (values (make-long-double :finite sign 0 0) nil)
      (let* ((num (numerator rational)) (den (denominator rational))
             ;; exponent so that 2^63 <= rational / 2^e2 < 2^64
             (e2 (- (- (integer-length num) (integer-length den)) 64))
             (scale (expt 2 e2)))
        (when (>= (/ rational scale) +2^64+)
          (incf e2)
          (setf scale (* scale 2)))
        (let ((denormal (< e2 +ld-min-exponent+)))
          (when denormal
            (setf e2 +ld-min-exponent+
                  scale (expt 2 +ld-min-exponent+)))
          (let* ((q (/ rational scale))
                 (m (round q))
                 (exact (= q m)))
            (when (= m +2^64+)
              (setf m +2^63+)
              (incf e2))
            (cond ((> e2 +ld-max-exponent+)
                   (values (make-long-double :inf sign 0 0) :range))
                  ((zerop m)
                   (values (make-long-double :finite sign 0 0) :range))
                  (t (values (make-long-double :finite sign m e2)
                             (and denormal (not exact) :range)))))))))

(defun %starts-with-ci (s i word)
  (and (<= (+ i (length word)) (length s))
       (loop for k from 0 below (length word)
             always (let ((b (aref s (+ i k))))
                      ;; WORD is lower case ASCII
                      (= (if (<= #.(char-code #\A) b #.(char-code #\Z))
                             (+ b 32)
                             b)
                         (char-code (char word k)))))))

(defun %nan-end (s i)
  "Return where a NaN, with its (payload), that begins at I of S ends."
  (let ((end (+ i 3)))
    (when (and (< end (length s)) (= (aref s end) #.(char-code #\()))
      (let ((close (position #.(char-code #\)) s :start end)))
        (when (and close
                   (loop for k from (1+ end) below close
                         always (word-char-p (code-char (aref s k)) :ascii)))
          (setf end (1+ close)))))
    end))

(defun %special-long-double (s i negative)
  "Return an infinity or NaN named at I of S and where it ends, or NIL."
  (cond ((%starts-with-ci s i "infinity")
         (values (make-long-double :inf negative 0 0) (+ i 8)))
        ((%starts-with-ci s i "inf")
         (values (make-long-double :inf negative 0 0) (+ i 3)))
        ((%starts-with-ci s i "nan")
         (values (make-long-double :nan negative 0 0) (%nan-end s i)))))

(defun %scan-digits (s i radix mantissa)
  "Add the digits of RADIX from I of S to MANTISSA.

Returns the mantissa, the index after the digits and how many there were."
  (loop with j = i
        with n = (length s)
        for digit = (and (< j n) (%digit-weight (code-char (aref s j)) radix))
        while digit
        do (setf mantissa (+ (* mantissa radix) digit))
           (incf j)
        finally (return (values mantissa j (- j i)))))

(defun %scan-mantissa (s i radix)
  "Read digits of RADIX with at most one point from I of S.

Returns the mantissa, the end, minus the number of fraction digits and true if
there was any digit."
  (multiple-value-bind (mantissa end digits) (%scan-digits s i radix 0)
    (if (not (and (< end (length s)) (= (aref s end) #.(char-code #\.))))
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
  (let ((hex (and (< (1+ i) (length s))
                  (= (aref s i) #.(char-code #\0))
                  (or (= (aref s (1+ i)) #.(char-code #\x))
                      (= (aref s (1+ i)) #.(char-code #\X))))))
    (multiple-value-bind (mantissa end scale any)
        (%scan-mantissa s (if hex (+ i 2) i) (if hex 16 10))
      (cond ((and hex (not any))
             ;; "0x" alone: the 0 is the number
             (values nil 0 0 (1+ i) t))
            (t (values (and hex t) mantissa scale end any))))))

(defun %scan-ld-exponent (s i hex)
  "Return the exponent at I of S and the index after it, or 0 and I."
  (let ((n (length s))
        (j (1+ i)))
    (if (not (and (< i n)
                  (if hex
                      (or (= (aref s i) #.(char-code #\p))
                          (= (aref s i) #.(char-code #\P)))
                      (or (= (aref s i) #.(char-code #\e))
                          (= (aref s i) #.(char-code #\E))))))
        (values 0 i)
        (let ((negative (and (< j n) (= (aref s j) #.(char-code #\-)))))
          (when (and (< j n)
                     (or (= (aref s j) #.(char-code #\+))
                         (= (aref s j) #.(char-code #\-))))
            (incf j))
          (loop with value = 0
                with k = j
                while (and (< k n)
                           (decimal-digit-char-p (code-char (aref s k))
                                                 :ascii))
                do (setf value (min 100000000
                                    (+ (* value 10)
                                       (- (aref s k) #.(char-code #\0)))))
                   (incf k)
                finally (return
                          (if (= k j)
                              (values 0 i)
                              (values (if negative (- value) value) k))))))))

(defun %long-double-from (negative mantissa scale exponent hex)
  "Return the long double for what was read, and :RANGE if it is out of it."
  (let* ((bits (integer-length mantissa))
         (power (if hex (+ (* 4 scale) exponent) (+ scale exponent)))
         ;; hopeless magnitudes are found without building the number
         (size (if hex (+ power bits) (+ power (* +log10-2+ bits))))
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
  (multiple-value-bind (ld problem end) (%strtold s)
    (let* ((point (cached-decimal-point *point*))
           (point-bytes (and point (plusp (length point))
                             (string/= point ".") (string-bytes point)))
           (at (and point-bytes (search point-bytes s))))
      (if at
          (let* ((plen (length point-bytes))
                 (copy (make-array (+ (- (length s) plen) 1)
                                   :element-type '(unsigned-byte 8))))
            (replace copy s :end1 at :end2 at)
            (setf (aref copy at) #.(char-code #\.))
            (replace copy s :start1 (1+ at) :start2 (+ at plen))
            (multiple-value-bind (ld2 problem2 end2) (%strtold copy)
              (when (and end2 (> end2 at))
                (incf end2 (1- plen)))
              (if (and end2 (> end2 (or end 0)))
                  (values ld2 problem2 end2)
                  (values ld problem end))))
          (values ld problem end)))))

(defun parse-long-double (s)
  "strtold of the octets S.  Returns (VALUES LONG-DOUBLE PROBLEM TRAILING)
   as PARSE-INTEGER-ARGUMENT does."
  (if (%char-constant-p s)
      (multiple-value-bind (v problem trailing) (parse-integer-argument s t)
        (declare (ignore problem))
        ;; Normalized like any other, which %a shows.
        (values (%round-to-long-double (< v 0) (abs v)) nil trailing))
      (multiple-value-bind (ld problem end) (%locale-strtold s)
        (values ld
                (cond ((null end) :expected-numeric)
                      (problem)
                      ((< end (length s)) :not-complete))
                nil))))

;;; numbers.cl ends here

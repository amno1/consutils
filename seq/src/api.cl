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

;;; Operand parsing, printf format validation, fast arbitrary-precision integer
;;; sequence output (seq-fast), and general exact-rational / snprintf
;;; formatting.

;;; Code:

(in-package :seq.api)

(declaim (optimize (speed 3) (safety 1)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defconstant +pos-inf-dbl+ (sb-kernel:make-double-float #x7ff00000 0))
  (defconstant +neg-inf-dbl+ (sb-kernel:make-double-float -1048576 0))
  (defconstant +neg-zero-dbl+ (sb-kernel:make-double-float -2147483648 0)))
(defconstant +long-max+ 9223372036854775807)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (seq-operand (:copier nil))
    ;; VALUE is a rational, :POS-INF, or :NEG-INF.
    (value 0)
    (minus-zero-p nil :type boolean)
    (width 0 :type integer)
    ;; Integer >= 0 for fixed-point decimals, or NIL for %g fallback (INT_MAX in
    ;; seq.c).
    (precision nil :type (or null integer))))

;;; strtod syntax

(defun %special-number (tail neg-p)
  "Return the values of %PARSE-CL-NUMBER if TAIL names an infinity or NaN."
  (declare (type cstring tail))
  (cond
    ((or (string-equal tail "inf") (string-equal tail "infinity"))
     (values (if neg-p :neg-inf :pos-inf) :inf neg-p))
    ((or (string-equal tail "nan")
         (and (>= (length tail) 4)
              (string-equal tail "nan(" :end1 4)
              (char= (char tail (1- (length tail))) #\))))
     (values nil :nan neg-p))
    (t (values nil nil nil))))

(declaim (inline %digit-in-radix))
(defun %digit-in-radix (char radix)
  "Return the value of CHAR as a digit of RADIX, 10 or 16, or NIL."
  (declare (type character char)
           (type (member 10 16) radix))
  (if (= radix 16)
      (%hexp (char-code char))
      (and (c-isdigit-p char)
           (- (char-code char) (char-code #\0)))))

(defun %scan-mantissa (str start radix)
  "Read the digits of RADIX, with at most one period, from START of STR.

Returns the integer the digits write, how many there are, how many of them
follow the period, and the index after them."
  (declare (type cstring str)
           (type fixnum start)
           (type (member 10 16) radix))
  ;; Mantissas are integers of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with mant = 0
        with digits of-type fixnum = 0
        with fraction of-type fixnum = 0
        with dot = nil
        with j of-type fixnum = start
        while (< j (length str))
        do (let* ((c (char str j))
                  (digit (%digit-in-radix c radix)))
             (cond
               ((and (not dot) (char= c #\.))
                (setf dot t))
               (digit
                (setf mant (+ (* mant radix) digit))
                (incf digits)
                (when dot
                  (incf fraction)))
               (t (loop-finish))))
           (incf j)
        finally (return (values mant digits fraction j))))

(defun %scan-exponent (str start marker)
  "Read the exponent, if STR has the letter MARKER at START.

Returns the exponent, 0 if there is none, and the index after it.  The
exponent is NIL if the letter has no digits after it."
  (declare (type cstring str)
           (type fixnum start)
           (type character marker))
  ;; Exponents are integers of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((len (length str))
        (j start)
        (sign 1))
    (declare (type fixnum j))
    (if (not (and (< j len) (char-equal (char str j) marker)))
        (values 0 start)
        (progn
          (incf j)
          (when (and (< j len) (find (char str j) "+-"))
            (when (char= (char str j) #\-)
              (setf sign -1))
            (incf j))
          (let ((end (or (position-if-not #'c-isdigit-p str :start j) len)))
            (if (= end j)
                (values nil end)
                (values (* sign (parse-integer str :start j :end end))
                        end)))))))

(defun %scaled-number (mant base shift high low neg-p)
  "Return the values of %PARSE-CL-NUMBER for MANT times BASE to SHIFT.

Shifts above HIGH give an infinity and shifts below LOW give zero."
  ;; Operands are exact rationals of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((zerop mant) (values 0 :finite neg-p))
    ((> shift high) (values (if neg-p :neg-inf :pos-inf) :inf neg-p))
    ((< shift low) (values 0 :finite neg-p))
    (t
     (let* ((scale (expt base (abs shift)))
            (magnitude (if (>= shift 0) (* mant scale) (/ mant scale)))
            (value (if neg-p (- magnitude) magnitude)))
       (values value :finite (and neg-p (zerop value)))))))

(defun %parse-float-digits (str start hex-p neg-p)
  "Parse the digits and exponent of a number from START of STR.

HEX-P says they are hexadecimal, the 0x already passed."
  (declare (type cstring str)
           (type fixnum start))
  ;; Operands are exact rationals of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (mant digits fraction end)
      (%scan-mantissa str start (if hex-p 16 10))
    (multiple-value-bind (exponent stop)
        (%scan-exponent str end (if hex-p #\p #\e))
      (cond
        ((or (zerop digits) (null exponent) (/= stop (length str)))
         (values nil :invalid nil))
        ;; A hex exponent counts bits, and each hex digit is four of them.
        (hex-p
         (%scaled-number mant 2 (- exponent (* 4 fraction))
                         16384 -16450 neg-p))
        (t
         (%scaled-number mant 10 (- exponent fraction) 5000 -5000 neg-p))))))

(defun %parse-cl-number (str)
  "Parse STR via C-locale strtod/strtold rules.
Returns (values value kind minus-zero-p), where kind is :FINITE, :INF, :NAN,
or :INVALID."
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let* ((len (length str))
           (sign (or (position-if-not #'c-isspace-p str) len))
           (neg-p (and (< sign len) (char= (char str sign) #\-)))
           (i (if (and (< sign len) (find (char str sign) "+-"))
                  (1+ sign)
                  sign)))
      (if (>= i len)
          (values nil :invalid nil)
          (multiple-value-bind (value kind minus)
              (%special-number (subseq str i) neg-p)
            (cond
              (kind (values value kind minus))
              ((and (<= (+ i 2) len)
                    (char= (char str i) #\0)
                    (char-equal (char str (1+ i)) #\x))
               (%parse-float-digits str (+ i 2) t neg-p))
              (t (%parse-float-digits str i nil neg-p))))))))

(defun scan-arg (arg)
  "Parse command-line operand ARG into a SEQ-OPERAND; returns (values op
error-kind)."
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (arg)
    (multiple-value-bind (val kind minus-zero-p) (%parse-cl-number arg)
      (ecase kind
        (:invalid (return-from scan-arg (values nil :invalid)))
        (:nan (return-from scan-arg (values nil :nan)))
        ((:finite :inf)
         (let* ((len (length arg))
                (start (loop for k from 0 below len
                             while (or (c-isspace-p (char arg k))
                                       (char= (char arg k) #\+))
                             finally (return k)))
                (s (subseq arg start))
                (slen (length s))
                (dp (position #\. s))
                (has-p (or (position #\p s) (position #\P s)))
                (has-x (or (position #\x s) (position #\X s)))
                (width 0)
                (prec (when (and (not dp) (not has-p)) 0)))
           (when (and (not has-x) (eq kind :finite))
             (let ((frac-len 0)
                   (epos (or (position #\e s) (position #\E s))))
               (setf width slen)
               (when dp
                 (setf frac-len (- (or epos slen) (1+ dp))
                       prec frac-len)
                 (incf width
                       (if (zerop frac-len)
                           -1
                           (if (or (zerop dp)
                                   (not (c-isdigit-p (char s (1- dp)))))
                               1
                               0))))
               (when epos
                 (let ((exponent (max (parse-integer s :start (1+ epos))
                                      (- +long-max+))))
                   (when prec
                     (incf prec (if (< exponent 0)
                                    (- exponent)
                                    (- (min prec exponent)))))
                   (decf width (- slen epos))
                   (cond
                     ((< exponent 0)
                      (if dp
                          (when (= epos (1+ dp)) (incf width))
                          (incf width))
                      (setf exponent (- exponent)))
                     (t
                      (when (and dp (eql prec 0) (plusp frac-len))
                        (decf width))
                      (decf exponent (min frac-len exponent))))
                   (incf width exponent)))))
           (values (make-seq-operand :value val
                                     :minus-zero-p minus-zero-p
                                     :width width
                                     :precision prec)
                   nil)))))))

(defun validate-format (fmt)
  "Validate printf format FMT for seq; returns a double-compatible C format
string or signals an error diagnostic and exits 1."
  (with-cstrings (fmt)
    (let ((len (length fmt))
          (i 0))
      (loop
        (when (>= i len)
          (diag "format ~a has no % directive" (quote-arg fmt))
          (maybe-exit +exit-failure+))
        (cond
          ((char/= (char fmt i) #\%) (incf i))
          ((and (< (1+ i) len) (char= (char fmt (1+ i)) #\%)) (incf i 2))
          (t (return))))
      (incf i)
      (loop while (and (< i len) (find (char fmt i) "-+#0 '")) do (incf i))
      (loop while (and (< i len) (c-isdigit-p (char fmt i))) do (incf i))
      (when (and (< i len) (char= (char fmt i) #\.))
        (incf i)
        (loop while (and (< i len) (c-isdigit-p (char fmt i))) do (incf i)))
      (let ((len-mod-off i)
            (has-l (and (< i len) (char= (char fmt i) #\L))))
        (when has-l (incf i))
        (when (>= i len)
          (diag "format ~a ends in %" (quote-arg fmt))
          (maybe-exit +exit-failure+))
        (unless (find (char fmt i) "efgaEFGA")
          (diag "format ~a has unknown %~c directive" (quote-arg fmt)
                (char fmt i))
          (maybe-exit +exit-failure+))
        (let ((j (1+ i)))
          (loop while (< j len)
                do (if (char= (char fmt j) #\%)
                       (if (and (< (1+ j) len) (char= (char fmt (1+ j)) #\%))
                           (incf j 2)
                           (progn
                             (diag "format ~a has too many % directives"
                                   (quote-arg fmt))
                             (maybe-exit +exit-failure+)))
                       (incf j))))
        ;; Strip optional 'L' modifier so glibc snprintf expects double-float.
        (if has-l
            (concatenate 'string (subseq fmt 0 len-mod-off)
                         (subseq fmt (1+ len-mod-off)))
            fmt)))))

(defun all-digits-p (s)
  (with-cstrings (s)
    (and (plusp (length s))
         (loop for c across s always (c-isdigit-p c)))))


;;; Fast arbitrary-precision integer emitter (seq-fast)

(defun %trim-leading-zeros (digits-str)
  (with-cstrings (digits-str)
    (let ((nz (position-if (lambda (c) (char/= c #\0)) digits-str)))
      (if nz
          (subseq digits-str nz)
          "0"))))

(defun %seq-cmp (a b)
  (declare (type (simple-array (unsigned-byte 8) (*)) a b))
  (let ((la (length a))
        (lb (length b)))
    (cond ((< la lb) -1)
          ((> la lb) 1)
          (t (loop for i from 0 below la
                   for va = (aref a i)
                   for vb = (aref b i)
                   do (cond ((< va vb) (return -1))
                            ((> va vb) (return 1)))
                   finally (return 0))))))

(defun %seq-incr-vec (digits)
  "Increment big-endian ASCII digit vector DIGITS in-place; returns updated
vector."
  (declare (type (simple-array (unsigned-byte 8) (*)) digits))
  (loop for idx from (1- (length digits)) downto 0
        for d = (aref digits idx)
        do (if (< d (char-code #\9))
               (progn (setf (aref digits idx) (1+ d))
                      (return-from %seq-incr-vec digits))
               (setf (aref digits idx) (char-code #\0))))
  ;; Overflow: prepend '1'
  (let ((next
         (make-array (1+ (length digits)) :element-type '(unsigned-byte 8))))
    (setf (aref next 0) (char-code #\1))
    (replace next digits :start1 1)
    next))

(defun seq-fast (start-str end-str-or-inf step-int sep-byte)
  "Fast path matching seq.c's seq_fast for non-negative integers up to inf."
  (declare (type string start-str end-str-or-inf)
           (type fixnum step-int)
           (type (unsigned-byte 8) sep-byte))
  (let* ((a-trim (%trim-leading-zeros start-str))
         (inf-p (string= (cstr end-str-or-inf) "inf"))
         (b-trim (unless inf-p (%trim-leading-zeros end-str-or-inf)))
         (cur (string-bytes a-trim))
         (lim (when b-trim (string-bytes b-trim)))
         (out-cap 8192)
         (out-buf (make-array out-cap :element-type '(unsigned-byte 8)))
         (out-pos 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) cur out-buf)
             (type (or null (simple-array (unsigned-byte 8) (*))) lim)
             (type fixnum out-cap out-pos))
    (flet ((flush-buf (count)
             (let ((err (write-all 1 out-buf 0 count *out-stream*)))
               (when err
                 (diag-errno err "write error")
                 (maybe-exit +exit-failure+)))))
      (loop while (or inf-p (<= (%seq-cmp cur lim) 0))
            do (let ((n (length cur))
                     (i 0))
                 (declare (type fixnum n i))
                 (loop while (< i n)
                       do (let* ((avail (- out-cap out-pos))
                                 (chunk (min (- n i) avail)))
                            (when (plusp chunk)
                              (replace out-buf cur :start1 out-pos :start2 i
                                       :end2 (+ i chunk))
                              (incf out-pos chunk)
                              (incf i chunk))
                            (when (= out-pos out-cap)
                              (flush-buf out-cap)
                              (setf out-pos 0))))
                 (setf (aref out-buf out-pos) sep-byte)
                 (incf out-pos)
                 (when (= out-pos out-cap)
                   (flush-buf out-cap)
                   (setf out-pos 0)))
               (dotimes (k step-int)
                 (setf cur (%seq-incr-vec cur))))
      (when (plusp out-pos)
        (setf (aref out-buf (1- out-pos)) 10)
        (flush-buf out-pos)))))


;;; General formatting and sequence printing

(defun %num< (a b)
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((eq a b) nil)
        ((eq a :neg-inf) t)
        ((eq b :neg-inf) nil)
        ((eq b :pos-inf) t)
        ((eq a :pos-inf) nil)
        (t (< a b))))

(defun %num+mul (first i step)
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((or (eq first :pos-inf) (eq first :neg-inf)) first)
        ((eq step :pos-inf) :pos-inf)
        ((eq step :neg-inf) :neg-inf)
        (t (+ first (* i step)))))

(defun %val-to-double (val minus-zero-p)
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((eq val :pos-inf) +pos-inf-dbl+)
    ((eq val :neg-inf) +neg-inf-dbl+)
    ((zerop val) (if minus-zero-p +neg-zero-dbl+ 0.0d0))
    ((>= (abs val) (ash 1 1024))
     (if (minusp val) +neg-inf-dbl+ +pos-inf-dbl+))
    ((<= (abs val) (/ 1 (ash 1 1075)))
     (if (minusp val) +neg-zero-dbl+ 0.0d0))
    (t (coerce val 'double-float))))

(defun %format-snprintf (c-fmt val minus-zero-p)
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((dbl (%val-to-double val minus-zero-p)))
    (let ((needed (%snprintf-dbl (sb-sys:int-sap 0) 0 c-fmt dbl)))
      (when (< needed 0)
        (error "snprintf formatting failed"))
      (let ((buf (make-array (1+ needed) :element-type '(unsigned-byte 8)
                             :initial-element 0)))
        (sb-sys:with-pinned-objects (buf)
          (%snprintf-dbl (sb-sys:vector-sap buf) (1+ needed) c-fmt dbl))
        (let ((s (make-string needed)))
          (dotimes (i needed s)
            (setf (char s i) (code-char (aref buf i)))))))))

(defun %format-fixed-exact (val minus-zero-p prec zero-width decimal-point)
  "Format VAL exactly in fixed decimal (with optional zero padding ZERO-WIDTH)."
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((eq val :pos-inf)
     (if zero-width
         (let ((pad (max 0 (- zero-width 3))))
           (concatenate 'string (make-string pad :initial-element #\Space)
                        "inf"))
         "inf"))
    ((eq val :neg-inf)
     (if zero-width
         (let ((pad (max 0 (- zero-width 4))))
           (concatenate 'string (make-string pad :initial-element #\Space)
                        "-inf"))
         "-inf"))
    (t
     (let* ((scale (expt 10 prec))
            (mag-scaled (round (* (abs val) scale)))
            (neg-p (or (minusp val) (and (zerop val) minus-zero-p)))
            (body (if (zerop prec)
                      (write-to-string mag-scaled :base 10)
                      (multiple-value-bind (ip fp) (truncate mag-scaled scale)
                        (format nil "~d~a~v,'0d" ip decimal-point prec fp))))
            (sign-str (if neg-p "-" "")))
       (if zero-width
           (let ((pad (max 0 (- zero-width (length sign-str) (length body)))))
             (concatenate 'string
                          sign-str
                          (make-string pad :initial-element #\0)
                          body))
           (concatenate 'string sign-str body))))))

(defun print-numbers
    (first-op step-op last-op format-str equal-width-p separator)
  "Emit the numeric sequence from FIRST-OP to LAST-OP by STEP-OP."
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((first (seq-operand-value first-op))
         (step (seq-operand-value step-op))
         (last (seq-operand-value last-op))
         (out-of-range
          (if (%num< step 0) (%num< first last) (%num< last first))))
    (when out-of-range
      (return-from print-numbers nil))
    (let* ((p1 (seq-operand-precision first-op))
           (p2 (seq-operand-precision step-op))
           (p3 (seq-operand-precision last-op))
           (fixed-p (and (null format-str) p1 p2 p3))
           (prec (when fixed-p (max p1 p2)))
           (zero-width
            (when (and fixed-p equal-width-p)
              (let ((fw (+ (seq-operand-width first-op) (- prec p1)))
                    (lw (+ (seq-operand-width last-op) (- prec p3))))
                (when (and (plusp p3) (zerop prec)) (decf lw))
                (when (and (zerop p3) (plusp prec)) (incf lw))
                (when (and (zerop p1) (plusp prec)) (incf fw))
                (max fw lw))))
           (c-fmt (or format-str (unless fixed-p "%g")))
           (dp (if *locale-ok* (c-decimal-point) "."))
           (out-buf (make-string-output-stream))
           (sep-bytes (string-bytes separator)))
      (declare (ignore sep-bytes))
      (flet ((flush-str (str)
               (let ((err (write-string-fd 1 str)))
                 (when err
                   (diag-errno err "write error")
                   (maybe-exit +exit-failure+))))
             (fmt-num (x mz-p)
               (if fixed-p
                   (%format-fixed-exact x mz-p prec zero-width dp)
                   (%format-snprintf c-fmt x mz-p))))
        (let ((x first))
          (loop for i from 1
                do (write-string
                    (fmt-num x
                             (and (= i 1) (seq-operand-minus-zero-p first-op)))
                    out-buf)
                (when out-of-range
                  (return))
                (setf x (%num+mul first i step))
                (setf out-of-range
                      (if (%num< step 0) (%num< x last) (%num< last x)))
                (when out-of-range
                  (return))
                (write-string separator out-buf)
                (when (>= (file-position out-buf) 8192)
                  (flush-str (get-output-stream-string out-buf))))
          (write-char #\Newline out-buf)
          (flush-str (get-output-stream-string out-buf)))))))

;;; api.cl ends here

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

(defun %nan-payload-p (tail)
  "Return true if TAIL is `nan(...)' with only letters, digits and `_' inside."
  (declare (type cstring tail))
  ;; The tail is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((end (1- (length tail))))
    (and (>= end 4)
         (string-equal tail "nan(" :end1 4)
         (char= (char tail end) #\))
         (loop for i from 4 below end
               for c = (char tail i)
               always (or (c-isdigit-p c)
                          (char<= #\a (char-downcase c) #\z)
                          (char= c #\_))))))

(defun %special-number (tail neg-p)
  "Return the values of %PARSE-CL-NUMBER if TAIL names an infinity or NaN."
  (declare (type cstring tail))
  (cond
    ((or (string-equal tail "inf") (string-equal tail "infinity"))
     (values (if neg-p :neg-inf :pos-inf) :inf neg-p))
    ((or (string-equal tail "nan") (%nan-payload-p tail))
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
           ;; Too large a precision counts as unknown, as in seq.c.
           (when (and prec (>= prec +int-max+))
             (setf prec nil))
           (setf width (min width +int-max+))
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

(defun %seq-add (digits step)
  "Add STEP to the decimal number in the byte vector DIGITS, in place; return
the vector holding the sum."
  (declare (type octets digits)
           (type (integer 0 #.(ash 1 40)) step))
  (let ((carry step))
    (declare (type (integer 0 #.(ash 1 40)) carry))
    (loop for i of-type fixnum from (1- (length digits)) downto 0
          while (plusp carry)
          do (multiple-value-bind (tens ones)
                 (truncate (+ carry (the (integer 0 9) (- (aref digits i) 48)))
                           10)
               (setf (aref digits i) (+ 48 ones)
                     carry tens)))
    (if (zerop carry)
        digits
        ;; The sum is longer than the number was.
        (concatenate 'octets (%integer-octets carry) digits))))

(defun %write-bytes (octets count)
  "Write the first COUNT bytes of OCTETS to the output."
  (declare (type octets octets)
           (type fixnum count))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((err (write-all 1 octets 0 count *out-stream*)))
    (when err
      (diag-errno err "write error")
      (maybe-exit +exit-failure+))))

(defun seq-fast (start-str end-str-or-inf step-int sep-byte)
  "Fast path matching seq.c's seq_fast for non-negative integers up to inf."
  (declare (type string start-str end-str-or-inf)
           (type (integer 0 #.(ash 1 40)) step-int)
           (type (unsigned-byte 8) sep-byte))
  (let* ((inf-p (string-equal end-str-or-inf "inf"))
         (cur (string-bytes (%trim-leading-zeros start-str)))
         (lim (unless inf-p
                (string-bytes (%trim-leading-zeros end-str-or-inf))))
         (out (make-array 8192 :element-type '(unsigned-byte 8)))
         (pos 0))
    (declare (type octets cur out)
             (type (or null octets) lim)
             (type (integer 0 8192) pos))
    (loop while (or inf-p (<= (%seq-cmp cur lim) 0))
          do (let ((n (length cur)))
               ;; Flushing before a number, not after its separator, leaves
               ;; the last separator here to be made a newline.
               (when (>= (+ pos n) (length out))
                 (%write-bytes out pos)
                 (setf pos 0))
               (cond ((< n (length out))
                      (replace out cur :start1 pos)
                      (incf pos n))
                     (t (%write-bytes cur n)))
               (setf (aref out pos) sep-byte)
               (incf pos))
             (setf cur (%seq-add cur step-int)))
    (when (plusp pos)
      (setf (aref out (1- pos)) 10)
      (%write-bytes out pos))))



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

(defun %num+ (x step)
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((or (eq x :pos-inf) (eq x :neg-inf)) x)
        ((eq step :pos-inf) :pos-inf)
        ((eq step :neg-inf) :neg-inf)
        (t (+ x step))))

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

;;; Output buffer

;; Decimals past this many are zeros: no operand has more of them.
(defconstant +exact-decimals+ 16500)

(defstruct (seq-out (:copier nil))
  "The bytes waiting to be written, and room for what snprintf makes."
  (buffer (make-array 8192 :element-type '(unsigned-byte 8)) :type octets)
  (fill 0 :type (integer 0 8192))
  (scratch (make-array 128 :element-type '(unsigned-byte 8)) :type octets))

(defun %out-flush (out)
  (declare (type seq-out out))
  (%write-bytes (seq-out-buffer out) (seq-out-fill out))
  (setf (seq-out-fill out) 0))

(defun %out-octets (out octets &optional (start 0) (end (length octets)))
  "Add the bytes of OCTETS from START to END to OUT."
  (declare (type seq-out out)
           (type octets octets)
           (type (integer 0 #.(ash 1 40)) start end))
  (loop while (< start end)
        do (let* ((fill (seq-out-fill out))
                  (n (min (- end start) (- 8192 fill))))
             (replace (seq-out-buffer out) octets
                      :start1 fill :start2 start :end2 (+ start n))
             (setf (seq-out-fill out) (+ fill n))
             (incf start n)
             (when (= (seq-out-fill out) 8192)
               (%out-flush out)))))

(defun %out-repeat (out byte count)
  "Add BYTE to OUT COUNT times, however large COUNT is."
  (declare (type seq-out out)
           (type (unsigned-byte 8) byte)
           (type fixnum count))
  (loop while (plusp count)
        do (let* ((fill (seq-out-fill out))
                  (n (min count (- 8192 fill))))
             (fill (seq-out-buffer out) byte :start fill :end (+ fill n))
             (setf (seq-out-fill out) (+ fill n))
             (decf count n)
             (when (= (seq-out-fill out) 8192)
               (%out-flush out)))))


;;; Numbers

(defun %integer-octets (n)
  "Return the decimal digits of the non-negative integer N as bytes."
  ;; The integer is of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (string-bytes (write-to-string n :base 10 :radix nil)))

(defun %emit-snprintf (out c-fmt val minus-zero-p)
  "Add VAL to OUT as the printf format C-FMT writes it."
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((dbl (%val-to-double val minus-zero-p)))
    (loop
      (let* ((buf (seq-out-scratch out))
             (needed (sb-sys:with-pinned-objects (buf)
                       (%snprintf-dbl (sb-sys:vector-sap buf) (length buf)
                                      c-fmt dbl))))
        (when (< needed 0)
          (error "snprintf formatting failed"))
        (when (< needed (length buf))
          (return (%out-octets out buf 0 needed)))
        (setf (seq-out-scratch out)
              (make-array (1+ needed) :element-type '(unsigned-byte 8)))))))

;; What stays the same from one number in fixed notation to the next.
(defstruct (fixed-style (:copier nil))
  (exact 0 :type (integer 0 16500))     ; decimals computed
  (zeros 0 :type fixnum)                ; decimals after those
  (scale 1 :type integer)
  (zero-width nil :type (or null fixnum))
  (point (string-bytes ".") :type octets))

(defun %fixed-style (precision zero-width decimal-point)
  "Return the style of numbers with PRECISION decimals, padded with zeros to
ZERO-WIDTH if that is not NIL."
  ;; The precision is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((exact (min precision +exact-decimals+)))
    (make-fixed-style :exact exact
                      :zeros (- precision exact)
                      :scale (expt 10 exact)
                      :zero-width zero-width
                      :point (string-bytes decimal-point))))

(defun %emit-infinity (out negative-p zero-width)
  "Add an infinity to OUT, padded with blanks to ZERO-WIDTH."
  (declare (type seq-out out)
           (type (or null fixnum) zero-width))
  ;; The padding is computed from a width of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((text (string-bytes (if negative-p "-inf" "inf"))))
    (when zero-width
      (%out-repeat out 32 (- zero-width (length text))))
    (%out-octets out text)))

(defun %emit-digits (out style digits)
  "Add to OUT the number whose digits, scaled by STYLE, are DIGITS."
  (declare (type seq-out out)
           (type fixed-style style)
           (type octets digits))
  (let* ((exact (fixed-style-exact style))
         (n (length digits))
         (whole (- n exact)))
    (cond
      ((zerop exact) (%out-octets out digits))
      ((plusp whole)
       (%out-octets out digits 0 whole)
       (%out-octets out (fixed-style-point style))
       (%out-octets out digits whole n))
      (t
       (%out-repeat out 48 1)
       (%out-octets out (fixed-style-point style))
       (%out-repeat out 48 (- whole))
       (%out-octets out digits)))
    (%out-repeat out 48 (fixed-style-zeros style))))

(defun %emit-fixed (out style val minus-zero-p)
  "Add VAL to OUT in the fixed notation STYLE."
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (or (eq val :pos-inf) (eq val :neg-inf))
      (%emit-infinity out (eq val :neg-inf) (fixed-style-zero-width style))
      (let* ((negative-p (or (minusp val) (and (zerop val) minus-zero-p)))
             (digits (%integer-octets
                      (round (* (abs val) (fixed-style-scale style)))))
             (exact (fixed-style-exact style))
             (width (fixed-style-zero-width style)))
        (when negative-p
          (%out-repeat out 45 1))
        (when width
          (let ((body (+ (max (length digits) (1+ exact))
                         (if (zerop exact)
                             0
                             (length (fixed-style-point style)))
                         (fixed-style-zeros style))))
            (%out-repeat out 48 (- width (if negative-p 1 0) body))))
        (%emit-digits out style digits))))


;;; Sequence printing

(defun %equal-width (first-op last-op prec p1 p3)
  "Return the width every number is padded to, PREC being their precision and
P1 and P3 that of the first and last operands."
  ;; The widths and precisions are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fw (+ (seq-operand-width first-op) (- prec p1)))
        (lw (+ (seq-operand-width last-op) (- prec p3))))
    (when (and (plusp p3) (zerop prec)) (decf lw))
    (when (and (zerop p3) (plusp prec)) (incf lw))
    (when (and (zerop p1) (plusp prec)) (incf fw))
    (max fw lw)))

(defun %emitter (out first-op step-op last-op format-str equal-width-p)
  "Return a function adding to OUT a number and whether it is minus zero."
  ;; The precisions are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((p1 (seq-operand-precision first-op))
        (p2 (seq-operand-precision step-op))
        (p3 (seq-operand-precision last-op)))
    (if (and (null format-str) p1 p2 p3)
        (let* ((prec (max p1 p2))
               (style (%fixed-style
                       prec
                       (when equal-width-p
                         (%equal-width first-op last-op prec p1 p3))
                       (if *locale-ok* (decimal-point) "."))))
          (lambda (x minus-zero-p)
            (%emit-fixed out style x minus-zero-p)))
        (let ((c-fmt (or format-str "%g")))
          (lambda (x minus-zero-p)
            (%emit-snprintf out c-fmt x minus-zero-p))))))

(defun %separator-octets (separator)
  "Return the bytes to write for SEPARATOR."
  ;; A separator given to the library may hold any character.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (every (lambda (c) (< (char-code c) 256)) separator)
      (string-bytes separator)
      (to-octets separator)))

(defun print-numbers
    (first-op step-op last-op format-str equal-width-p separator)
  "Emit the numeric sequence from FIRST-OP to LAST-OP by STEP-OP."
  ;; Operands are exact rationals of any size: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((step (seq-operand-value step-op))
        (last (seq-operand-value last-op))
        (x (seq-operand-value first-op)))
    (flet ((past-last-p (value)
             (if (%num< step 0) (%num< value last) (%num< last value))))
      (unless (past-last-p x)
        (let* ((out (make-seq-out))
               (emit (%emitter out first-op step-op last-op
                               format-str equal-width-p))
               (between (%separator-octets separator))
               (minus-zero-p (seq-operand-minus-zero-p first-op)))
          (loop
            (funcall emit x minus-zero-p)
            (setf minus-zero-p nil
                  x (%num+ x step))
            (when (past-last-p x)
              (return))
            (%out-octets out between))
          (%out-repeat out 10 1)
          (%out-flush out))))))

;;; api.cl ends here

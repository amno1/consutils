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

(defconstant +pos-inf-dbl+ (sb-kernel:make-double-float #x7ff00000 0))
(defconstant +neg-inf-dbl+ (sb-kernel:make-double-float -1048576 0))
(defconstant +neg-zero-dbl+ (sb-kernel:make-double-float -2147483648 0))

(declaim (type integer +dbl-overflow-bound+)
         (type rational +dbl-underflow-bound+)
         (type octets +inf-octets+ +neg-inf-octets+))
(defparameter +dbl-overflow-bound+ (- (ash 1 1024) (ash 1 970)))
(defparameter +dbl-underflow-bound+ (/ 1 (ash 1 1075)))
(defparameter +inf-octets+ (string-bytes "inf"))
(defparameter +neg-inf-octets+ (string-bytes "-inf"))

(defstruct (seq-operand (:copier nil))
  ;; VALUE is a rational, :POS-INF, or :NEG-INF.
  (value 0)
  (minus-zero-p nil :type boolean)
  (width 0 :type integer)
  ;; Integer >= 0 for fixed-point decimals, or NIL for %g fallback (INT_MAX in
  ;; seq.c).
  (precision nil :type (or null integer)))

;;; strtod syntax

(declaim (inline %skip-ascii-digits %skip-ws %scan-sign %inf-p))
(defun %skip-ascii-digits (str start len)
  "Return the first index in STR[START..LEN) that is not an ASCII digit."
  (declare (type cstring str)
           (type fixnum start len)
           (inline decimal-digit-char-p))
  (or (position-if-not (lambda (c) (decimal-digit-char-p c :ascii))
                       str :start start :end len)
      len))

(defun %skip-ws (str &optional (start 0))
  "Return the first index from START of STR that is not ASCII whitespace."
  (declare (type cstring str)
           (type fixnum start)
           (inline whitespace-char-p))
  (or (position-if-not (lambda (c) (whitespace-char-p c :ascii))
                       str :start start)
      (length str)))

(defun %scan-sign (str start len)
  "Return (values neg-p next-index) for an optional +/- at START of STR."
  (declare (type cstring str)
           (type fixnum start len))
  (if (and (< start len) (find (char str start) "+-"))
      (values (char= (char str start) #\-) (1+ start))
      (values nil start)))

(declaim (inline %infp))
(defun %infp (val)
  "Return true if VAL is :POS-INF or :NEG-INF."
  (or (eq val :pos-inf) (eq val :neg-inf)))

(defun %nan-payload-p (str start len)
  "Return true if STR[START..LEN) is `nan(...)' with only ASCII word chars."
  (declare (type cstring str)
           (type fixnum start len)
           (inline word-char-p))
  (let ((end (1- len)))
    (and (>= (- len start) 5)
         (string-equal str "nan(" :start1 start :end1 (+ start 4))
         (char= (char str end) #\))
         (loop for i from (+ start 4) below end
               always (word-char-p (char str i) :ascii)))))

(defun %special-number (str start len neg-p)
  "Return (values val kind minus) if STR[START..LEN) names an infinity or NaN."
  (declare (type cstring str)
           (type fixnum start len))
  (cond
    ((or (string-equal str "inf" :start1 start :end1 len)
         (string-equal str "infinity" :start1 start :end1 len))
     (values (if neg-p :neg-inf :pos-inf) :inf neg-p))
    ((or (string-equal str "nan" :start1 start :end1 len)
         (%nan-payload-p str start len))
     (values nil :nan neg-p))
    (t (values nil nil nil))))

(defun %scan-mantissa (str start radix)
  "Read the digits of RADIX, with at most one period, from START of STR.

Returns the integer, digit count, fraction digit count, dot index (or NIL),
and the index after the mantissa."
  (declare (type cstring str)
           (type fixnum start)
           (type (member 10 16) radix)
           (inline decimal-digit-char-p hex-digit-char-p))
  (loop with mant = 0
        with digits of-type fixnum = 0
        with fraction of-type fixnum = 0
        with dot-pos = nil
        with j of-type fixnum = start
        while (< j (length str))
        do (let* ((c (char str j))
                  (digit (if (= radix 16)
                             (hex-digit-char-p c)
                             (and (decimal-digit-char-p c :ascii)
                                  (- (char-code c) #.(char-code #\0))))))
             (cond
               ((and (not dot-pos) (char= c #\.))
                (setf dot-pos j))
               (digit
                (setf mant (+ (* mant radix) digit))
                (incf digits)
                (when dot-pos
                  (incf fraction)))
               (t (loop-finish))))
           (incf j)
        finally (return (values mant digits fraction dot-pos j))))

(defun %scan-exponent (str start marker)
  "Read the exponent, if STR has the letter MARKER at START.

Returns the exponent (0 if none, NIL if missing digits), MARKER index (or NIL),
and the index after it."
  (declare (type cstring str)
           (type fixnum start)
           (type character marker))
  (let ((len (length str)))
    (if (not (and (< start len) (char-equal (char str start) marker)))
        (values 0 nil start)
        (multiple-value-bind (neg-p j) (%scan-sign str (1+ start) len)
          (let ((end (%skip-ascii-digits str j len)))
            (if (= end j)
                (values nil start end)
                (let ((mag (parse-integer str :start j :end end)))
                  (values (if neg-p (- mag) mag) start end))))))))

(defun %scaled-number (mant base shift high low neg-p)
  "Return (values val kind minus-zero-p) for MANT times BASE to SHIFT.

Values above BASE^HIGH give an infinity and values below BASE^LOW give zero."
  (when (zerop mant)
    (return-from %scaled-number (values 0 :finite neg-p)))
  (let* ((bits (integer-length mant))
         (min-exp (if (= base 2)
                      (1- bits)
                      (floor (* (1- bits) 3010299) 10000000)))
         (max-exp (if (= base 2)
                      (1- bits)
                      (floor (* bits 30103) 100000))))
    (cond
      ((> (+ shift min-exp) high)
       (values (if neg-p :neg-inf :pos-inf) :inf neg-p))
      ((< (+ shift max-exp) low)
       (values 0 :finite neg-p))
      (t
       (let* ((scale (expt base (abs shift)))
              (magnitude (if (>= shift 0) (* mant scale) (/ mant scale)))
              (value (if neg-p (- magnitude) magnitude)))
         (values value :finite (and neg-p (zerop value))))))))

(defun %parse-float-digits (str start hex-p neg-p)
  "Parse the digits and exponent of a number from START of STR.

HEX-P says they are hexadecimal, and that the 0x has already been passed."
  (declare (type cstring str)
           (type fixnum start))
  (multiple-value-bind (mant digits fraction dot-pos end)
      (%scan-mantissa str start (if hex-p 16 10))
    (multiple-value-bind (exponent epos stop)
        (%scan-exponent str end (if hex-p #\p #\e))
      (if (or (zerop digits) (null exponent) (/= stop (length str)))
          (values nil :invalid nil nil 0 nil 0)
          (multiple-value-bind (val kind minus)
              (if hex-p
                  ;; A hex exponent counts bits; each hex digit is four bits.
                  (%scaled-number mant 2 (- exponent (* 4 fraction))
                                  16384 -16450 neg-p)
                  (%scaled-number mant 10 (- exponent fraction)
                                  5000 -5000 neg-p))
            (values val kind minus dot-pos fraction epos exponent))))))

(defun %exponent-layout (width prec exponent dot-pos frac-len epos)
  "Return WIDTH and PREC adjusted for the exponent of an operand.  EXPONENT is
its value, DOT-POS and EPOS are where its point and its e are, and FRAC-LEN is
the number of digits after the point."
  (declare (type integer exponent))
  (let ((exp (max exponent (- +long-max+))))
    (when prec
      (incf prec (if (< exp 0) (- exp) (- (min prec exp)))))
    (cond
      ((< exp 0)
       (when (or (null dot-pos) (= epos (1+ dot-pos)))
         (incf width))
       (setf exp (- exp)))
      (t
       (when (and dot-pos (eql prec 0) (plusp frac-len))
         (decf width))
       (decf exp (min frac-len exp))))
    (values (+ width exp) prec)))

(defun %point-width (arg start dot-pos frac-len)
  "Return how much the width of ARG changes because of its decimal point at
DOT-POS.  START is where the number begins, and FRAC-LEN is the number of
digits after the point."
  (declare (inline decimal-digit-char-p))
  (cond
    ((zerop frac-len) -1)
    ((or (= dot-pos start)
         (not (decimal-digit-char-p (char arg (1- dot-pos)) :ascii)))
     1)
    (t 0)))

(defun %decimal-layout (arg start dot-pos frac-len epos exponent)
  "Return the width and the precision of the finite decimal number in ARG.
START is where it begins.  The other arguments are what %PARSE-FLOAT-DIGITS
found."
  (let ((width (- (length arg) start))
        (prec (when (null dot-pos) 0)))
    (when dot-pos
      (setf prec frac-len)
      (incf width (%point-width arg start dot-pos frac-len)))
    (if epos
        (%exponent-layout (- width (- (length arg) epos)) prec exponent
                          dot-pos frac-len epos)
        (values width prec))))

(defun %hex-layout (val kind minus-zero-p dot-pos epos)
  "Return the width and the precision of the hexadecimal number VAL.  Only a
plain integer has them; DOT-POS and EPOS say if it has a point or exponent."
  (cond
    ((or dot-pos epos) (values 0 nil))
    ((not (eq kind :finite)) (values 0 0))
    ((and minus-zero-p (zerop val)) (values 2 0))
    (t (values (length (write-to-string val :base 10)) 0))))

(defun %number-operand (value minus-zero-p width prec)
  "Return the operand for VALUE.  Too large a PREC counts as unknown, as in
seq.c."
  (values (make-seq-operand :value value
                            :minus-zero-p minus-zero-p
                            :width (min width +int-max+)
                            :precision (and prec (< prec +int-max+) prec))
          nil))

(defun %scan-number (arg start i neg-p)
  "Read the number whose digits begin at I in ARG, and return the values of
SCAN-ARG.  START is where the operand begins and NEG-P is its sign."
  (let ((hex-p (and (<= (+ i 2) (length arg))
                    (char= (char arg i) #\0)
                    (char-equal (char arg (1+ i)) #\x))))
    (multiple-value-bind (val kind minus-zero-p dot-pos frac-len epos exponent)
        (%parse-float-digits arg (if hex-p (+ i 2) i) hex-p neg-p)
      (if (eq kind :invalid)
          (values nil :invalid)
          (multiple-value-bind (width prec)
              (cond
                (hex-p (%hex-layout val kind minus-zero-p dot-pos epos))
                ((eq kind :finite)
                 (%decimal-layout arg start dot-pos frac-len epos exponent))
                (t (values 0 (when (null dot-pos) 0))))
            (%number-operand val minus-zero-p width prec))))))

(defun scan-arg (arg)
  "Parse command-line operand ARG into a SEQ-OPERAND; returns (values op
error-kind)."
  (with-cstrings (arg)
    (let* ((len (length arg))
           (ws-end (%skip-ws arg))
           (start (if (and (< ws-end len) (char= (char arg ws-end) #\+))
                      (1+ ws-end)
                      ws-end)))
      (multiple-value-bind (neg-p i) (%scan-sign arg ws-end len)
        (when (>= i len)
          (return-from scan-arg (values nil :invalid)))
        (multiple-value-bind (value kind minus-zero-p)
            (%special-number arg i len neg-p)
          (case kind
            ((nil) (%scan-number arg start i neg-p))
            (:nan (values nil :nan))
            (t (%number-operand value minus-zero-p 0 0))))))))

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
      (setf i (or (position-if-not (lambda (c) (find c "-+#0 '"))
                                   fmt :start (1+ i))
                  len))
      (setf i (%skip-ascii-digits fmt i len))
      (when (and (< i len) (char= (char fmt i) #\.))
        (setf i (%skip-ascii-digits fmt (1+ i) len)))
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
        (loop
          with j = (1+ i)
          while (< j len)
          do (if (char= (char fmt j) #\%)
                 (if (and (< (1+ j) len) (char= (char fmt (1+ j)) #\%))
                     (incf j 2)
                     (progn
                       (diag "format ~a has too many % directives"
                             (quote-arg fmt))
                       (maybe-exit +exit-failure+)))
                 (incf j)))
        ;; Strip optional 'L' modifier so glibc snprintf expects double-float.
        (if has-l
            (concatenate 'string (subseq fmt 0 len-mod-off)
                         (subseq fmt (1+ len-mod-off)))
            fmt)))))

(defun all-digits-p (s)
  (declare (inline decimal-digit-char-p))
  (with-cstrings (s)
    (and (plusp (length s))
         (every (lambda (c) (decimal-digit-char-p c :ascii)) s))))


;;; Fast arbitrary-precision integer emitter (seq-fast)

(defun %digit-bytes (digits)
  "Return the bytes of the decimal number DIGITS without its leading zeros."
  (declare (type string digits))
  (with-cstrings (digits)
    (let* ((len (length digits))
           ;; We keep the last digit even if it is a zero.
           (start (or (position #\0 digits :end (1- len) :test #'char/=)
                      (1- len)))
           (bytes (make-array (- len start) :element-type '(unsigned-byte 8))))
      (loop for i of-type fixnum from start below len
            for j of-type fixnum from 0
            do (setf (aref bytes j) (char-code (char digits i))))
      bytes)))

(locally (declare (optimize (speed 3) (safety 1)))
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
                   (truncate (+ carry
                                (the (integer 0 9)
                                     (- (aref digits i) #.(char-code #\0))))
                             10)
                 (setf (aref digits i) (+ #.(char-code #\0) ones)
                       carry tens)))
      (if (zerop carry)
          digits
          ;; The sum is longer than the number was.
          (concatenate 'octets (integer-octets carry) digits))))

  (defun %check-write (err)
    "ERR is what a write returned.  If it is an errno, complain and fail."
    ;; The errno is boxed.
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (when err
      (diag-errno err "write error")
      (maybe-exit +exit-failure+)))

  (defun %write-bytes (octets count)
    "Write the first COUNT bytes of OCTETS to the output."
    (declare (type octets octets)
             (type fixnum count))
    (%check-write (write-all 1 octets 0 count *out-stream*)))

  (defun seq-fast (start-str end-str-or-inf step-int sep-byte)
    "Fast path matching seq.c's seq_fast for non-negative integers up to inf."
    (declare (type string start-str end-str-or-inf)
             (type (integer 0 #.(ash 1 40)) step-int)
             (type (unsigned-byte 8) sep-byte))
    (let* ((inf-p (string-equal end-str-or-inf "inf"))
           (cur (%digit-bytes start-str))
           (lim (unless inf-p (%digit-bytes end-str-or-inf)))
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
        (setf (aref out (1- pos)) #.(char-code #\Newline))
        (%write-bytes out pos)))))


;;; General formatting and sequence printing

(defun %num< (a b)
  (cond ((eq a b) nil)
        ((eq a :neg-inf) t)
        ((eq b :neg-inf) nil)
        ((eq b :pos-inf) t)
        ((eq a :pos-inf) nil)
        (t (< a b))))

(defun %num+ (x step)
  (cond ((and (eq x :pos-inf) (eq step :neg-inf)) :nan)
        ((and (eq x :neg-inf) (eq step :pos-inf)) :nan)
        ((%infp x) x)
        ((%infp step) step)
        (t (+ x step))))

(defun %val-to-double (val minus-zero-p)
  (cond
    ((eq val :pos-inf) +pos-inf-dbl+)
    ((eq val :neg-inf) +neg-inf-dbl+)
    ((zerop val) (if minus-zero-p +neg-zero-dbl+ 0.0d0))
    ((>= (abs val) +dbl-overflow-bound+)
     (if (minusp val) +neg-inf-dbl+ +pos-inf-dbl+))
    ((<= (abs val) +dbl-underflow-bound+)
     (if (minusp val) +neg-zero-dbl+ 0.0d0))
    (t (coerce val 'double-float))))

;;; Output buffer, the one of conslib.common

;; No operand has more decimals than this, so any further ones are zeros.
(defconstant +exact-decimals+ 16500)

(defconstant +out-limit+ 8192
  "How many bytes are gathered before they are written.")

(declaim (inline %flush-if-full))
(defun %flush-if-full ()
  "Write the gathered bytes if there are enough of them to be worth it."
  (when (>= (length *out*) +out-limit+)
    (%check-write (flush-output-buffer))))

(locally (declare (optimize (speed 3) (safety 1)))
  (defun %out-padding (byte count)
    "Add BYTE COUNT times, writing as it goes however large COUNT is."
    (declare (type (unsigned-byte 8) byte)
             (type fixnum count))
    (loop while (plusp count)
          do (let ((n (min count +out-limit+)))
               (out-repeat byte n)
               (decf count n)
               (%flush-if-full)))))

;;; Numbers

(defun %emit-snprintf (scratch c-fmt val minus-zero-p)
  "Add VAL as the printf format C-FMT writes it, formatted in the vector
SCRATCH.  Returns the vector to use next time, a larger one if needed."
  (declare (type octets scratch))
  (let ((dbl (%val-to-double val minus-zero-p)))
    (loop
      (clear-errno)
      (let ((needed (sb-sys:with-pinned-objects (scratch)
                      (%snprintf-dbl (sb-sys:vector-sap scratch)
                                     (length scratch) c-fmt dbl))))
        (when (< needed 0)
          (let ((err (errno)))
            (flush-output-buffer)
            (diag-errno err "format ~a failed" (quote-arg c-fmt))
            (maybe-exit +exit-failure+)
            (return scratch)))
        (when (< needed (length scratch))
          (out-octets scratch :end needed)
          (return scratch))
        (setf scratch
              (make-array (1+ needed) :element-type '(unsigned-byte 8)))))))

;; The settings that are the same for every number in fixed notation.
(defstruct (fixed-style (:copier nil))
  (exact 0 :type (integer 0 16500))     ; decimals computed
  (zeros 0 :type fixnum)                ; decimals after those
  (scale 1 :type integer)
  (zero-width nil :type (or null fixnum))
  (point (string-bytes ".") :type octets))

(defun %fixed-style (precision zero-width decimal-point)
  "Return the style of numbers with PRECISION decimals, padded with zeros to
ZERO-WIDTH if that is not NIL."
  (let ((exact (min precision +exact-decimals+)))
    (make-fixed-style :exact exact
                      :zeros (- precision exact)
                      :scale (expt 10 exact)
                      :zero-width zero-width
                      :point (string-bytes decimal-point))))

(defun %emit-infinity (negative-p zero-width)
  "Add an infinity to the output, padded with blanks to ZERO-WIDTH."
  (declare (type (or null fixnum) zero-width))
  (let ((text (if negative-p +neg-inf-octets+ +inf-octets+)))
    (when zero-width
      (%out-padding #.(char-code #\Space) (- zero-width (length text))))
    (out-octets text)))

(locally (declare (optimize (speed 3) (safety 1)))
  (defun %emit-digits (style digits)
    "Add the number whose digits, scaled by STYLE, are DIGITS."
    (declare (type fixed-style style)
             (type octets digits))
    (let* ((exact (fixed-style-exact style))
           (n (length digits))
           (whole (- n exact)))
      (cond
        ((zerop exact) (out-octets digits))
        ((plusp whole)
         (out-octets digits :end whole)
         (out-octets (fixed-style-point style))
         (out-octets digits :start whole :end n))
        (t
         (out-byte #.(char-code #\0))
         (out-octets (fixed-style-point style))
         (%out-padding #.(char-code #\0) (- whole))
         (out-octets digits)))
      (%out-padding #.(char-code #\0) (fixed-style-zeros style)))))

(defun %emit-fixed-scaled (style scaled-val minus-zero-p)
  "Add SCALED-VAL in the fixed notation STYLE.  SCALED-VAL has already been
multiplied by STYLE's scale."
  (if (%infp scaled-val)
      (%emit-infinity (eq scaled-val :neg-inf) (fixed-style-zero-width style))
      (let* ((negative-p (or (minusp scaled-val)
                             (and (zerop scaled-val) minus-zero-p)))
             (abs-scaled (abs scaled-val))
             (digits (integer-octets
                      (if (integerp abs-scaled)
                          abs-scaled
                          (round abs-scaled))))
             (exact (fixed-style-exact style))
             (width (fixed-style-zero-width style)))
        (when negative-p
          (out-byte #.(char-code #\-)))
        (when width
          (let ((body (+ (max (length digits) (1+ exact))
                         (if (zerop exact)
                             0
                             (length (fixed-style-point style)))
                         (fixed-style-zeros style))))
            (%out-padding #.(char-code #\0)
                          (- width (if negative-p 1 0) body))))
        (%emit-digits style digits))))

;;; Sequence printing

(defun %equal-width (first-op last-op prec p1 p3)
  "Return the width that every number is padded to.  PREC is their precision,
and P1 and P3 are the precisions of the first and last operands."
  (let ((fw (+ (seq-operand-width first-op) (- prec p1)))
        (lw (+ (seq-operand-width last-op) (- prec p3))))
    (when (and (plusp p3) (zerop prec)) (decf lw))
    (when (and (zerop p3) (plusp prec)) (incf lw))
    (when (and (zerop p1) (plusp prec)) (incf fw))
    (max fw lw)))

(defun %emitter (first-op step-op last-op format-str equal-width-p)
  "Return (values emit-fn scale) for formatting numbers in a sequence."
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
          (values (lambda (scaled-x minus-zero-p)
                    (%emit-fixed-scaled style scaled-x minus-zero-p))
                  (fixed-style-scale style)))
        (let ((c-fmt (or format-str "%g"))
              (scratch (make-array 128 :element-type '(unsigned-byte 8))))
          (values (lambda (x minus-zero-p)
                    (setf scratch
                          (%emit-snprintf scratch c-fmt x minus-zero-p)))
                  1)))))

(declaim (inline %scale-val))
(defun %scale-val (val scale)
  "Multiply VAL by SCALE when finite, preserving infinities."
  (if (or (= scale 1) (%infp val))
      val
      (* val scale)))

(defun %separator-octets (separator)
  "Return the bytes to write for SEPARATOR."
  (etypecase separator
    (octets separator)
    (string (to-octets separator))))

(defun print-numbers
    (first-op step-op last-op format-str equal-width-p separator)
  "Emit the numeric sequence from FIRST-OP to LAST-OP by STEP-OP."
  (let ((step (seq-operand-value step-op))
        (last (seq-operand-value last-op))
        (x (seq-operand-value first-op)))
    (flet ((past-last-p (value)
             (if (%num< step 0) (%num< value last) (%num< last value))))
      (unless (past-last-p x)
        (multiple-value-bind (emit scale)
            (%emitter first-op step-op last-op format-str equal-width-p)
          (setf x (%scale-val x scale)
                step (%scale-val step scale)
                last (%scale-val last scale))
          (let ((*out* (make-array (* 2 +out-limit+)
                                   :element-type '(unsigned-byte 8)
                                   :adjustable t :fill-pointer 0))
                (between (%separator-octets separator))
                (minus-zero-p (seq-operand-minus-zero-p first-op)))
            (loop
              (funcall emit x minus-zero-p)
              (setf minus-zero-p nil
                    x (%num+ x step))
              (when (or (eq x :nan) (past-last-p x))
                (return))
              (out-octets between)
              (%flush-if-full))
            (out-byte #.(char-code #\Newline))
            (%check-write (flush-output-buffer))))))))

;;; api.cl ends here

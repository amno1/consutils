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

;;; The interpreter of the format: a port of print_formatted, print_esc
;;; and print_direc of printf.c.  The format and the arguments are byte
;;; vectors; output goes to the buffer of common.cl.

;;; Code:

(in-package :printf.api)

(declaim (optimize (speed 3) (safety 1)))

(deftype argint () '(integer -9223372036854775808 18446744073709551615))

(declaim (ftype (function ((integer 0 #x10ffff)) (values null &optional))
                %out-utf8)
         (ftype (function (octets fixnum t) (values fixnum &optional))
                print-esc)
         (ftype (function (octets) (values null &optional)) print-esc-string)
         (ftype (function (octets t (or null octets)) (values null &optional))
                %numeric-report)
         (ftype (function ((or null octets) t) (values integer &optional))
                %integer-arg)
         (ftype (function ((or null octets)) (values t &optional)) %float-arg)
         (ftype (function (character flags (or null fixnum) (or null fixnum)
                                     (or null octets))
                          (values null &optional))
                print-direc)
         (ftype (function (octets simple-vector &optional fixnum)
                          (values fixnum &optional))
                print-formatted))

(defun %out-utf8 (code)
  "Add the UTF-8 encoding of the code point CODE to the output."
  (declare (type (integer 0 #x10ffff) code))
  (flet ((continuation (shift)
           (out-byte (logior #x80 (ldb (byte 6 shift) code)))))
    (cond ((< code #x80) (out-byte code))
          ((< code #x800)
           (out-byte (logior #xc0 (ash code -6)))
           (continuation 0))
          ((< code #x10000)
           (out-byte (logior #xe0 (ash code -12)))
           (continuation 6)
           (continuation 0))
          (t
           (out-byte (logior #xf0 (ash code -18)))
           (continuation 12)
           (continuation 6)
           (continuation 0))))
  nil)

(declaim (inline %byte-at %hex-at))
(defun %byte-at (fmt i)
  "Return the byte at I of FMT, or NIL past its end."
  (declare (type octets fmt)
           (type fixnum i))
  (and (< i (length fmt)) (aref fmt i)))

(defun %hex-at (fmt i)
  "Return the value of the hex digit at I of FMT, or NIL if there is none."
  (declare (type octets fmt)
           (type fixnum i))
  (and (< i (length fmt)) (%hexp (aref fmt i))))

(defun %escape-hex (fmt p)
  "Print \\xHH, whose x is at P of FMT; return the index after it."
  (declare (type octets fmt)
           (type fixnum p))
  (loop with value of-type (integer 0 4095) = 0
        with i of-type fixnum = (1+ p)
        repeat 2
        for digit = (%hex-at fmt i)
        while digit
        do (setf value (+ (* value 16) (the (integer 0 15) digit)))
           (incf i)
        finally (when (= i (1+ p))
                  (die "missing hexadecimal number in escape"))
                (out-byte value)
                (return i)))

(defun %escape-octal (fmt p octal-0)
  "Print the octal escape at P of FMT; return the index after it.

OCTAL-0 says that it has a leading 0 which does not count."
  (declare (type octets fmt)
           (type fixnum p))
  (loop with value of-type (integer 0 4095) = 0
        with i of-type fixnum = (if (and octal-0 (eql (%byte-at fmt p) 48))
                                    (1+ p)
                                    p)
        repeat 3
        for digit = (%octalp (%byte-at fmt i))
        while digit
        do (setf value (+ (* value 8) digit))
           (incf i)
        finally (out-byte (ldb (byte 8 0) value))
                (return i)))

(defun %read-universal (fmt p count)
  "Return the number the COUNT hex digits at P of FMT write."
  (declare (type octets fmt)
           (type fixnum p)
           (type (member 4 8) count))
  (loop with value of-type (unsigned-byte 32) = 0
        for i of-type fixnum from p
        repeat count
        for digit = (%hex-at fmt i)
        do (unless digit
             (die "missing hexadecimal number in escape"))
           (setf value (+ (* value 16) (the (integer 0 15) digit)))
        finally (return value)))

(defun %escape-universal (fmt p c)
  "Print \\u or \\U, the letter C being at P of FMT; return the end."
  (declare (type octets fmt)
           (type fixnum p)
           (type byte8 c))
  ;; The code point is an unsigned word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((count (if (eql c 117) 4 8))
         (value (%read-universal fmt (1+ p) count)))
    (when (<= #xd800 value #xdfff)
      (die "invalid universal character name \\~a~(~v,'0x~)"
           (code-char c) count value))
    (if (and (< value char-code-limit)
             (or (utf8-locale-p) (< value 128)))
        (%out-utf8 value)
        ;; not representable in the locale: GNU prints the escape itself
        (out-string (format nil "\\~a~v,'0X" (code-char c) count value)))
    (+ p 1 count)))

(defun %escape-single (fmt p c)
  "Print the escape of the one letter C at P of FMT; return the end."
  (declare (type octets fmt)
           (type fixnum p)
           (type (or null byte8) c))
  (let ((byte (and c (c-escape-byte (code-char c)))))
    (cond
      (byte (out-byte byte)
            (1+ p))
      ((member c '(117 85))             ; \u \U
       (%escape-universal fmt p c))
      (t (out-byte 92)
         (cond (c (out-byte c)
                  (1+ p))
               (t p))))))

(defun print-esc (fmt start octal-0)
  "Print the backslash escape at FMT[START] (the backslash) and return
   the number of octets after the backslash that it used (print_esc)."
  (declare (type octets fmt)
           (type fixnum start))
  (let* ((p (1+ start))
         (c (%byte-at fmt p))
         (end (cond ((eql c 120) (%escape-hex fmt p))      ; \xHH
                    ((%octalp c) (%escape-octal fmt p octal-0))
                    ((eql c #.(char-code #\c))
                     (flush-output-buffer)
                     (throw 'printf-exit 0))
                    (t (%escape-single fmt p c)))))
    (declare (type fixnum end))
    (- end start 1)))

(defun print-esc-string (octets)
  "%b: the argument with its escapes interpreted (octal as \0NNN)."
  (declare (type octets octets))
  (let ((i 0) (n (length octets)))
    (declare (type fixnum i n))
    (loop while (< i n)
          do (if (= (aref octets i) 92)
                 (incf i (1+ (print-esc octets i t)))
                 (progn (out-byte (aref octets i)) (incf i))))))


;;; Arguments

(defun %numeric-report (arg problem trailing)
  (let ((q (quote-arg arg)))
    (case problem
      (:expected-numeric (diag "~a: expected a numeric value" q) (note-failure))
      (:range (diag "~a: ~a" q (strerror sb-posix:erange)) (note-failure))
      (:not-complete (diag "~a: value not completely converted" q)
                     (note-failure))))
  (when (and trailing (not *posixly-correct*))
    (diag
     "warning: ~a: character(s) following character constant have been ignored"
     (from-octets trailing))))

(defun %integer-arg (arg signed)
  (if arg
      (multiple-value-bind (v problem trailing)
          (parse-integer-argument arg signed)
        (%numeric-report arg problem trailing)
        v)
      0))

(defun %float-arg (arg)
  (if arg
      (multiple-value-bind (ld problem trailing) (parse-long-double arg)
        (%numeric-report arg problem trailing)
        ld)
      (make-long-double :finite nil 0 0)))

(defun %out-padded (octets end width flags)
  "Add the bytes of OCTETS before END, padded with blanks to WIDTH."
  (declare (type octets octets)
           (type fixnum end)
           (type (or null fixnum) width)
           (type flags flags))
  ;; A width can be any fixnum.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((pad (max 0 (- (or width 0) end))))
    (unless (flags-minus flags)
      (out-repeat 32 pad))
    (out-octets octets :end end)
    (when (flags-minus flags)
      (out-repeat 32 pad))))

(defun %out-chars (string)
  "Add STRING, each character of which is one byte, to the output."
  (declare (type simple-string string))
  ;; The string may be of base characters or not.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for c across string
        do (out-byte (ldb (byte 8 0) (char-code c)))))

(defun %out-char (arg width flags)
  "%c of the argument ARG, which is NIL if none is left."
  (declare (type (or null octets) arg)
           (type (or null fixnum) width)
           (type flags flags))
  ;; A width can be any fixnum.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((pad (max 0 (- (or width 0) 1)))
        (byte (if (and arg (plusp (length arg))) (aref arg 0) 0)))
    (unless (flags-minus flags)
      (out-repeat 32 pad))
    (out-byte byte)
    (when (flags-minus flags)
      (out-repeat 32 pad))))

(defun %out-quoted (arg)
  "%q: add ARG quoted so that a shell reads it back."
  (declare (type octets arg))
  ;; The quoted name is a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (out-octets (string-bytes (quote-string arg :shell-escape))))

(defun print-direc (conv flags width precision arg)
  "Print one conversion; ARG is an octet vector or NIL (no argument left)."
  (case conv
    ((#\d #\i)
     (%out-chars (format-integer (%integer-arg arg t) conv flags
                                 width precision)))
    ((#\o #\u #\x #\X)
     (%out-chars (format-integer (%integer-arg arg nil) conv flags
                                 width precision)))
    ((#\a #\A #\e #\E #\f #\F #\g #\G)
     (%out-chars (format-float (%float-arg arg) conv flags width precision)))
    (#\c (%out-char arg width flags))
    (#\s (if arg
             (%out-padded arg
                          (if precision
                              (min precision (length arg))
                              (length arg))
                          width flags)
             (out-repeat 32 (max 0 (or width 0))))))
  nil)


;;; print_formatted

;; Where the reading of one format stands: the position in it and the argument
;; counters of print_formatted.
(defstruct (scan (:copier nil) (:constructor make-scan (fmt args base)))
  (fmt (make-array 0 :element-type '(unsigned-byte 8)) :type octets)
  (args #() :type simple-vector)
  (base 0 :type fixnum)                 ; first argument of this pass
  (ok #xffff :type (unsigned-byte 16))  ; conversions the flags allow
  (pos 0 :type fixnum)
  (current -1 :type fixnum)             ; argument the directive reads
  (serial -1 :type fixnum)              ; last argument taken in order
  (end -1 :type fixnum)                 ; highest argument used
  (directive -1 :type fixnum))          ; argument named by %N$

(declaim (inline %peek %digit-byte-p))
(defun %peek (scan &optional (i (scan-pos scan)))
  "Return the byte of SCAN's format at index I, or 0 past its end."
  (declare (type scan scan)
           (type fixnum i))
  (let ((fmt (scan-fmt scan)))
    (if (< i (length fmt)) (aref fmt i) 0)))

(defun %digit-byte-p (byte)
  "Return true if BYTE is an ASCII digit."
  (declare (type byte8 byte))
  (<= 48 byte 57))

(declaim (ftype (function (scan fixnum)
                          (values (or null (integer 0 #x7fffffff)) fixnum
                                  &optional))
                %scan-number)
         (ftype (function (scan (integer 0 3))
                          (values (integer 0 #x7fffffff) &optional))
                %positional-index))

(defun %scan-number (scan start)
  "Read the digits of SCAN's format from START.

Returns the number they write, at most the largest int, or NIL if there are
none, and the index after them."
  (declare (type scan scan)
           (type fixnum start))
  (loop with n of-type (or null (integer 0 #x7fffffff)) = nil
        with i of-type fixnum = start
        for byte = (%peek scan i)
        while (%digit-byte-p byte)
        do (setf n (min #x7fffffff (+ (* (or n 0) 10) (- byte 48))))
           (incf i)
        finally (return (values n i))))

(defun %positional-index (scan pos)
  "Consume an N$ and return N, or 0 if SCAN's format has none here.

POS is 0 for the directive itself, 1 for its width, 2 for its precision and
3 for its value, which takes no N$."
  (declare (type scan scan)
           (type (integer 0 3) pos))
  (if (= pos 3)
      0
      (multiple-value-bind (n end) (%scan-number scan (scan-pos scan))
        (if (and n (> n 0) (= (%peek scan end) 36))
            (progn (setf (scan-pos scan) (1+ end))
                   n)
            0))))

(defun %take-argument (scan pos)
  "Choose the argument the part POS of a directive reads."
  (declare (type scan scan)
           (type (integer 0 3) pos))
  (let* ((named (%positional-index scan pos))
         (index (cond
                  ((> named 0)
                   (when (= pos 0)
                     (setf (scan-directive scan) (1- named)))
                   (1- named))
                  ((= pos 0) (setf (scan-directive scan) -1))
                  ((or (< pos 3) (< (scan-directive scan) 0))
                   (incf (scan-serial scan)))
                  (t (scan-directive scan)))))
    (declare (type fixnum index))
    (when (>= index 0)
      (setf (scan-current scan) index
            (scan-end scan) (max (scan-end scan) index)))))

(declaim (inline %current-argument))
(defun %current-argument (scan)
  "Return the argument SCAN is at, or NIL if none is left."
  (declare (type scan scan))
  ;; The index is a sum of fixnums.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((args (scan-args scan))
        (i (+ (scan-base scan) (scan-current scan))))
    (and (< i (length args))
         (the octets (aref args i)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; The conversion letters, a bit for each in this order.
  (defun %conversion-bit (letter)
    "Return the bit position of the conversion LETTER, 16 if it is none."
    (declare (type character letter))
    (or (position letter "aAcdeEfFgGiosuxX") 16))
  (defun %conversion-mask (letters)
    "Return the bits of all the conversion LETTERS."
    ;; Run while compiling.
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (loop for letter across letters
          sum (ash 1 (%conversion-bit letter)))))

(declaim (inline %forbid))
(defun %forbid (scan mask)
  "Rule the conversions of MASK out of SCAN's directive."
  (declare (type scan scan)
           (type (unsigned-byte 16) mask))
  (setf (scan-ok scan) (logandc2 (scan-ok scan) mask)))

(defun %scan-flags (scan flags)
  "Read SCAN's flag characters into FLAGS, ruling out conversions."
  (declare (type scan scan)
           (type flags flags))
  (loop (case (%peek scan)
          (39 (setf (flags-group flags) t)                     ; '
              (%forbid scan #.(%conversion-mask "aAceEosxX")))
          (73 (%forbid scan #.(%conversion-mask "aAceEosxX")))  ; I
          (45 (setf (flags-minus flags) t))
          (43 (setf (flags-plus flags) t))
          (32 (setf (flags-space flags) t))
          (35 (setf (flags-hash flags) t)
              (%forbid scan #.(%conversion-mask "cdisu")))
          (48 (setf (flags-zero flags) t)
              (%forbid scan #.(%conversion-mask "cs")))
          (t (return)))
        (incf (scan-pos scan))))

(defun %star-argument (scan pos)
  "Take the argument a * at POS stands for.

Returns its value and text, or 0 and NIL if no argument is left."
  (declare (type scan scan)
           (type (integer 1 2) pos))
  ;; The argument can be any integer printf accepts.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (incf (scan-pos scan))
  (%take-argument scan pos)
  (let ((arg (%current-argument scan)))
    (if arg
        (values (the (signed-byte 64) (%integer-arg arg t)) arg)
        (values 0 nil))))

(defun %scan-width (scan)
  "Read the field width at SCAN's position; return it, or NIL for none."
  (declare (type scan scan))
  ;; The argument of a * is any signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (= (%peek scan) 42)
      (multiple-value-bind (width arg) (%star-argument scan 1)
        (unless (<= (- (expt 2 31)) width (1- (expt 2 31)))
          (die "invalid field width: ~a" (quote-arg arg)))
        width)
      (multiple-value-bind (width end) (%scan-number scan (scan-pos scan))
        (setf (scan-pos scan) end)
        width)))

(defun %scan-precision (scan)
  "Read the precision at SCAN's position.

Returns NIL if there is none, and a negative number if a * gave one."
  (declare (type scan scan))
  ;; The argument of a * is any signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((/= (%peek scan) 46) nil)
    (t
     (incf (scan-pos scan))
     (%forbid scan #.(%conversion-mask "c"))
     (if (= (%peek scan) 42)
         (multiple-value-bind (precision arg) (%star-argument scan 2)
           (when (> precision #x7fffffff)
             (die "invalid precision: ~a" (quote-arg arg)))
           (max -1 precision))
         (multiple-value-bind (precision end)
             (%scan-number scan (scan-pos scan))
           (setf (scan-pos scan) end)
           (or precision 0))))))

(defun %check-conversion (scan start)
  "Fail if the flags do not allow the letter at SCAN's position.

START is where the directive begins."
  (declare (type scan scan)
           (type fixnum start))
  (unless (logbitp (%conversion-bit (code-char (%peek scan))) (scan-ok scan))
    (let ((fmt (scan-fmt scan)))
      (die "~a: invalid conversion specification"
           (from-octets fmt :start start
                            :end (min (length fmt) (1+ (scan-pos scan))))))))

(defun %check-size (conversion width precision)
  "Fail as C's printf does where a field would be too long for it."
  (declare (type character conversion)
           (type (or null fixnum) width precision))
  ;; A negated width can be one more than the largest int.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (or (and width (>= (abs width) +int-max+))
            ;; A string only has the precision as its limit.
            (and precision
                 (>= precision +int-max+)
                 (char/= conversion #\s)))
    (die "write error")))

(defun %print-conversion (scan start)
  "Print the directive begun at START, from its flags on."
  (declare (type scan scan)
           (type fixnum start))
  ;; Widths and precisions go up to the largest int, and a negative width
  ;; given by an argument is negated.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (setf (scan-ok scan) #xffff)
  (let ((flags (make-flags)))
    (%scan-flags scan flags)
    (let ((width (%scan-width scan))
          (precision (%scan-precision scan)))
      ;; Length modifiers (l L h j t z) are skipped.
      (loop while (case (%peek scan) ((108 76 104 106 116 122) t))
            do (incf (scan-pos scan)))
      (%check-conversion scan start)
      (%take-argument scan 3)
      (%check-size (code-char (%peek scan)) width precision)
      (when (and width (< width 0))
        (setf (flags-minus flags) t
              width (- width)))
      (print-direc (code-char (%peek scan)) flags width
                   (and precision (>= precision 0) precision)
                   (%current-argument scan)))))

(defun %print-percent (scan)
  "Print the directive whose % SCAN is at, leaving SCAN on its last byte."
  (declare (type scan scan))
  (let ((start (scan-pos scan)))
    (incf (scan-pos scan))
    (if (= (%peek scan) 37)
        (out-byte 37)
        (progn
          (%take-argument scan 0)
          (case (%peek scan)
            (98                         ; %b
             (%take-argument scan 3)
             (let ((arg (%current-argument scan)))
               (when arg (print-esc-string arg))))
            (113                        ; %q
             (%take-argument scan 3)
             (let ((arg (%current-argument scan)))
               (when arg (%out-quoted arg))))
            (t (%print-conversion scan start)))))))

(defun print-formatted (fmt args &optional (start 0))
  "Print FMT (octets) once with ARGS (a vector of octet vectors) from START.
Returns the number of arguments used."
  (declare (type octets fmt)
           (type simple-vector args)
           (type fixnum start))
  ;; The count left is a difference of fixnums.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with scan = (make-scan fmt args start)
        while (< (scan-pos scan) (length fmt))
        do (let ((c (%peek scan)))
             (case c
               (37 (%print-percent scan))
               (92 (incf (scan-pos scan)
                         (print-esc fmt (scan-pos scan) nil)))
               (t (out-byte c)))
             (incf (scan-pos scan)))
        finally (return (min (- (length args) start)
                             (1+ (scan-end scan))))))

;;; api.cl ends here

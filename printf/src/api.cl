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

(defconstant +int-min+ (- -1 +int-max+))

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
  (and (< i (length fmt)) (aref fmt i)))

(defun %hex-at (fmt i)
  "Return the value of the hex digit at I of FMT, or NIL if there is none."
  (let ((b (%byte-at fmt i)))
    (and b (hex-digit-char-p (code-char b)))))

(defun %escape-hex (fmt p)
  "Print \\xHH, whose x is at P of FMT; return the index after it."
  (loop with value = 0
        with i = (1+ p)
        repeat 2
        for digit = (%hex-at fmt i)
        while digit
        do (setf value (+ (* value 16) digit))
           (incf i)
        finally (when (= i (1+ p))
                  (die "missing hexadecimal number in escape"))
                (out-byte value)
                (return i)))

(defun %escape-octal (fmt p octal-0)
  "Print the octal escape at P of FMT; return the index after it.

OCTAL-0 says that it has a leading 0 which does not count."
  (loop with value = 0
        with i = (if (and octal-0 (eql (%byte-at fmt p) #.(char-code #\0)))
                     (1+ p)
                     p)
        repeat 3
        for b = (%byte-at fmt i)
        for digit = (and b (octal-digit-char-p (code-char b)))
        while digit
        do (setf value (+ (* value 8) digit))
           (incf i)
        finally (out-byte (ldb (byte 8 0) value))
                (return i)))

(defun %read-universal (fmt p count)
  "Return the number written by the COUNT hex digits of FMT starting at P."
  (loop with value = 0
        for i from p
        repeat count
        for digit = (%hex-at fmt i)
        do (unless digit
             (die "missing hexadecimal number in escape"))
           (setf value (+ (* value 16) digit))
        finally (return value)))

(defun %escape-universal (fmt p c)
  "Print \\u or \\U, the letter C being at P of FMT; return the end."
  (let* ((count (if (eql c #.(char-code #\u)) 4 8))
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
  "Print escaped letter C at P of FMT; return the end."
  (let ((byte (and c (c-escape-byte (code-char c)))))
    (cond
      (byte (out-byte byte)
            (1+ p))
      ((or (eql c #.(char-code #\u)) (eql c #.(char-code #\U)))
       (%escape-universal fmt p c))
      (t (out-byte #.(char-code #\\))
         (cond (c (out-byte c)
                  (1+ p))
               (t p))))))

(defun print-esc (fmt start octal-0)
  "Print the backslash escape at FMT[START] (the backslash) and return
   the number of octets after the backslash that it used (print_esc)."
  (let* ((p (1+ start))
         (c (%byte-at fmt p))
         (end (cond ((eql c #.(char-code #\x)) (%escape-hex fmt p))
                    ((and c (octal-digit-char-p (code-char c)))
                     (%escape-octal fmt p octal-0))
                    ((eql c #.(char-code #\c))
                     (flush-printed)
                     (throw 'printf-exit 0))
                    (t (%escape-single fmt p c)))))
    (- end start 1)))

(defun print-esc-string (octets)
  "%b: the argument with its escapes interpreted (octal as \0NNN)."
  (loop with i = 0
        with n = (length octets)
        while (< i n) do
          (if (= (aref octets i) #.(char-code #\\))
              (incf i (1+ (print-esc octets i t)))
              (progn (out-byte (aref octets i))
                     (incf i)))))


;;; Arguments

(defun %numeric-report (arg problem trailing)
  (let ((q (quote-arg arg)))
    (case problem
      (:expected-numeric
       (report "~a: expected a numeric value" q)
       (note-failure))
      (:range (report "~a: ~a" q (strerror sb-posix:erange)) (note-failure))
      (:not-complete (report "~a: value not completely converted" q)
                     (note-failure))))
  (when (and trailing (not *posixly-correct*))
    (report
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
  (let ((pad (max 0 (- (or width 0) end))))
    (unless (flags-minus flags)
      (out-repeat #.(char-code #\Space) pad))
    (out-octets octets :end end)
    (when (flags-minus flags)
      (out-repeat #.(char-code #\Space) pad))))

(defun %out-char (arg width flags)
  "%c of the argument ARG, which is NIL if none is left."
  (let ((pad (max 0 (- (or width 0) 1)))
        (byte (if (and arg (plusp (length arg))) (aref arg 0) 0)))
    (unless (flags-minus flags)
      (out-repeat #.(char-code #\Space) pad))
    (out-byte byte)
    (when (flags-minus flags)
      (out-repeat #.(char-code #\Space) pad))))

(defun print-direc (conv flags width precision arg)
  "Print one conversion; ARG is an octet vector or NIL (no argument left)."
  (case conv
    ((#\d #\i)
     (out-octets (string-bytes (format-integer (%integer-arg arg t) conv flags
                                               width precision))))
    ((#\o #\u #\x #\X)
     (out-octets (string-bytes (format-integer (%integer-arg arg nil)
                                               conv flags width precision))))
    ((#\a #\A #\e #\E #\f #\F #\g #\G)
     (out-octets (string-bytes (format-float (%float-arg arg) conv flags
                                             width precision))))
    (#\c (%out-char arg width flags))
    (#\s (if arg
             (%out-padded arg
                          (if precision
                              (min precision (length arg))
                              (length arg))
                          width flags)
             (out-repeat #.(char-code #\Space) (max 0 (or width 0))))))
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

(declaim (inline %peek))
(defun %peek (scan &optional (i (scan-pos scan)))
  "Return the byte of SCAN's format at index I, or 0 past its end."
  (let ((fmt (scan-fmt scan)))
    (if (< i (length fmt))
        (aref fmt i)
        0)))

(declaim (ftype (function (scan fixnum)
                          (values (or null (integer 0 #.+int-max+)) fixnum
                                  &optional))
                %scan-number)
         (ftype (function (scan (integer 0 3))
                          (values (integer 0 #.+int-max+) &optional))
                %positional-index))

(defun %scan-number (scan start)
  "Read the digits of SCAN's format from START.

Returns the number they write, at most +INT-MAX+, or NIL if there are none,
and the index after them."
  (loop with n = nil
        with i = start
        for ch = (code-char (%peek scan i))
        while (decimal-digit-char-p ch :ascii)
        do (let ((digit (- (char-code ch) #.(char-code #\0))))
             (setf n (min +int-max+ (+ (* (or n 0) 10) digit))))
           (incf i)
        finally (return (values n i))))

(defun %positional-index (scan pos)
  "Consume an N$ and return N, or 0 if SCAN's format has none here.

POS is 0 for the directive itself, 1 for its width, 2 for its precision and
3 for its value, which takes no N$."
  (if (= pos 3)
      0
      (multiple-value-bind (n end) (%scan-number scan (scan-pos scan))
        (if (and n (> n 0) (= (%peek scan end) #.(char-code #\$)))
            (progn (setf (scan-pos scan) (1+ end))
                   n)
            0))))

(defun %take-argument (scan pos)
  "Choose the argument the part POS of a directive reads."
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
    (when (>= index 0)
      (setf (scan-current scan) index
            (scan-end scan) (max (scan-end scan) index)))))

(declaim (inline %current-argument))
(defun %current-argument (scan)
  "Return the argument SCAN is at, or NIL if none is left."
  (let ((args (scan-args scan))
        (i (+ (scan-base scan) (scan-current scan))))
    (and (< i (length args))
         (aref args i))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; The conversion letters, a bit for each in this order.
  (defun %conversion-bit (letter)
    "Return the bit position of the conversion LETTER, 16 if it is none."
    (or (position letter "aAcdeEfFgGiosuxX") 16))
  (defun %conversion-mask (letters)
    "Return the bits of all the conversion LETTERS."
    (loop for letter across letters
          sum (ash 1 (%conversion-bit letter)))))

(declaim (inline %forbid))
(defun %forbid (scan mask)
  "Rule the conversions of MASK out of SCAN's directive."
  (setf (scan-ok scan) (logandc2 (scan-ok scan) mask)))

(defun %scan-flags (scan flags)
  "Read SCAN's flag characters into FLAGS, ruling out conversions."
  (loop (case (%peek scan)
          (#.(char-code #\')
           (setf (flags-group flags) t)
           (%forbid scan #.(%conversion-mask "aAceEosxX")))
          (#.(char-code #\I)
           (%forbid scan #.(%conversion-mask "aAceEosxX")))
          (#.(char-code #\-) (setf (flags-minus flags) t))
          (#.(char-code #\+) (setf (flags-plus flags) t))
          (#.(char-code #\Space) (setf (flags-space flags) t))
          (#.(char-code #\#)
           (setf (flags-hash flags) t)
           (%forbid scan #.(%conversion-mask "cdisu")))
          (#.(char-code #\0)
           (setf (flags-zero flags) t)
           (%forbid scan #.(%conversion-mask "cs")))
          (t (return)))
        (incf (scan-pos scan))))

(defun %star-argument (scan pos)
  "Take the argument a * at POS stands for.

Returns its value and text, or 0 and NIL if no argument is left."
  (incf (scan-pos scan))
  (%take-argument scan pos)
  (let ((arg (%current-argument scan)))
    (if arg
        (values (%integer-arg arg t) arg)
        (values 0 nil))))

(defun %scan-width (scan)
  "Read the field width at SCAN's position; return it, or NIL for none."
  (if (= (%peek scan) #.(char-code #\*))
      (multiple-value-bind (width arg) (%star-argument scan 1)
        (unless (<= +int-min+ width +int-max+)
          (die "invalid field width: ~a" (quote-arg arg)))
        width)
      (multiple-value-bind (width end) (%scan-number scan (scan-pos scan))
        (setf (scan-pos scan) end)
        width)))

(defun %scan-precision (scan)
  "Read the precision at SCAN's position.

Returns NIL if there is none, and a negative number if a * gave one."
  (cond
    ((/= (%peek scan) #.(char-code #\.)) nil)
    (t
     (incf (scan-pos scan))
     (%forbid scan #.(%conversion-mask "c"))
     (if (= (%peek scan) #.(char-code #\*))
         (multiple-value-bind (precision arg) (%star-argument scan 2)
           (when (> precision +int-max+)
             (die "invalid precision: ~a" (quote-arg arg)))
           (max -1 precision))
         (multiple-value-bind (precision end)
             (%scan-number scan (scan-pos scan))
           (setf (scan-pos scan) end)
           (or precision 0))))))

(defun %check-conversion (scan start)
  "Fail if the flags do not allow the letter at SCAN's position.

START is where the directive begins."
  (unless (logbitp (%conversion-bit (code-char (%peek scan))) (scan-ok scan))
    (let ((fmt (scan-fmt scan)))
      (die "~a: invalid conversion specification"
           (from-octets fmt :start start
                            :end (min (length fmt) (1+ (scan-pos scan))))))))

(defun %check-size (conversion width precision)
  "Fail as C's printf does where a field would be too long for it."
  (when (or (and width (>= (abs width) +int-max+))
            ;; A string only has the precision as its limit.
            (and precision
                 (>= precision +int-max+)
                 (char/= conversion #\s)))
    (die "write error")))

(defun %print-conversion (scan start)
  "Print the directive begun at START, from its flags on."
  (setf (scan-ok scan) #xffff)
  (let ((flags (make-flags)))
    (%scan-flags scan flags)
    (let ((width (%scan-width scan))
          (precision (%scan-precision scan)))
      ;; Length modifiers (l L h j t z) are skipped.
      (loop while (case (%peek scan)
                    ((#.(char-code #\l) #.(char-code #\L)
                      #.(char-code #\h) #.(char-code #\j)
                      #.(char-code #\t) #.(char-code #\z))
                     t))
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
  (let ((start (scan-pos scan)))
    (incf (scan-pos scan))
    (if (= (%peek scan) #.(char-code #\%))
        (out-byte #.(char-code #\%))
        (progn
          (%take-argument scan 0)
          (case (%peek scan)
            (#.(char-code #\b)
             (%take-argument scan 3)
             (let ((arg (%current-argument scan)))
               (when arg (print-esc-string arg))))
            (#.(char-code #\q)
             (%take-argument scan 3)
             (let ((arg (%current-argument scan)))
               ;; %q: so that a shell reads it back.
               (when arg
                 (out-quoted arg :shell-escape))))
            (t (%print-conversion scan start)))))))

(defun print-formatted (fmt args &optional (start 0))
  "Print FMT (octets) once with ARGS (a vector of octet vectors) from START.
Returns the number of arguments used."
  (loop with scan = (make-scan fmt args start)
        while (< (scan-pos scan) (length fmt))
        do (let ((c (%peek scan)))
             (case c
               (#.(char-code #\%) (%print-percent scan))
               (#.(char-code #\\)
                (incf (scan-pos scan)
                      (print-esc fmt (scan-pos scan) nil)))
               (t (out-byte c)))
             (incf (scan-pos scan)))
        finally (return (min (- (length args) start)
                             (1+ (scan-end scan))))))

;;; api.cl ends here

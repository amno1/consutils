;;; printf.cl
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

;;; The part of C printf that stat's directives need: %s, %ld, %lu, %lo and
;;; %lx with flags, width and precision, as glibc formats them.  The output
;;; goes to the stdout buffer.  tests/test-printf.lisp compares the results
;;; with snprintf.
;;;
;;; GNU stat hands the user's flags to printf, minus those that make no sense
;;; for the conversion; the emitters below name the ones each of them keeps.
;;; The I flag (locale digits) is kept by none of the numeric ones.

;;; Code:

(in-package :stat.api)

(declaim (optimize (speed 3) (safety 1)))


;; Widths and precisions are generic integers: users write any number.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (printf-spec (:copier nil))
    "Flags, width and precision of one printf directive."
    (left-p nil :type boolean)
    (plus-p nil :type boolean)
    (space-p nil :type boolean)
    (alt-p nil :type boolean)
    (zero-p nil :type boolean)
    (group-p nil :type boolean)
    (width 0 :type (integer 0))
    (precision nil :type (or null (integer 0)))))

(declaim (inline %note-flag))
(defun %note-flag (spec flag)
  "Record the flag character FLAG in SPEC."
  (declare (type printf-spec spec)
           (type character flag))
  (case flag
    (#\- (setf (printf-spec-left-p spec) t))
    (#\+ (setf (printf-spec-plus-p spec) t))
    (#\Space (setf (printf-spec-space-p spec) t))
    (#\# (setf (printf-spec-alt-p spec) t))
    (#\0 (setf (printf-spec-zero-p spec) t))
    (#\' (setf (printf-spec-group-p spec) t))))

(defun %read-count (string start)
  "Return the number at START of STRING, or 0, and the index after it."
  (declare (type cstring string)
           (type fixnum start))
  ;; A width can be written with any number of digits.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with n of-type (integer 0) = 0
        with i of-type fixnum = start
        for digit = (and (< i (length string))
                         (let ((ch (char string i)))
                           (and (decimal-digit-char-p ch :ascii)
                                (digit-char-p ch))))
        while digit
        do (setf n (min (1+ +int-max+) (+ (* n 10) digit)))
           (incf i)
        finally (return (values n i))))

(defun %parse-spec (prefix allowed)
  "Parse PREFIX, a directive from its % up to but not including its letter.

ALLOWED is a string of the flags to keep."
  (declare (type string prefix)
           (type simple-string allowed))
  ;; Widths are generic integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (prefix)
    (let* ((spec (make-printf-spec))
           (flags-end (or (position-if-not (lambda (c) (find c "'-+ #0I"))
                                           prefix :start 1)
                          (length prefix))))
      (loop for i from 1 below flags-end
            for flag = (char prefix i)
            when (find flag allowed)
              do (%note-flag spec flag))
      (multiple-value-bind (width end) (%read-count prefix flags-end)
        (setf (printf-spec-width spec) width)
        (when (and (< end (length prefix))
                   (char= (char prefix end) #\.))
          (setf (printf-spec-precision spec)
                (values (%read-count prefix (1+ end))))))
      spec)))

(declaim (inline %too-wide-p))
(defun %too-wide-p (spec)
  "Return true if printf would refuse SPEC and print nothing."
  (declare (type printf-spec spec))
  (let ((precision (printf-spec-precision spec)))
    (or (> (printf-spec-width spec) +int-max+)
        (and precision (> precision +int-max+)))))


;;; Output

(declaim (inline %push-repeated))
(defun %push-repeated (char count)
  "Output CHAR COUNT times."
  (declare (type character char)
           (type fixnum count))
  (loop repeat count
        do (out-push-byte (char-code char))))

(declaim (inline %push-octets))
(defun %push-octets (octets end)
  "Output the first END bytes of OCTETS."
  (declare (type octets octets)
           (type fixnum end))
  (loop for i from 0 below end
        do (out-push-byte (aref octets i))))

(defun %emit-field (spec sign zeros body end zero-fill-p)
  "Output one field padded to the width of SPEC; return its length.

SIGN        is the sign or base prefix, a string.
ZEROS       is how many zeros the precision asks for in front of BODY.
BODY, END   are the bytes of the value and how many of them to print.
ZERO-FILL-P says to pad with zeros after SIGN rather than with spaces."
  (declare (type printf-spec spec)
           (type simple-string sign)
           (type fixnum zeros)
           (type octets body)
           (type fixnum end))
  ;; Widths are generic integers until they are known to fit.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((length (+ (length sign) zeros end))
         (pad (max 0 (- (the fixnum (printf-spec-width spec)) length)))
         (left (printf-spec-left-p spec)))
    (declare (type fixnum length pad))
    (unless (or left zero-fill-p)
      (%push-repeated #\Space pad))
    (out-push-string sign)
    (when (and zero-fill-p (not left))
      (%push-repeated #\0 pad))
    (%push-repeated #\0 zeros)
    (%push-octets body end)
    (when left
      (%push-repeated #\Space pad))
    (+ length pad)))


;;; Conversions

(defun %digit-octets (spec magnitude radix)
  "Return the bytes SPEC prints for MAGNITUDE in RADIX, and the digit count."
  (declare (type printf-spec spec)
           (type (unsigned-byte 64) magnitude)
           (type (member 8 10 16) radix))
  ;; The value is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (and (zerop magnitude) (eql (printf-spec-precision spec) 0))
      (values (make-array 0 :element-type '(unsigned-byte 8)) 0)
      (let ((digits (coerce (string-downcase
                             (write-to-string magnitude :base radix))
                            'simple-string)))
        (values (if (and (printf-spec-group-p spec) (= radix 10))
                    (string-bytes (group-digits digits))
                    (map 'octets #'char-code digits))
                (length digits)))))

(declaim (inline %number-sign))
(defun %number-sign (spec magnitude radix signed-p negative-p)
  "Return what goes in front of a number: its sign or its base prefix."
  (declare (type printf-spec spec)
           (type (unsigned-byte 64) magnitude)
           (type (member 8 10 16) radix))
  (cond (negative-p "-")
        ((and signed-p (printf-spec-plus-p spec)) "+")
        ((and signed-p (printf-spec-space-p spec)) " ")
        ((and (= radix 16) (printf-spec-alt-p spec) (/= magnitude 0)) "0x")
        (t "")))

(declaim (inline %leading-zeros))
(defun %leading-zeros (spec magnitude radix length)
  "Return how many zeros go before the LENGTH digits of MAGNITUDE."
  ;; The precision counts digits, not the separators between them.
  (declare (type printf-spec spec)
           (type fixnum length))
  ;; Precisions are generic integers until they are known to fit.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((zeros (max 0 (- (or (printf-spec-precision spec) 0) length))))
    ;; The # flag makes an octal number start with a zero.
    (if (and (= radix 8) (printf-spec-alt-p spec) (zerop zeros)
             (or (/= magnitude 0) (zerop length)))
        1
        zeros)))

(defun %format-number (spec magnitude radix signed-p negative-p)
  "Output an integer as SPEC says; return the number of bytes written."
  (declare (type printf-spec spec)
           (type (unsigned-byte 64) magnitude)
           (type (member 8 10 16) radix))
  ;; The value is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (%too-wide-p spec)
      0
      (multiple-value-bind (body digits)
          (%digit-octets spec magnitude radix)
        (%emit-field spec
                     (%number-sign spec magnitude radix signed-p negative-p)
                     (%leading-zeros spec magnitude radix digits)
                     body
                     (length body)
                     (and (printf-spec-zero-p spec)
                          (null (printf-spec-precision spec)))))))

(defun %emit-string (prefix s)
  "Output the string S as the directive PREFIX says."
  (declare (type string prefix)
           (type string s))
  ;; Precisions are generic integers until they are known to fit.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; Only - counts: printf pads strings with spaces even when given 0.
  (let ((spec (%parse-spec prefix "-")))
    (if (%too-wide-p spec)
        0
        (let* ((octets (string-bytes s))
               (precision (printf-spec-precision spec))
               (end (if precision
                        (min precision (length octets))
                        (length octets))))
          (%emit-field spec "" 0 octets end nil)))))

;; &optional in these types says that no further values are returned.  Without
;; it callers could not rely on the number of values.
(declaim (ftype (function (string s64) (values fixnum &optional))
                %emit-int)
         (ftype (function (string u64) (values fixnum &optional))
                %emit-uint %emit-oct %emit-hex))

(defun %emit-int (prefix n)
  "Output the signed long N as the directive PREFIX says."
  (declare (type string prefix)
           (type s64 n))
  ;; The most negative long has an unsigned magnitude.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%format-number (%parse-spec prefix "'-+ 0") (abs n) 10 t (minusp n)))

(defun %emit-minus-zero (prefix)
  "Output \"-0\" as the directive PREFIX says."
  (declare (type string prefix))
  (%format-number (%parse-spec prefix "'-+ 0") 0 10 t t))

(defun %emit-uint (prefix n)
  "Output the unsigned long N in decimal as the directive PREFIX says."
  (declare (type string prefix)
           (type u64 n))
  ;; The value is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%format-number (%parse-spec prefix "'-0") n 10 nil nil))

(defun %emit-oct (prefix n)
  "Output the unsigned long N in octal as the directive PREFIX says."
  (declare (type string prefix)
           (type u64 n))
  ;; The value is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%format-number (%parse-spec prefix "-#0") n 8 nil nil))

(defun %emit-hex (prefix n)
  "Output the unsigned long N in hex as the directive PREFIX says."
  (declare (type string prefix)
           (type u64 n))
  ;; The value is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%format-number (%parse-spec prefix "-#0") n 16 nil nil))

;;; printf.cl ends here

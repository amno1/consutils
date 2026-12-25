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


(declaim (type simple-string +printf-flags+))
(defparameter +printf-flags+ "'-+ #0I")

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

(declaim (inline %note-flag %skip-flags))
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

(defun %skip-flags (string start &optional end)
  "Return the first index in STRING[START..END) that is not a printf flag."
  (declare (type cstring string)
           (type fixnum start)
           (type (or null fixnum) end))
  (loop with limit of-type fixnum = (or end (length string))
        with i of-type fixnum = start
        while (and (< i limit) (find (char string i) +printf-flags+))
        do (incf i)
        finally (return i)))

(defun %read-count (string start &optional end)
  "Return the number at START of STRING[..END), or 0, and the index after it."
  (declare (type cstring string)
           (type fixnum start)
           (type (or null fixnum) end)
           (inline decimal-digit-char-p))
  (loop with limit of-type fixnum = (or end (length string))
        with n of-type (integer 0 #.(1+ +int-max+)) = 0
        with i of-type fixnum = start
        for digit = (and (< i limit)
                         (let ((ch (char string i)))
                           (and (decimal-digit-char-p ch :ascii)
                                (the (integer 0 9) (- (char-code ch) 48)))))
        while digit
        do (setf n (min #.(1+ +int-max+) (+ (* n 10) digit)))
           (incf i)
        finally (return (values n i))))

(defun %parse-spec (prefix allowed &key (start 0) end)
  "Parse PREFIX[START..END), a directive from its % up to but not including
its letter.

ALLOWED is a string of the flags to keep."
  (declare (type string prefix)
           (type simple-string allowed)
           (type fixnum start)
           (type (or null fixnum) end))
  ;; Widths are generic integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (prefix)
    (let* ((limit (or end (length prefix)))
           (spec (make-printf-spec))
           (flags-end (%skip-flags prefix (1+ start) limit)))
      (declare (type fixnum limit flags-end))
      (loop for i of-type fixnum from (1+ start) below flags-end
            for flag = (char prefix i)
            when (find flag allowed)
              do (%note-flag spec flag))
      (multiple-value-bind (width pend) (%read-count prefix flags-end limit)
        (setf (printf-spec-width spec) width)
        (when (and (< pend limit)
                   (char= (char prefix pend) #\.))
          (setf (printf-spec-precision spec)
                (values (%read-count prefix (1+ pend) limit)))))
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
(defun %push-octets (octets start end)
  "Output OCTETS[START..END)."
  (declare (type octets octets)
           (type fixnum start end))
  (loop for i of-type fixnum from start below end
        do (out-push-byte (aref octets i))))

(defun %emit-field (spec sign zeros body start end zero-fill-p)
  "Output one field padded to the width of SPEC; return its length.

SIGN        is the sign or base prefix, a string.
ZEROS       is how many zeros the precision asks for in front of BODY.
BODY        is the byte vector holding the value from START to END.
ZERO-FILL-P says to pad with zeros after SIGN rather than with spaces."
  (declare (type printf-spec spec)
           (type simple-string sign)
           (type octets body)
           (type fixnum zeros start end))
  ;; Widths are generic integers until they are known to fit.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((body-len (- end start))
         (length (+ (length sign) zeros body-len))
         (pad (max 0 (- (the fixnum (printf-spec-width spec)) length)))
         (left (printf-spec-left-p spec)))
    (declare (type fixnum body-len length pad))
    (unless (or left zero-fill-p)
      (%push-repeated #\Space pad))
    (out-push-string sign)
    (when (and zero-fill-p (not left))
      (%push-repeated #\0 pad))
    (%push-repeated #\0 zeros)
    (%push-octets body start end)
    (when left
      (%push-repeated #\Space pad))
    (+ length pad)))


;;; Conversions

(defun %fill-digits (buf magnitude radix)
  "Write MAGNITUDE in RADIX at the end of 22-byte BUF; return start index."
  (declare (type (simple-array (unsigned-byte 8) (22)) buf)
           (type (unsigned-byte 64) magnitude)
           (type (member 8 10 16) radix))
  ;; MAGNITUDE is any unsigned 64-bit integer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (zerop magnitude)
      (progn
        (setf (aref buf 21) 48)
        21)
      (loop with i of-type (integer 0 22) = 22
            with m of-type (unsigned-byte 64) = magnitude
            while (plusp m)
            do (multiple-value-bind (q r) (truncate m radix)
                 (decf i)
                 (setf (aref buf i)
                       (if (< r 10) (+ 48 r) (+ 87 r)))
                 (setf m q))
            finally (return i))))

(defun %group-digit-bytes (buf start end)
  "Return BUF[START..END) with locale thousands separators as octets."
  (declare (type (simple-array (unsigned-byte 8) (22)) buf)
           (type (integer 0 22) start end))
  (let* ((len (- end start))
         (str (make-string len :element-type 'base-char)))
    (dotimes (k len)
      (setf (schar str k) (code-char (aref buf (+ start k)))))
    (string-bytes (group-digits str))))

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
  (when (%too-wide-p spec)
    (return-from %format-number 0))
  (let ((buf (make-array 22 :element-type '(unsigned-byte 8))))
    (declare (dynamic-extent buf))
    (let* ((zero-prec-p (and (zerop magnitude)
                             (eql (printf-spec-precision spec) 0)))
           (start (if zero-prec-p 22 (%fill-digits buf magnitude radix)))
           (digits (- 22 start))
           (sign (%number-sign spec magnitude radix signed-p negative-p))
           (zeros (%leading-zeros spec magnitude radix digits))
           (zero-fill-p (and (printf-spec-zero-p spec)
                             (null (printf-spec-precision spec)))))
      (declare (type (integer 0 22) start digits))
      (if (and (plusp digits) (= radix 10) (printf-spec-group-p spec))
          (let ((grouped (%group-digit-bytes buf start 22)))
            (%emit-field spec sign zeros grouped 0 (length grouped)
                         zero-fill-p))
          (%emit-field spec sign zeros buf start 22 zero-fill-p)))))

(declaim (inline %ensure-spec))
(defun %ensure-spec (spec-or-prefix allowed)
  "Return SPEC-OR-PREFIX if already a PRINTF-SPEC, else parse it."
  (declare (type (or string printf-spec) spec-or-prefix)
           (type simple-string allowed))
  (if (typep spec-or-prefix 'printf-spec)
      spec-or-prefix
      (%parse-spec spec-or-prefix allowed)))

(defun %emit-string (spec-or-prefix s)
  "Output the string S as the directive SPEC-OR-PREFIX says."
  (declare (type (or string printf-spec) spec-or-prefix)
           (type string s))
  ;; Precisions are generic integers until they are known to fit.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; Only - counts: printf pads strings with spaces even when given 0.
  (let ((spec (%ensure-spec spec-or-prefix "-")))
    (if (%too-wide-p spec)
        0
        (let* ((octets (string-bytes s))
               (precision (printf-spec-precision spec))
               (end (if precision
                        (min precision (length octets))
                        (length octets))))
          (%emit-field spec "" 0 octets 0 end nil)))))

;; &optional in these types says that no further values are returned.  Without
;; it callers could not rely on the number of values.
(declaim (ftype (function ((or string printf-spec) s64)
                          (values fixnum &optional))
                %emit-int)
         (ftype (function ((or string printf-spec) u64)
                          (values fixnum &optional))
                %emit-uint %emit-oct %emit-hex))

(defun %emit-int (spec-or-prefix n)
  "Output the signed long N as the directive SPEC-OR-PREFIX says."
  (declare (type (or string printf-spec) spec-or-prefix)
           (type s64 n))
  ;; The most negative long has an unsigned magnitude.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%format-number (%ensure-spec spec-or-prefix "'-+ 0")
                  (abs n) 10 t (minusp n)))

(defun %emit-minus-zero (spec-or-prefix)
  "Output \"-0\" as the directive SPEC-OR-PREFIX says."
  (declare (type (or string printf-spec) spec-or-prefix))
  (%format-number (%ensure-spec spec-or-prefix "'-+ 0") 0 10 t t))

(defun %emit-uint (spec-or-prefix n)
  "Output the unsigned long N in decimal as the directive SPEC-OR-PREFIX says."
  (declare (type (or string printf-spec) spec-or-prefix)
           (type u64 n))
  ;; The value is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%format-number (%ensure-spec spec-or-prefix "'-0") n 10 nil nil))

(defun %emit-oct (spec-or-prefix n)
  "Output the unsigned long N in octal as the directive SPEC-OR-PREFIX says."
  (declare (type (or string printf-spec) spec-or-prefix)
           (type u64 n))
  ;; The value is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%format-number (%ensure-spec spec-or-prefix "-#0") n 8 nil nil))

(defun %emit-hex (spec-or-prefix n)
  "Output the unsigned long N in hex as the directive SPEC-OR-PREFIX says."
  (declare (type (or string printf-spec) spec-or-prefix)
           (type u64 n))
  ;; The value is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%format-number (%ensure-spec spec-or-prefix "-#0") n 16 nil nil))

;;; printf.cl ends here

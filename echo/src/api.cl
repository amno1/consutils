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

;;; The backslash escapes of `echo -e' (the "v9" syntax of echo.c): \\ \a
;;; \b \c \e \f \n \r \t \v, \0NNN and \NNN (octal, up to three digits,
;;; after the optional 0) and \xHH (one or two hex digits).  Anything else,
;;; and a \x without a hex digit, is left as it is.

;;; Code:

(in-package :echo.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline %read-hex-byte %read-octal-byte %emit-escape %append-octets))

(defun %read-hex-byte (octets i n)
  "Parse 1 or 2 hex digits at OCTETS[I..N).

Returns (VALUES BYTE-OR-NIL NEXT-I)."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum i n))
  (let ((h1 (and (< i n) (hex-digit-char-p (code-char (aref octets i))))))
    (unless h1
      (return-from %read-hex-byte (values nil i)))
    (incf i)
    (let ((h2 (and (< i n) (hex-digit-char-p (code-char (aref octets i))))))
      (if h2
          (values (+ (* h1 16) h2) (1+ i))
          (values h1 i)))))

(defun %read-octal-byte (lead-ch octets i n)
  "Parse an echo -e octal escape starting at LEAD-CH; return (VALUES BYTE
NEXT-I)."
  (declare (type character lead-ch)
           (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum i n))
  (let ((v (- (char-code lead-ch) #.(char-code #\0)))
        (more 2))
    (declare (type (unsigned-byte 12) v)
             (type (integer 0 2) more))
    (when (char= lead-ch #\0)
      (let ((d (and (< i n) (octal-digit-char-p (code-char (aref octets i))))))
        (if d
            (setf v d i (1+ i))
            (setf more 0))))
    (loop repeat more
          while (< i n)
          for d = (octal-digit-char-p (code-char (aref octets i)))
          while d
          do (setf v (+ (* v 8) d))
             (incf i))
    (values (ldb (byte 8 0) v) i)))

(defun %append-octets (out octets start end)
  "Append OCTETS[START..END) to the adjustable byte vector OUT."
  (declare (type (and (vector (unsigned-byte 8)) (not simple-array)) out)
           (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start end))
  ;; Resizable storage vector access.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((count (- end start)))
    (when (plusp count)
      (let* ((old (length out))
             (new (+ old count))
             (cap (array-total-size out)))
        (when (> new cap)
          (adjust-array out (max (* 2 cap) new)))
        (setf (fill-pointer out) new)
        (sb-kernel:with-array-data ((data out) (base) (limit))
          (declare (ignore limit))
          (replace (the (simple-array (unsigned-byte 8) (*)) data)
                   octets :start1 (+ base old) :start2 start :end2 end))))))

(defun %emit-escape (octets i n out)
  "Interpret one escape sequence at OCTETS[I..N) into OUT.
Returns (VALUES NEXT-I STOP-P)."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum i n)
           (type (and (vector (unsigned-byte 8)) (not simple-array)) out))
  (let* ((eb (aref octets i))
         (ch (code-char eb)))
    (incf i)
    (case ch
      (#\c (return-from %emit-escape (values i t)))
      (#\x
       (multiple-value-bind (val next) (%read-hex-byte octets i n)
         (when val
           (vector-push-extend val out)
           (return-from %emit-escape (values next nil)))))
      ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7)
       (multiple-value-bind (val next) (%read-octal-byte ch octets i n)
         (vector-push-extend val out)
         (return-from %emit-escape (values next nil))))
      (t
       (let ((sb (and (char/= ch #\") (c-escape-byte ch))))
         (when sb
           (vector-push-extend sb out)
           (return-from %emit-escape (values i nil))))))
    (vector-push-extend #.(char-code #\\) out)
    (vector-push-extend eb out)
    (values i nil)))

(defun interpret-escapes (octets out)
  "Copy OCTETS to the adjustable byte vector OUT, interpreting escapes.
Returns T if a \\c was met, which ends all output."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type (and (vector (unsigned-byte 8)) (not simple-array)) out))
  ;; Specialized sequence scan.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((i 0)
        (n (length octets)))
    (declare (type fixnum i n))
    (loop while (< i n)
          for slash = (position #.(char-code #\\) octets :start i)
          do (if slash
                 (progn
                   (%append-octets out octets i slash)
                   (setf i (1+ slash))
                   (if (< i n)
                       (multiple-value-bind (next stop-p)
                           (%emit-escape octets i n out)
                         (when stop-p (return-from interpret-escapes t))
                         (setf i next))
                       (vector-push-extend #.(char-code #\\) out)))
                 (progn
                   (%append-octets out octets i n)
                   (return))))
    nil))

;;; api.cl ends here

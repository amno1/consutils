;;; streams.cl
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

;;; Moving text and bytes between Lisp streams and the file descriptors the
;;; program subsystems work with.

;;; Code:

(in-package #:shellutils)

(declaim (optimize (speed 3) (safety 1)))


;;; Text and bytes

(defun %text-format (&rest strings)
  "Return the external format that can hold every one of STRINGS."
  ;; Public Lisp API: the strings are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (every (lambda (s) (every (lambda (c) (< (char-code c) 256)) s))
             strings)
      (conslib.common:name-external-format)
      :utf-8))

(defun %encode (string format)
  "Return the bytes of STRING in the external format FORMAT."
  ;; Public Lisp API: the string is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:string-to-octets string :external-format format))

(defun %decode (octets format)
  "Return OCTETS as a string in FORMAT, or in Latin-1 if they are not valid."
  ;; Public Lisp API: the vector is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case (sb-ext:octets-to-string octets :external-format format)
    (sb-int:character-decoding-error ()
      (sb-ext:octets-to-string octets :external-format :latin-1))))

(defun %quoted-text (string formatter)
  "Return STRING as quoted by FORMATTER, a function of its bytes which gives
back a string of bytes."
  ;; Public Lisp API: the string is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((format (%text-format string)))
    (%decode (conslib.common:string-bytes
              (funcall formatter (%encode string format)))
             format)))

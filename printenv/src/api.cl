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

;;; The quoting styles of gnulib's quotearg (the ones printenv accepts),
;;; and the environment lookup rules of printenv.c.  Strings are octet
;;; vectors; non-ASCII bytes are printable only in a UTF-8 locale, where
;;; a valid multibyte character is kept as it is.

;;; Code:

(in-package :printenv.api)

(declaim (optimize (speed 3) (safety 1)))


;;; The environment

(defun format-entry (octets quote-style)
  "print_envvar: OCTETS (NAME=value) for the listing of everything, as a byte
   string.  With a quoting style the name and the value are quoted separately
   (an empty value stays empty)."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (if (null quote-style)
      (byte-string octets)
      (flet ((quoted (start end)
               (quote-string octets quote-style start end :escape-space nil)))
        (let ((eq (position 61 octets))
              (len (length octets)))
          (if eq
              (concatenate 'string
                           (quoted 0 eq) "="
                           (if (< (1+ eq) len) (quoted (1+ eq) len) ""))
              (quoted 0 len))))))

(defun lookup-variable (name environment)
  "The values of every entry of ENVIRONMENT (a list of \"NAME=value\"
   strings) whose name is NAME, in order.  A NAME that contains `=' matches
   nothing."
  (with-cstrings (name)
    (unless (find #\= name)
      (let ((prefix-length (length name)))
        (loop for entry0 in environment
              for entry = (cstr entry0)
              when (and (> (length entry) prefix-length)
                        (char= (char entry prefix-length) #\=)
                        (string= name entry :end2 prefix-length))
                collect (subseq entry (1+ prefix-length)))))))

;;; api.cl ends here

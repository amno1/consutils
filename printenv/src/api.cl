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

(defconstant +exit-trouble+ 2)

(defun lookup-variable (name environment)
  "The values of every entry of ENVIRONMENT (a list of \"NAME=value\"
strings) whose name is NAME, in order.  A NAME that contains `=' matches
nothing."
  ;; The entries are strings of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless (find #\= name)
    (let ((end (length name)))
      (loop for entry of-type string in environment
            when (and (> (length entry) end)
                      (char= (char entry end) #\=)
                      (string= name entry :end2 end))
              collect (subseq entry (1+ end))))))

;;; api.cl ends here

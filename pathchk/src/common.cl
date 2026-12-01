;;; common.cl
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

;;; Foreign bindings (pathconf, setlocale, mbrlen, write), POSIX constants,
;;; diagnostics, and quote/quotef/quoteaf for pathchk.

;;; Code:

(in-package :pathchk.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-failure+ 1)

(defconstant +posix-path-max+ 256)
(defconstant +posix-name-max+ 14)
(defconstant +pc-name-max+ 3)
(defconstant +pc-path-max+ 4)
(defconstant +lc-all+ 6)

(defvar *invocation-name* "pathchk"
  "argv[0] as typed, which getopt-style diagnostics and usage use.")

(declaim (inline %pathconf))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("pathconf" %pathconf) sb-alien:long
    (path sb-alien:c-string)
    (name sb-alien:int)))

(declaim (inline %mbrlen))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("mbrlen" %mbrlen) sb-alien:unsigned-long
    (s sb-sys:system-area-pointer)
    (n sb-alien:unsigned-long)
    (ps sb-sys:system-area-pointer)))

;;; common.cl ends here

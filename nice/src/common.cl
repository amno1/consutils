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

;;; Foreign bindings (nice, execvp, write, __errno_location), exit statuses,
;;; diagnostics, and quoting helpers for nice.

;;; Code:

(in-package :nice.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-canceled+ 125)
(defconstant +exit-cannot-invoke+ 126)
(defconstant +exit-enoent+ 127)

(defconstant +nzero+ 20)
(defconstant +min-adjustment+ (- 1 (* 2 +nzero+)))
(defconstant +max-adjustment+ (1- (* 2 +nzero+)))

(defvar *invocation-name* "nice"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(defconstant +prio-process+ 0)

(declaim (inline %getpriority))
(sb-alien:define-alien-routine ("getpriority" %getpriority) sb-alien:int
  (which sb-alien:int)
  (who sb-alien:unsigned-int))

(declaim (inline %setpriority))
(sb-alien:define-alien-routine ("setpriority" %setpriority) sb-alien:int
  (which sb-alien:int)
  (who sb-alien:unsigned-int)
  (prio sb-alien:int))

;;; common.cl ends here

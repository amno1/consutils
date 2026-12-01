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

;;; Foreign bindings (dlopen/dlsym, execv, execvp, free), exit statuses,
;;; diagnostics, and quoting helpers for runcon.

;;; Code:

(in-package :runcon.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-canceled+ 125)
(defconstant +exit-cannot-invoke+ 126)
(defconstant +exit-enoent+ 127)
(defconstant +enotsup+ 95)
(defconstant +rtld-lazy+ 1)

(defvar *invocation-name* "runcon"
  "argv[0] as typed, which getopt-style diagnostics and usage use.")

(declaim (inline %execv))
(sb-alien:define-alien-routine ("execv" %execv) sb-alien:int
  (path sb-alien:c-string)
  (argv sb-sys:system-area-pointer))

;;; common.cl ends here

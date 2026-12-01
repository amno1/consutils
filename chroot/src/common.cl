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

;;; Foreign bindings (setgroups, getgrouplist, canonicalize_file_name, execvp),
;;; exit codes, diagnostics, and quoting helpers for chroot.

;;; Code:

(in-package :chroot.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-canceled+ 125)
(defconstant +exit-cannot-invoke+ 126)
(defconstant +exit-enoent+ 127)

(defvar *invocation-name* "chroot"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(declaim (inline %canonicalize-file-name))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine
      ("canonicalize_file_name" %canonicalize-file-name)
      sb-sys:system-area-pointer
    (path sb-alien:c-string)))

(declaim (inline %setgroups))
(sb-alien:define-alien-routine ("setgroups" %setgroups) sb-alien:int
  (size sb-alien:unsigned-long)
  (list sb-sys:system-area-pointer))

;;; common.cl ends here

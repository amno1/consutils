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

;;; Foreign bindings, exit statuses, diagnostics, and quoting helpers for
;;; stdbuf.

;;; Code:

(in-package :stdbuf.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-canceled+ 125)
(defconstant +exit-cannot-invoke+ 126)
(defconstant +exit-enoent+ 127)

(defparameter *lib-name* "libstdbuf.so")
(defparameter *fallback-lib-dirs*
  '("/usr/lib/coreutils" "/usr/libexec/coreutils"))

(defvar *invocation-name* "stdbuf"
  "argv[0] as invoked: prefix for getopt diagnostics, usage, and --help.")

;;; common.cl ends here

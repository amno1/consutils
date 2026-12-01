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

;;; Foreign bindings (environ, execvp, sigaction, sigprocmask, sigset ops,
;;; isatty, write), exit statuses, diagnostics, and quoting helpers for env.

;;; Code:

(in-package :env.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-canceled+ 125)
(defconstant +exit-cannot-invoke+ 126)
(defconstant +exit-enoent+ 127)

(defconstant +signum-bound+ 64)
(defconstant +sizeof-sigset+ 128)
(defconstant +sizeof-sigaction+ 152)
(defconstant +sig-setmask+ 2)
(defconstant +sig-dfl+ 0)
(defconstant +sig-ign+ 1)

(defvar *invocation-name* "env"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(defvar *dev-debug* nil
  "When T, print verbose diagnostic trace lines (without program prefix).")

(sb-alien:define-alien-variable ("environ" %environ) sb-sys:system-area-pointer)

(defun vmsg (control &rest args)
  "Print debug trace message to stderr when *DEV-DEBUG* is true."
  (when *dev-debug*
    (let ((err *error-output*))
      (apply #'format err control args)
      (finish-output err))))

;;; common.cl ends here

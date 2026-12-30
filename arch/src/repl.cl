;;; repl.cl -- arch as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:arch.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun arch:arch (&key stream)
  "Report machine hardware architecture name (equivalent to `uname -m').
If STREAM is non-nil, write the result followed by a newline to STREAM."
  (multiple-value-bind (machine err) (arch.api:machine-architecture)
    (when err
      (error "arch: uname failed (~a)" (conslib.common:strerror err)))
    (conslib.lisp:emit-text machine stream t)))

(defun arch:arch-string (&rest options)
  "Return what ARCH writes, as a string.

OPTIONS are the keyword arguments of ARCH other than STREAM."
  (with-output-to-string (out)
    (apply #'arch:arch :stream out options)))

;;; repl.cl ends here

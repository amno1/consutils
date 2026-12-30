;;; repl.cl -- pathchk as Lisp functions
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

(in-package #:pathchk.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun pathchk:pathchk (names &key portability extra-portability)
  "Validate filename(s) NAMES for validity and optional POSIX (-p) and
leading-hyphen/empty (-P) portability. Returns (VALUES OK-P INVALID-NAMES)."
  (let ((conslib.common:*program-name* "pathchk")
        (bad nil))
    (dolist (name (conslib.lisp:ensure-list names))
      (unless
          (pathchk.api:validate-file-name name portability extra-portability)
        (push name bad)))
    (setf bad (nreverse bad))
    (values (null bad) bad)))

;;; repl.cl ends here

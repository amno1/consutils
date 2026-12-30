;;; repl.cl -- nproc as Lisp functions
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

(in-package #:nproc.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun nproc:nproc (&key all (ignore 0) (environment #'sb-ext:posix-getenv)
                         stream)
  "Return the number of installed (when ALL) or available processing units,
minus IGNORE (clamped to at least 1)."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((count (nproc.api:num-processors (if all :all :current)
                                         :environment environment)))
    (setf count (max 1 (- count ignore)))
    (when stream
      (format stream "~d~%" count))
    count))

(defun nproc:nproc-string (&rest options)
  "Return what NPROC writes, as a string.

OPTIONS are the keyword arguments of NPROC other than STREAM."
  (with-output-to-string (out)
    (apply #'nproc:nproc :stream out options)))

;;; repl.cl ends here

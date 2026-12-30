;;; repl.cl -- whoami as Lisp functions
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

(in-package #:whoami.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun whoami:whoami (&key stream)
  "Return the effective username of the current user, writing to STREAM if
non-nil."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (name errno uid) (whoami.api:current-user-name)
    (unless name
      (error "whoami: cannot find name for user ID ~d~@[: ~a~]"
             uid (and (plusp errno) (conslib.common:strerror errno))))
    (conslib.lisp:emit-text name stream t)))

(defun whoami:whoami-string (&rest options)
  "Return what WHOAMI writes, as a string.

OPTIONS are the keyword arguments of WHOAMI other than STREAM."
  (with-output-to-string (out)
    (apply #'whoami:whoami :stream out options)))

;;; repl.cl ends here

;;; repl.cl -- logname as Lisp functions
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

(in-package #:logname.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun logname:logname (&key stream)
  "Return the current user's login name (via getlogin())."
  (let ((name (logname.api:login-name)))
    (unless name
      (error "logname: no login name"))
    (conslib.lisp:emit-text name stream t)))

(defun logname:logname-string (&rest options)
  "Return what LOGNAME writes, as a string.

OPTIONS are the keyword arguments of LOGNAME other than STREAM."
  (with-output-to-string (out)
    (apply #'logname:logname :stream out options)))

;;; repl.cl ends here

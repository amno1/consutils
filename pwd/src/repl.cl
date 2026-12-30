;;; repl.cl -- pwd as Lisp functions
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

(in-package #:pwd.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun pwd:pwd (&key logical physical stream)
  "Return the current working directory string. If LOGICAL is true (and
PHYSICAL is false), respects a valid $PWD."
  (let* ((use-logical (and logical (not physical)))
         (path (pwd.api:current-directory :logical use-logical)))
    (conslib.lisp:emit-text path stream t)))

(defun pwd:pwd-string (&rest options)
  "Return what PWD writes, as a string.

OPTIONS are the keyword arguments of PWD other than STREAM."
  (with-output-to-string (out)
    (apply #'pwd:pwd :stream out options)))

;;; repl.cl ends here

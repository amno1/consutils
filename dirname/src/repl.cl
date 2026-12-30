;;; repl.cl -- dirname as Lisp functions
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

(in-package #:dirname.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun dirname:dirname (names &key zero quote stream)
  "Strip the last non-slash component and trailing slashes from NAMES.
Returns a string when NAMES is a string or pathname, or a list of strings when
NAMES is a list. If STREAM is non-nil, writes formatted output to STREAM."
  (if (or (stringp names) (pathnamep names))
      (let ((name (if (pathnamep names) (namestring names) names)))
        (if stream
            (dirname.api:output-dirname name :zero zero :quote quote
                                        :stream stream)
            (dirname.api:dirname name)))
      (let* ((list (mapcar (lambda (n) (if (pathnamep n) (namestring n) n))
                           names))
             (results (mapcar #'dirname.api:dirname list)))
        (when stream
          (dirname.api:dirname-batch list :zero zero :quote quote
                                     :stream stream))
        results)))

(defun dirname:dirname-string (names &rest options)
  "Return what DIRNAME writes for NAMES, as a string.

OPTIONS are the keyword arguments of DIRNAME other than STREAM."
  (with-output-to-string (out)
    (apply #'dirname:dirname names :stream out options)))

;;; repl.cl ends here

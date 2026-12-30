;;; repl.cl -- uname as Lisp functions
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

(in-package #:uname.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun uname:uname (&key all kernel-name nodename kernel-release kernel-version
                         machine processor hardware-platform operating-system
                         labeled stream)
  "Return system identification string according to selected fields (default
:KERNEL-NAME T when no fields are given). Second return value is the alist of
(FIELD . VALUE) pairs. Writes to STREAM when non-nil."
  (let* ((fields nil))
    (when kernel-name (push :sysname fields))
    (when nodename (push :nodename fields))
    (when kernel-release (push :release fields))
    (when kernel-version (push :version fields))
    (when machine (push :machine fields))
    (when processor (push :processor fields))
    (when hardware-platform (push :hardware-platform fields))
    (when operating-system (push :operating-system fields))
    (when all
      (setf fields uname.api:+all-fields+))
    (when (null fields)
      (setf fields '(:sysname)))
    (let* ((pairs (uname.api:uname-fields (if all fields (nreverse fields))
                                          :all-p all))
           (text (format nil "~{~a~^ ~}" (mapcar #'cdr pairs))))
      (when stream
        (uname.api:write-uname pairs :labeled labeled :stream stream))
      (values text pairs))))

(defun uname:uname-string (&rest options)
  "Return what UNAME writes, as a string.

OPTIONS are the keyword arguments of UNAME other than STREAM."
  (with-output-to-string (out)
    (apply #'uname:uname :stream out options)))

;;; repl.cl ends here

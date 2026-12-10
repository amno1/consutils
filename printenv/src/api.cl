;;; api.cl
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

;;; Environment lookup rules and exit status constants for printenv.

;;; Code:

(in-package :printenv.api)


;;; The environment

(defconstant +exit-trouble+ 2)

(defun lookup-variable (name environment)
  "The values of every entry of ENVIRONMENT (a list of \"NAME=value\"
strings) whose name is NAME, in order.  A NAME that contains `=' matches
nothing."
  (unless (find #\= name)
    (let ((end (length name)))
      (loop for entry in environment
            when (and (> (length entry) end)
                      (char= (char entry end) #\=)
                      (string= name entry :end2 end))
              collect (subseq entry (1+ end))))))

;;; api.cl ends here

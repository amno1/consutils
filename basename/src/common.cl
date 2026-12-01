;;; common.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; POSIX path predicates and shell-quoting helpers shared across the
;;; basename implementation.

;;; Code:

(in-package :basename.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Path predicates

(declaim (inline absolute-pathname-p))
(defun absolute-pathname-p (path)
  "Return T if PATH is an absolute pathname (starts with /)."
  (with-cstrings (path)
    (and (> (length path) 0)
         (path-separator-p (char path 0)))))

(declaim (inline relative-pathname-p))
(defun relative-pathname-p (path)
  "Return T if PATH is a relative pathname."
  (not (absolute-pathname-p path)))

;;; common.cl ends here

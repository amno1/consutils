;;; repl.cl -- link as Lisp functions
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

(in-package #:link.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun link:link (file1 file2)
  "Create a hard link FILE2 pointing to FILE1. Returns T."
  (let ((errno (link.api:link-file file1 file2)))
    (when errno
      (error "link: cannot create link ~a to ~a: ~a"
             file2 file1 (conslib.common:strerror errno))))
  t)

;;; repl.cl ends here

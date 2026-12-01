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

;;; System call wrapper for link(2).

;;; Code:

(in-package :link.api)

(declaim (optimize (speed 3) (safety 1)))

(defun link-file (file1 file2)
  "Call link(2) to create hard link FILE2 pointing to FILE1.
   Returns NIL on success, or ERRNO on failure."
  (handler-case
      (progn
        (sb-posix:link file1 file2)
        nil)
    (sb-posix:syscall-error (e)
      (sb-posix:syscall-errno e))))

;;; api.cl ends here

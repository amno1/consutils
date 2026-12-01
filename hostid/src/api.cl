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

;;; Host identifier lookup via gethostid(3) and 32-bit lowercase hex formatting.

;;; Code:

(in-package :hostid.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (ftype (function () (values (unsigned-byte 32))) host-id)
         (ftype (function ((signed-byte 64)) (values simple-string))
                format-host-id))

(defun host-id ()
  "Return the 32-bit unsigned host identifier from gethostid(3)."
  (logand (%gethostid) #xffffffff))

(defun format-host-id (id)
  "Format ID as an 8-digit lowercase hexadecimal string."
  (string-downcase (format nil "~8,'0x" (logand id #xffffffff))))

;;; api.cl ends here

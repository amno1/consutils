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

(declaim (ftype (function () (values (unsigned-byte 32) &optional)) host-id)
         (ftype (function ((unsigned-byte 32))
                          (values simple-string &optional))
                format-host-id)
         (ftype (function ((unsigned-byte 32))
                          (values (simple-array (unsigned-byte 8) (9))
                                  &optional))
                host-id-line))

(defun host-id ()
  "Return the 32-bit unsigned host identifier from gethostid(3)."
  ;; The identifier may be sign extended.
  (logand (%gethostid) #xffffffff))

(defun format-host-id (id)
  "Format ID as an 8-digit lowercase hexadecimal string."
  (format nil "~(~8,'0x~)" id))

(defun host-id-line (id)
  "Return the bytes of the line hostid prints for ID."
  (let ((line (make-array 9 :element-type '(unsigned-byte 8))))
    (dotimes (i 8)
      (setf (aref line i)
            (char-code (schar "0123456789abcdef"
                              (ldb (byte 4 (* 4 (- 7 i))) id)))))
    (setf (aref line 8) 10)
    line))

;;; api.cl ends here

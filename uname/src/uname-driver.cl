;;; uname-driver.cl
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

;;; Output formatting. Two layouts:
;;;   unlabeled — space-separated values on one line, terminated by \n
;;;   labeled   — one "Label: value\n" per field

;;; Code:

(in-package :uname.api)

(declaim (optimize (speed 3) (safety 1)))

(defun output-uname (fields &key labeled all-p (stream *standard-output*))
  "Write uname output for FIELDS to STREAM. Return the list of emitted
   (KEYWORD . VALUE) pairs."
  (let ((pairs (uname-fields fields :all-p all-p)))
    (cond
      (labeled
       (dolist (pair pairs)
         (format stream "~a: ~a~%" (field-label (car pair)) (cdr pair))))
      (t
       (loop for (pair . rest) on pairs
             do (write-string (cdr pair) stream)
                (when rest (write-char #\Space stream)))
       (terpri stream)))
    pairs))

;;; uname-driver.cl ends here

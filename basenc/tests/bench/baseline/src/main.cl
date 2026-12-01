;;; main.cl
;;; Copyright (C) 2026  Arthur Miller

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

;;; Entry points.

;;; Code:

(in-package :basenc)

(defun program-basename (path)
  (let* ((n (length path))
         (end (1- n)))
    (loop while (and (>= end 0) (char= (char path end) #\/))
          do (decf end))
    (if (< end 0)
        path
        (let ((start end))
          (loop while (and (>= start 0) (char/= (char path start) #\/))
                do (decf start))
          (subseq path (1+ start) (1+ end))))))

(defun %main (mode)
  (let* ((argv0 (first sb-ext:*posix-argv*))
         (default-name (ecase mode
                         (:base64 "base64")
                         (:base32 "base32")
                         (:basenc "basenc"))))
    (setf *program-name*
          (if (and argv0 (plusp (length argv0)))
              (program-basename argv0)
              default-name)))
  (handler-case
      (let* ((config (parse-cli-args (rest sb-ext:*posix-argv*) mode))
             (status (run config)))
        (finish-output)
        (sb-ext:exit :code status :abort t))
    (error (e)
      (format *error-output* "~a: ~a~%" *program-name* e)
      (ignore-errors (finish-output *error-output*))
      (sb-ext:exit :code 1 :abort t))))

(defun main-base64 () (%main :base64))
(defun main-base32 () (%main :base32))
(defun main-basenc () (%main :basenc))

;;; main.cl ends here

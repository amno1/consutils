;;; driver.cl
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

;;; RUN returns the exit status.

;;; Code:

(in-package :nproc)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config &key (out-fd 1))
  "Print the number of processing units; returns the exit status."
  ;; The count is any unsigned long, so it is boxed for FORMAT.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((n (num-processors (nproc-config-mode config)))
         (ignore (nproc-config-ignore config))
         (n (if (< ignore n) (- n ignore) 1))
         (e (write-all out-fd (format nil "~d~%" n))))
    (cond (e (diag "write error: ~a" (strerror e)) 1)
          (t 0))))

;;; driver.cl ends here

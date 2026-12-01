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

(in-package :logname)

(declaim (optimize (speed 3) (safety 1)))

(defun run (&key (out-fd 1))
  "Print the login name; returns 0, or 1 if there is none."
  ;; The name is a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((name (login-name)))
    (cond
      ((null name) (diag "no login name") 1)
      (t (setf (fill-pointer *out*) 0)
         (out-octets (system-octets name))
         (out-byte 10)
         (let ((e (flush-output-buffer out-fd)))
           (cond (e (diag-errno e "write error") 1)
                 (t 0)))))))

;;; driver.cl ends here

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

(in-package #:logname.driver)

(defun run (&key (out-fd 1))
  "Print the login name; returns 0, or +EXIT-FAILURE+ if there is none."
  (let ((name (login-name)))
    (cond
      ((null name) (diag "no login name") +exit-failure+)
      (t (let ((*out* (make-array 64 :element-type '(unsigned-byte 8)
                                     :fill-pointer 0 :adjustable t)))
           (out-octets (system-octets name))
           (out-byte #.(char-code #\Newline))
           (let ((e (flush-output-buffer out-fd)))
             (cond (e (diag-errno e "write error") +exit-failure+)
                   (t 0))))))))

;;; driver.cl ends here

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

;;; RUN does not exit the process; it returns the exit status.

;;; Code:

(in-package #:tty.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config &key (fd 0) (out-fd 1))
  "Do what tty does for CONFIG on descriptor FD, writing to OUT-FD.
   Returns the exit status."
  (multiple-value-bind (status text err)
      (tty-status :silent (tty-config-silent config) :fd fd)
    (declare (type fixnum status)
             (type (or null (signed-byte 32)) err))
    (cond
      ((= status +exit-ttyname-failure+)
       (diag-errno err "ttyname error")
       status)
      (text
       ;; The name is written in the bytes the system gave.
       (let ((e (write-all out-fd (system-octets
                                   (concatenate 'string (the string text)
                                                (string #\Newline))))))
         (if e
             (progn (diag-errno e "write error")
                    +exit-write-error+)
             status)))
      (t status))))

;;; driver.cl ends here

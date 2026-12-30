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

;;; Execution driver for pwd.

;;; Code:

(in-package #:pwd.driver)

(defun run (config)
  "Print the current working directory according to CONFIG; return the exit
status."
  (when (pwd-config-extra-args config)
    (diag "ignoring non-option arguments"))
  (handler-case
      (write-names
       (format nil "~a~%" (current-directory
                           :logical (pwd-config-logical config))))
    (error (e)
      (diag "~a" e)
      +exit-failure+)))

;;; driver.cl ends here

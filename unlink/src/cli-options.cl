;;; cli-options.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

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

;;; Command-line option parsing and help/version text for unlink.

;;; Code:

(in-package :unlink)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (unlink-config (:copier nil))
  (file nil :type (or null string)))


;;; Help / version

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a FILE~%" *program-name*)
  (format stream "  or:  ~a OPTION~%" *program-name*)
  (format stream "Call the unlink function to remove the specified FILE.~%~%~
                    --help             display this help and exit~%~
                    --version          output version information and exit
~%~?" *help-header* '("unlink")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "unlink (CL consutils) ~a~%~a
Original coreutils version written by Michael Stone.
" *version* *copyright-header*))

(defun print-help-and-quit (format-string &rest args)
  (apply #'usage-fail *program-name* *program-name* 1 format-string args))


;;; Option parser

(defun parse-cli-args (argv)
  "Parse command-line arguments ARGV (excluding argv[0]).
Returns a populated UNLINK-CONFIG.  Exits on error."
  (multiple-value-bind (operands terminal)
      (parse-standard-args argv #'print-help-and-quit)
    (when terminal
      (if (eq terminal :help) (print-help) (print-version))
      (sb-ext:exit :code 0 :abort t))
    (unless operands
      (print-help-and-quit "missing operand"))
    (when (rest operands)
      (print-help-and-quit "extra operand '~a'" (second operands)))
    (make-unlink-config :file (first operands))))

;;; cli-options.cl ends here

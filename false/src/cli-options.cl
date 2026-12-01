;;; cli-options.cl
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

;;; Help, version, and argument parsing for false.

;;; Code:

(in-package :false)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (false-config (:copier nil))
  (action :exit :type (member :exit :help :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [ignored command line arguments]
  or:  ~a OPTION
Exit with a status code indicating failure.

      --help
         display this help and exit
      --version
         output version information and exit

Your shell may have its own version of false, which usually supersedes
the version described here.  Please refer to your shell's documentation
for details about the options it supports.
~%~?" *invocation-name* *invocation-name* *help-header* '("false")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "false (CL consutils) ~a~%~a
Original coreutils version written by Jim Meyering.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a FALSE-CONFIG."
  (make-false-config :action (classify-args args)))

;;; cli-options.cl ends here

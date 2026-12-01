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

;;; Option parsing for factor: -h/--exponents, ---debug, --help, --version,
;;; `--' termination, and POSIXLY_CORRECT permutation control.

;;; Code:

(in-package :factor)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (factor-config (:copier nil))
  (action :factor :type (member :factor :help :version))
  (exponents-p nil :type boolean)
  (debug-p nil :type boolean)
  (operands nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("exponents" :exponents)
    ("-debug" :debug)
    ("help" :help)
    ("version" :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION] [NUMBER]...
Print the prime factors of each specified integer NUMBER.  If none
are specified on the command line, read them from standard input.

  -h, --exponents
         print repeated factors in form p^e unless e is 1
      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("factor")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "factor (CL consutils) ~a~%~a
Original coreutils version written by Paul Rubin, Torbjorn Granlund, and
Niels Moller.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a FACTOR-CONFIG.

Exits 1 on invalid option."
  (let ((config (make-factor-config)))
    (setf (factor-config-operands config)
          (with-cli-args (args :long *long-options*
                               :short "h"
                               :prefix *invocation-name*
                               :exit-code +exit-failure+)
            ((#\h :exponents) (setf (factor-config-exponents-p config) t))
            (:debug (setf (factor-config-debug-p config) t))
            (:help (setf (factor-config-action config) :help)
                   (return-from parse-cli-args config))
            (:version (setf (factor-config-action config) :version)
                      (return-from parse-cli-args config))))
    config))
;;; cli-options.cl ends here

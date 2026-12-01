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

;;; Option parsing for sleep: parse_gnu_standard_options_only (--help,
;;; --version), `--', POSIXLY_CORRECT permutation control, and missing-operand
;;; check.

;;; Code:

(in-package :sleep)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (sleep-config (:copier nil))
  (action :sleep :type (member :sleep :help :version))
  (operands nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("help" :help)
    ("version" :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a NUMBER[SUFFIX]...
  or:  ~a OPTION
Pause for NUMBER seconds, where NUMBER is an integer or floating-point.
SUFFIX may be 's','m','h', or 'd', for seconds, minutes, hours, days.
With multiple arguments, pause for the sum of their values.

      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *invocation-name* *help-header* '("sleep")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "sleep (CL consutils) ~a~%~a
Original coreutils version written by Jim Meyering and Paul Eggert.
" *version* *copyright-header*))

(defun operand-failure (control &rest args)
  (apply #'diag control args)
  (format *error-output* "Try '~a --help' for more information.~%"
          *invocation-name*)
  (finish-output *error-output*)
  (sb-ext:exit :code +exit-failure+ :abort t))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a SLEEP-CONFIG. Exits 1 on invalid usage."
  (let ((config (make-sleep-config)))
    (setf (sleep-config-operands config)
          (with-cli-args (args :long *long-options*
                               :prefix *invocation-name*
                               :exit-code +exit-failure+)
            (:help (setf (sleep-config-action config) :help)
                   (return-from parse-cli-args config))
            (:version (setf (sleep-config-action config) :version)
                      (return-from parse-cli-args config))))
    (when (null (sleep-config-operands config))
      (operand-failure "missing operand"))
    config))

;;; cli-options.cl ends here

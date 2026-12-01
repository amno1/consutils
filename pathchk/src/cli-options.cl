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

;;; Option parsing for pathchk: -p, -P, --portability, --help, --version,
;;; `--' termination, and stopping at first operand (`+pP').

;;; Code:

(in-package :pathchk)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (pathchk-config (:copier nil))
  (action :check :type (member :check :help :version))
  (basic-portability-p nil :type boolean)
  (extra-portability-p nil :type boolean)
  (names nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("portability" :portability)
    ("help" :help)
    ("version" :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... NAME...
Diagnose invalid or non-portable file names.

  -p     check for most POSIX systems
  -P     check for empty names and leading \"-\"
      --portability
         check for all POSIX systems (equivalent to -p -P)
      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("pathchk")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "pathchk (CL consutils) ~a~%~a
Original coreutils version written by Paul Eggert, David MacKenzie, and
Jim Meyering.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a PATHCHK-CONFIG. Exits 1 on error."
  (let* ((config (make-pathchk-config))
         (names (with-cli-args (args :long *long-options*
                                     :short "+pP"
                                     :prefix *invocation-name*
                                     :exit-code +exit-failure+)
                  (#\p (setf (pathchk-config-basic-portability-p config) t))
                  (#\P (setf (pathchk-config-extra-portability-p config) t))
                  (:portability
                   (setf (pathchk-config-basic-portability-p config) t
                         (pathchk-config-extra-portability-p config) t))
                  (:help
                   (setf (pathchk-config-action config) :help)
                   (return-from parse-cli-args config))
                  (:version
                   (setf (pathchk-config-action config) :version)
                   (return-from parse-cli-args config)))))
    (when (null names)
      (diag "missing operand")
      (write-string-fd 2 (format nil "Try '~a --help' for more information.~%"
                                 *invocation-name*))
      (sb-ext:exit :code +exit-failure+ :abort t))
    (setf (pathchk-config-names config) names)
    config))
;;; cli-options.cl ends here

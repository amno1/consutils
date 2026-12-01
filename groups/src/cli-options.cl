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

;;; getopt_long with the empty optstring "": only --help and --version are
;;; accepted (with unique-prefix abbreviation), `--' ends options, arguments
;;; permute unless POSIXLY_CORRECT.  Usage errors exit 1.

;;; Code:

(in-package :groups)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (groups-config (:copier nil))
  (operands nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("help" :help)
    ("version" :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [USERNAME]...
Print group memberships for each USERNAME or, if no USERNAME is specified, for
the current process (which may differ if the groups database has changed).
      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("groups")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "groups (CL consutils) ~a~%~a
Original coreutils version written by David MacKenzie and James Youngman.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (the command line without the program name).  Acts on --help
   and --version; exits with status 1 on usage errors."
  (let ((config (make-groups-config)))
    (setf (groups-config-operands config)
          (with-cli-args (args :long *long-options* :prefix *invocation-name*)
            (:help (print-help) (finish-output) (sb-ext:exit :code 0 :abort t))
            (:version (print-version) (finish-output)
                      (sb-ext:exit :code 0 :abort t))))
    config))

;;; cli-options.cl ends here

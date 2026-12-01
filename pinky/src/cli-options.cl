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

;;; Option parsing for pinky: -l/-s/-b/-h/-p/-f/-w/-i/-q, --lookup,
;;; --help, --version, `--' termination, and POSIXLY_CORRECT permutation.

;;; Code:

(in-package :pinky)

(declaim (optimize (speed 3) (safety 1)))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("lookup" :lookup)
    ("help" :help)
    ("version" :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [USER]...

  -l     produce long format output for the specified USERs
  -b     omit the user's home directory and shell in long format
  -h     omit the user's project file in long format
  -p     omit the user's plan file in long format
  -s     do short format output, this is the default
  -f     omit the line of column headings in short format
  -w     omit the user's full name in short format
  -i     omit the user's full name and remote host in short format
  -q     omit the user's full name, remote host and idle time in short format
      --lookup
         attempt to canonicalize hostnames via DNS
      --help
         display this help and exit
      --version
         output version information and exit

A lightweight 'finger' program;  print user information.
The utmp file will be ~a.
~%~?" *invocation-name* +utmp-file+ *help-header* '("pinky")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "pinky (CL consutils) ~a~%~a
Original coreutils version written by Joseph Arceneaux, David MacKenzie, and
Kaveh Ghazi.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a PINKY-CONFIG. Exits 1 on invalid usage."
  (let ((config (make-pinky-config)))
    (setf (pinky-config-users config)
          (with-cli-args (args :long *long-options*
                               :short "lbfwiqhps"
                               :prefix *invocation-name*
                               :exit-code +exit-failure+)
            (#\s (setf (pinky-config-short-format-p config) t))
            (#\l (setf (pinky-config-short-format-p config) nil))
            (#\f (setf (pinky-config-include-heading-p config) nil))
            (#\w (setf (pinky-config-include-fullname-p config) nil))
            (#\i (setf (pinky-config-include-fullname-p config) nil
                       (pinky-config-include-where-p config) nil))
            (#\q (setf (pinky-config-include-fullname-p config) nil
                       (pinky-config-include-where-p config) nil
                       (pinky-config-include-idle-p config) nil))
            (#\h (setf (pinky-config-include-project-p config) nil))
            (#\p (setf (pinky-config-include-plan-p config) nil))
            (#\b (setf (pinky-config-include-home-shell-p config) nil))
            (:lookup (setf (pinky-config-do-lookup-p config) t))
            (:help (setf (pinky-config-action config) :help)
                   (return-from parse-cli-args config))
            (:version (setf (pinky-config-action config) :version)
                      (return-from parse-cli-args config))))
    (when (and (not (pinky-config-short-format-p config))
               (null (pinky-config-users config)))
      (usage-fail *program-name* *invocation-name* +exit-failure+
                  "no username specified; at least one must be specified when ~
                   using -l"))
    config))
;;; cli-options.cl ends here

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

;;; Option parsing for nohup: parse_gnu_standard_options_only (--help,
;;; --version), `--', stopping at first COMMAND operand, and POSIXLY_CORRECT 127
;;; vs 125 exit code.

;;; Code:

(in-package :nohup)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (nohup-config (:copier nil))
  (action :run :type (member :run :help :version))
  (internal-failure-code +exit-canceled+ :type fixnum)
  (command nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("help" :help)
    ("version" :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a COMMAND [ARG]...
  or:  ~a OPTION
Run COMMAND, ignoring hangup signals.

      --help
         display this help and exit
      --version
         output version information and exit

If standard input is a terminal, redirect it from an unreadable file.
If standard output is a terminal, append output to 'nohup.out' if possible,
'$HOME/nohup.out' otherwise.
If standard error is a terminal, redirect it to standard output.
To save output to FILE, use '~a COMMAND > FILE'.

Your shell may have its own version of nohup, which usually supersedes
the version described here.  Please refer to your shell's documentation
for details about the options it supports.

Exit status:
  125  if the nohup command itself fails
  126  if COMMAND is found but cannot be invoked
  127  if COMMAND cannot be found
  -    the exit status of COMMAND otherwise
~%~?" *invocation-name* *invocation-name* *invocation-name*
          *help-header* '("nohup")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "nohup (CL consutils) ~a~%~a
Original coreutils version written by Jim Meyering.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a NOHUP-CONFIG. Exits 125/127 on error."
  (let* ((fail-code (if (sb-ext:posix-getenv "POSIXLY_CORRECT")
                        +exit-enoent+
                        +exit-canceled+))
         (config (make-nohup-config :internal-failure-code fail-code))
         (rest-args
           (with-cli-args (args :long *long-options*
                                :short "+"
                                :prefix *invocation-name*
                                :exit-code fail-code)
             (:help (setf (nohup-config-action config) :help)
                    (return-from parse-cli-args config))
             (:version (setf (nohup-config-action config) :version)
                       (return-from parse-cli-args config)))))
    (when (null rest-args)
      (diag "missing operand")
      (write-string-fd 2 (format nil "Try '~a --help' for more information.~%"
                                 *invocation-name*))
      (sb-ext:exit :code fail-code :abort t))
    (setf (nohup-config-command config) rest-args)
    config))

;;; cli-options.cl ends here

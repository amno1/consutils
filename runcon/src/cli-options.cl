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

;;; Option parsing for runcon: +r:t:u:l:c,
;;; --role/--type/--user/--range/--compute, --help, --version, `--' termination,
;;; and stopping at first operand.

;;; Code:

(in-package :runcon)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (runcon-config (:copier nil))
  (action :run :type (member :run :help :version))
  (role nil :type (or null string))
  (type nil :type (or null string))
  (user nil :type (or null string))
  (range nil :type (or null string))
  (compute-trans-p nil :type boolean)
  (context nil :type (or null string))
  (command nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("role" t :role)
    ("type" t :type)
    ("user" t :user)
    ("range" t :range)
    ("compute" nil :compute)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [CONTEXT COMMAND [ARG]...]
  or:  ~a [-c] [-u USER] [-r ROLE] [-t TYPE] [-l RANGE] COMMAND [ARG]...
Run a program in a different SELinux security context.
With neither CONTEXT nor COMMAND, print the current security context.

Mandatory arguments to long options are mandatory for short options too.
  CONTEXT            Complete security context
  -c, --compute      compute process transition context before modifying
  -t, --type=TYPE    type (for same role as parent)
  -u, --user=USER    user identity
  -r, --role=ROLE    role
  -l, --range=RANGE  levelrange
      --help
         display this help and exit
      --version
         output version information and exit

Exit status:
  125  if the runcon command itself fails
  126  if COMMAND is found but cannot be invoked
  127  if COMMAND cannot be found
  -    the exit status of COMMAND otherwise
~%~?" *invocation-name* *invocation-name* *help-header* '("runcon")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "runcon (CL consutils) ~a~%~a
Original coreutils version written by Russell Coker.
" *version* *copyright-header*))

(defun operand-failure (msg)
  (diag "~a" msg)
  (format *error-output* "Try '~a --help' for more information.~%"
          *invocation-name*)
  (finish-output *error-output*)
  (sb-ext:exit :code +exit-canceled+ :abort t))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a RUNCON-CONFIG. Exits 125 on error."
  (let ((config (make-runcon-config)))
    (flet ((set-role (v)
             (when (runcon-config-role config)
               (diag "multiple roles")
               (sb-ext:exit :code +exit-canceled+ :abort t))
             (setf (runcon-config-role config) v))
           (set-type (v)
             (when (runcon-config-type config)
               (diag "multiple types")
               (sb-ext:exit :code +exit-canceled+ :abort t))
             (setf (runcon-config-type config) v))
           (set-user (v)
             (when (runcon-config-user config)
               (diag "multiple users")
               (sb-ext:exit :code +exit-canceled+ :abort t))
             (setf (runcon-config-user config) v))
           (set-range (v)
             (when (runcon-config-range config)
               (diag "multiple levelranges")
               (sb-ext:exit :code +exit-canceled+ :abort t))
             (setf (runcon-config-range config) v)))
      (let ((rest-args
              (with-cli-args (args :long *long-options*
                                   :short "+r:t:u:l:c"
                                   :prefix *invocation-name*
                                   :exit-code +exit-canceled+
                                   :value value)
                ((#\r :role) (set-role value))
                ((#\t :type) (set-type value))
                ((#\u :user) (set-user value))
                ((#\l :range) (set-range value))
                ((#\c :compute) (setf (runcon-config-compute-trans-p config) t))
                (:help (setf (runcon-config-action config) :help)
                       (return-from parse-cli-args config))
                (:version (setf (runcon-config-action config) :version)
                          (return-from parse-cli-args config)))))
        ;; Zero remaining arguments: print current context mode (even if flags
        ;; were passed).
        (when (null rest-args)
          (return-from parse-cli-args config))
        (unless (or (runcon-config-user config)
                    (runcon-config-role config)
                    (runcon-config-type config)
                    (runcon-config-range config)
                    (runcon-config-compute-trans-p config))
          (setf (runcon-config-context config) (pop rest-args)))
        (when (null rest-args)
          (operand-failure "no command specified"))
        (setf (runcon-config-command config) rest-args)
        config))))

;;; cli-options.cl ends here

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

(in-package #:runcon.driver)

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

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "runcon" "Russell Coker" stream))

(defun %set-once (current value label)
  "Return VALUE, or exit if there already is a CURRENT one of LABEL."
  (declare (type (or null string) current)
           (type string value label))
  (when current
    (diag "multiple ~a" label)
    (maybe-exit +exit-canceled+))
  value)

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a RUNCON-CONFIG. Exits 125 on error."
  (let ((config (make-runcon-config)))
    (flet ((set-once (field val)
             (ecase field
               (:role
                (setf (runcon-config-role config)
                      (%set-once (runcon-config-role config) val "roles")))
               (:type
                (setf (runcon-config-type config)
                      (%set-once (runcon-config-type config) val "types")))
               (:user
                (setf (runcon-config-user config)
                      (%set-once (runcon-config-user config) val "users")))
               (:range
                (setf (runcon-config-range config)
                      (%set-once (runcon-config-range config) val
                                 "levelranges"))))))
      (let ((rest-args
              (with-cli-args (args :long *long-options*
                                   :short "+r:t:u:l:c"
                                   :prefix *invocation-name*
                                   :exit-code +exit-canceled+
                                   :diag-long-arg-p t
                                   :value value)
                ((#\r :role) (set-once :role value))
                ((#\t :type) (set-once :type value))
                ((#\u :user) (set-once :user value))
                ((#\l :range) (set-once :range value))
                ((#\c :compute)
                 (setf (runcon-config-compute-trans-p config) t))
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
          (program-usage-failure "no command specified"))
        (setf (runcon-config-command config) rest-args)
        config))))

;;; cli-options.cl ends here

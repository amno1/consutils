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

;;; getopt_long with the optstring "agnruzGZ": bundled short options,
;;; long options with unique-prefix abbreviation, `--', arguments permuted
;;; unless POSIXLY_CORRECT.  Usage errors exit 1.

;;; Code:

(in-package #:id.driver)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (id-config (:copier nil))
  (just-context nil) (zero nil) (just-group-list nil) (just-group nil)
  (use-real nil) (just-user nil) (use-name nil)
  (operands nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("context" #\Z) ("group" #\g) ("groups" #\G) ("name" #\n)
    ("real" #\r) ("user" #\u) ("zero" #\z) ("help" :help) ("version" :version))
  "In the order of id.c's longopts (which shows in ambiguity messages).")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [USER]...
Print user and group information for each specified USER,
or (when USER omitted) for the current process.

  -a
         ignore, for compatibility with other versions
  -Z, --context
         print only the security context of the process
  -g, --group
         print only the effective group ID
  -G, --groups
         print all group IDs
  -n, --name
         print a name instead of a number, for -u, -g, -G
  -r, --real
         print the real ID instead of the effective ID, with -u, -g, -G
  -u, --user
         print only the effective user ID
  -z, --zero
         delimit entries with NUL characters, not whitespace;
         not permitted in default format
      --help
         display this help and exit
      --version
         output version information and exit

Without any OPTION, print some useful set of identified information.
~%~?" *invocation-name* *help-header* '("id")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "id" "Arnold Robbins and David MacKenzie" stream))

(defun fatal (control &rest args)
  "error (EXIT_FAILURE, 0, ...)."
  (apply #'diag control args)
  (sb-ext:exit :code 1 :abort t))

(defun %apply (config key)
  (case key
    (#\a nil)
    (#\Z (if (selinux-enabled-p)
             (setf (id-config-just-context config) t)
             (fatal "--context (-Z) works only on an SELinux-enabled kernel")))
    (#\g (setf (id-config-just-group config) t))
    (#\n (setf (id-config-use-name config) t))
    (#\r (setf (id-config-use-real config) t))
    (#\u (setf (id-config-just-user config) t))
    (#\z (setf (id-config-zero config) t))
    (#\G (setf (id-config-just-group-list config) t))
    (:help (print-help) (finish-output) (sb-ext:exit :code 0 :abort t))
    (:version (print-version) (finish-output) (sb-ext:exit :code 0 :abort t))))

(defun parse-cli-args (args)
  "Parse ARGS (the command line without the program name) and validate the
   combination as main() does.  Exits on error."
  (let ((config (make-id-config)))
    (setf (id-config-operands config)
          (with-cli-args (args :long *long-options* :short "agnruzGZ"
                               :prefix *invocation-name* :key key
                               :diag-long-arg-p t)
            ((#\a #\g #\n #\r #\u #\z #\G #\Z :help :version)
             (%apply config key))))
    (let* ((only (+ (if (id-config-just-user config) 1 0)
                    (if (id-config-just-group config) 1 0)
                    (if (id-config-just-group-list config) 1 0)
                    (if (id-config-just-context config) 1 0)))
           (default (zerop only)))
      (when (> only 1)
        (fatal "cannot print \"only\" of more than one choice"))
      (when (and (not (or (id-config-just-user config)
                          (id-config-just-group config)
                          (id-config-just-group-list config)))
                 (or (id-config-use-real config) (id-config-use-name config)))
        (fatal "printing only names or real IDs requires -u, -g, or -G"))
      (when (and default (id-config-zero config))
        (fatal "option --zero not permitted in default format"))
      (when (and (id-config-just-context config) (id-config-operands config))
        (fatal "cannot print security context when user specified")))
    config))

;;; cli-options.cl ends here

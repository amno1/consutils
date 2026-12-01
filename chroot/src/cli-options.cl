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

;;; getopt_long with optstring "+": stops at first non-option operand (NEWROOT).
;;; All usage failures exit with +EXIT-CANCELED+ (125).

;;; Code:

(in-package :chroot)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (chroot-config (:copier nil))
  (groups nil :type (or null cstring))
  (userspec nil :type (or null cstring))
  (skip-chdir nil :type boolean)
  (newroot nil :type (or null cstring))
  (command nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("groups" :required :groups)
    ("userspec" :required :userspec)
    ("skip-chdir" nil :skip-chdir)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... NEWROOT [COMMAND [ARG]...]
Run COMMAND with root directory set to NEWROOT.

      --groups=G_LIST
         specify supplementary groups as g1,g2,..,gN
      --userspec=USER:GROUP
         specify user and group (ID or name) to use
      --skip-chdir
         do not change working directory to '/'
      --help
         display this help and exit
      --version
         output version information and exit

If no command is given, run '\"$SHELL\" -i' (default: '/bin/sh -i').

Exit status:
  125  if the chroot command itself fails
  126  if COMMAND is found but cannot be invoked
  127  if COMMAND cannot be found
  -    the exit status of COMMAND otherwise
~%~?" *invocation-name* *help-header* '("chroot")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "chroot (CL consutils) ~a~%~a
Original coreutils version written by Roland McGrath.
" *version* *copyright-header*))

(defun missing-operand ()
  (let ((err *error-output*))
    (format err "~a: missing operand~%" *program-name*)
    (format err "Try '~a --help' for more information.~%" *invocation-name*)
    (finish-output err)
    (sb-ext:exit :code +exit-canceled+ :abort t)))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]).  Options stop at NEWROOT. Exits 125 on error."
  (let* ((config (make-chroot-config))
         (rest-args
           (with-cli-args (args :long *long-options* :stop-at-operand t
                                :prefix *invocation-name*
                                :exit-code +exit-canceled+
                                :value value)
             (:groups (setf (chroot-config-groups config) value))
             (:userspec
              (let ((len (length (the cstring value))))
                (setf (chroot-config-userspec config)
                      (if (and (plusp len)
                               (char= (char (the cstring value) (1- len)) #\:))
                          (subseq (the cstring value) 0 (1- len))
                          value))))
             (:skip-chdir (setf (chroot-config-skip-chdir config) t))
             (:help
              (print-help)
              (finish-output)
              (sb-ext:exit :code 0 :abort t))
             (:version
              (print-version)
              (finish-output)
              (sb-ext:exit :code 0 :abort t)))))
    (when (null rest-args)
      (missing-operand))
    (setf (chroot-config-newroot config) (cstr (first rest-args))
          (chroot-config-command config) (rest rest-args))
    config))

;;; cli-options.cl ends here

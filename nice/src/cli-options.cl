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

;;; Option parsing for nice: -n N / --adjustment=N, obsolete -N / -+N / --N,
;;; --help, --version, `--' termination, and stopping at first COMMAND operand.

;;; Code:

(in-package :nice)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (nice-config (:copier nil))
  (action :run :type (member :run :help :version))
  (adjustment 10 :type integer)
  (adjustment-given-p nil :type boolean)
  (command nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("adjustment" t :adjustment)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION] [COMMAND [ARG]...]
Run COMMAND with an adjusted niceness, which affects process scheduling.
With no COMMAND, print the current niceness.  Niceness values range from
~d (most favorable to the process) to ~d (least favorable to the process).

Mandatory arguments to long options are mandatory for short options too.
  -n, --adjustment=N
         add integer N to the niceness (default 10)
      --help
         display this help and exit
      --version
         output version information and exit

Your shell may have its own version of nice, which usually supersedes
the version described here.  Please refer to your shell's documentation
for details about the options it supports.

Exit status:
  125  if the nice command itself fails
  126  if COMMAND is found but cannot be invoked
  127  if COMMAND cannot be found
  -    the exit status of COMMAND otherwise
~%~?" *invocation-name* (- +nzero+) (1- +nzero+) *help-header* '("nice")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "nice (CL consutils) ~a~%~a
Original coreutils version written by David MacKenzie.
" *version* *copyright-header*))

(defun command-required-failure ()
  (diag "a command must be given with an adjustment")
  (write-string-fd 2 (format nil "Try '~a --help' for more information.~%"
                             *invocation-name*))
  (sb-ext:exit :code +exit-canceled+ :abort t))

(defun %obsolete-adjustment-p (arg)
  "Match nice.c's `s[0] == '-' && c_isdigit (s[1 + (s[1] == '-' || s[1] ==
'+')])'."
  (with-cstrings (arg)
    (let ((len (length arg)))
      (when (and (>= len 2) (char= (char arg 0) #\-))
        (let* ((c1 (char arg 1))
               (idx (if (or (char= c1 #\-) (char= c1 #\+)) 2 1)))
          (and (< idx len) (c-isdigit-p (char arg idx))))))))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a NICE-CONFIG. Exits 125 on
option/adjustment error."
  (let* ((config (make-nice-config))
         (adjustment-given nil)
         (rest-args
           (with-cli-args (args :long *long-options*
                                :short "+n:"
                                :prefix *invocation-name*
                                :exit-code +exit-canceled+
                                :before-arg (lambda (arg)
                                              (when (%obsolete-adjustment-p arg)
                                                (setf adjustment-given
                                                      (subseq arg 1))
                                                :consumed))
                                :value value)
             ((#\n :adjustment)
              (setf adjustment-given value))
             (:help
              (setf (nice-config-action config) :help)
              (return-from parse-cli-args config))
             (:version
              (setf (nice-config-action config) :version)
              (return-from parse-cli-args config)))))
    (when adjustment-given
      (let ((adj (parse-adjustment adjustment-given)))
        (unless adj
          (diag "invalid adjustment ~a" (quote-arg adjustment-given))
          (sb-ext:exit :code +exit-canceled+ :abort t))
        (setf (nice-config-adjustment config) adj
              (nice-config-adjustment-given-p config) t)))
    (setf (nice-config-command config) rest-args)
    (when (and (null rest-args) adjustment-given)
      (command-required-failure))
    config))

;;; cli-options.cl ends here

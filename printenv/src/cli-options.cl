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

;;; getopt_long with the optstring "+0": options stop at the first
;;; operand, as POSIX says, so `printenv HOME -0' looks up a variable
;;; named -0.  Long options may be abbreviated.  The usage status is 2.

;;; Code:

(in-package :printenv)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (printenv-config (:copier nil))
  (null-terminate nil :type boolean)
  (quoting-style nil)                   ; NIL: not given
  (quoting-style-given nil)
  (variables nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("null" nil #\0)
    ("quoting-style" :required :quoting-style)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION] [VARIABLE]...
Print the values of the specified environment VARIABLE(s).
If no VARIABLE is specified, print name and value pairs for them all.

  -0, --null
         end each output line with NUL, not newline
      --quoting-style=WORD
         use quoting style WORD for names and values:
           literal, locale, shell, shell-always,
           shell-escape, shell-escape-always, c, escape
      --help
         display this help and exit
      --version
         output version information and exit

Your shell may have its own version of printenv, which usually supersedes
the version described here.  Please refer to your shell's documentation
for details about the options it supports.
~%~?" *invocation-name* *help-header* '("printenv")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "printenv (CL consutils) ~a~%~a
Original coreutils version written by David MacKenzie and Richard Mlynarik.
" *version* *copyright-header*))

(defun %style-argument (string option)
  (multiple-value-bind (style problem) (match-quoting-style string)
    (if problem
        ;; GNU's argmatch exits 1, not with the status of other usage errors.
        (usage-fail
         *program-name* *invocation-name* 1
         "~a argument '~a' for '~a'~%Valid arguments are:~{~%  - '~a'~}"
         (if (eq problem :ambiguous) "ambiguous" "invalid")
         string option (mapcar #'car *quoting-styles*))
        style)))

(defun parse-cli-args (args)
  "Parse ARGS (without the program name).  Acts on --help and --version
   and exits with status 2 on a usage error."
  (let ((config (make-printenv-config)))
    (setf (printenv-config-variables config)
          (with-cli-args (args :long *long-options*
                               :short "+0"
                               :fail #'usage-failure
                               :value value)
            (#\0 (setf (printenv-config-null-terminate config) t
                       (printenv-config-quoting-style config) :literal
                       (printenv-config-quoting-style-given config) t))
            (:quoting-style
             (setf (printenv-config-quoting-style config)
                   (%style-argument value "--quoting-style")
                   (printenv-config-quoting-style-given config) t))
            (:help (print-help) (finish-output) (sb-ext:exit :code 0 :abort t))
            (:version (print-version) (finish-output)
                      (sb-ext:exit :code 0 :abort t))))
    config))

;;; cli-options.cl ends here

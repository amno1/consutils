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

;;; Option parsing for link: parse_gnu_standard_options_only (--help,
;;; --version), `--', POSIXLY_CORRECT permutation control, and 2-operand
;;; validation.

;;; Code:

(in-package :link)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (link-config (:copier nil))
  (action :link :type (member :link :help :version))
  (file1 nil :type (or null string))
  (file2 nil :type (or null string)))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("help" :help)
    ("version" :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a FILE1 FILE2
  or:  ~a OPTION
Call the link function to create a link named FILE2 to an existing FILE1.

      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *invocation-name* *help-header* '("link")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "link (CL consutils) ~a~%~a
Original coreutils version written by Michael Stone.
" *version* *copyright-header*))

(defun operand-error (control &rest args)
  (let ((err *error-output*))
    (format err "~a: " *program-name*)
    (apply #'format err control args)
    (format err "~%Try '~a --help' for more information.~%" *invocation-name*)
    (finish-output err)
    (sb-ext:exit :code 1 :abort t)))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0]) into a LINK-CONFIG. Exits 1 on error."
  (let* ((config (make-link-config))
         (operands
          (with-cli-args (args :long *long-options* :prefix *invocation-name*)
            (:help (setf (link-config-action config) :help)
                   (return-from parse-cli-args config))
            (:version (setf (link-config-action config) :version)
                      (return-from parse-cli-args config)))))
    (cond
      ((null operands)
       (operand-error "missing operand"))
      ((null (cdr operands))
       (operand-error "missing operand after ~a" (quote-arg (first operands))))
      ((cddr operands)
       (operand-error "extra operand ~a" (quote-arg (third operands))))
      (t
       (setf (link-config-file1 config) (first operands)
             (link-config-file2 config) (second operands))))
    config))

;;; cli-options.cl ends here

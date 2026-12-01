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

;;; Option parsing for arch: only --help and --version are accepted; any
;;; operand or other option exits with status 1.

;;; Code:

(in-package :arch)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (arch-config (:copier nil))
  (action :arch :type (member :arch :help :version)))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("help" :help)
    ("version" :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]...
Print machine architecture.

      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("arch")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "arch (CL consutils) ~a~%~a
Original coreutils version written by David MacKenzie and Karel Zak.
" *version* *copyright-header*))

(defun extra-operand (arg)
  (usage-fail *program-name* *invocation-name* 1 "extra operand ~a"
              (quote-arg arg)))

(defun parse-cli-args (args)
  "Parse ARGS (the command line without argv[0])."
  (let* ((config (make-arch-config))
         (operands (with-cli-args (args :long *long-options*
                                        :prefix *invocation-name*)
                     (:help (setf (arch-config-action config) :help)
                            (return-from parse-cli-args config))
                     (:version (setf (arch-config-action config) :version)
                               (return-from parse-cli-args config)))))
    (when operands
      (extra-operand (first operands)))
    config))

;;; cli-options.cl ends here

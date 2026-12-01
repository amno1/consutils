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

;;; Option parsing for hostid: only --help and --version are accepted;
;;; any operand or other option exits with status 1.

;;; Code:

(in-package :hostid)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (hostid-config (:copier nil))
  (action :hostid :type (member :hostid :help :version)))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("help" :help)
    ("version" :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]
Print the numeric identifier (in hexadecimal) for the current host.

      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("hostid")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "hostid (CL consutils) ~a~%~a
Original coreutils version written by Jim Meyering.
" *version* *copyright-header*))

(defun extra-operand (arg)
  (usage-fail *program-name* *invocation-name* 1 "extra operand ~a"
              (quote-arg arg)))

(defun parse-cli-args (args)
  "Parse ARGS (without argv[0])."
  (let* ((config (make-hostid-config))
         (operands
           (with-cli-args (args :long *long-options* :prefix *invocation-name*)
             (:help (setf (hostid-config-action config) :help)
                    (return-from parse-cli-args config))
             (:version (setf (hostid-config-action config) :version)
                       (return-from parse-cli-args config)))))
    (when operands
      (extra-operand (first operands)))
    config))

;;; cli-options.cl ends here

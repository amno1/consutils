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

;;; A small getopt_long, as in the cat and tee ports.  The usage exit
;;; status is 2, as in tty.c.

;;; Code:

(in-package :tty)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (tty-config (:copier nil))
  (silent nil :type boolean)
  (operands nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("silent"  nil #\s)
    ("quiet"   nil #\s)
    ("help"    nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]...
Print the file name of the terminal connected to standard input.

  -s, --silent, --quiet
         print nothing, only return an exit status
      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("tty")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "tty (CL consutils) ~a~%~a
Original coreutils version written by David MacKenzie.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (the command line without the program name).  Acts on
   --help and --version, and exits with status 2 on a usage error
   (including an operand: tty takes none)."
  (let* ((config (make-tty-config))
         (operands
           (with-cli-args (args :long *long-options*
                                :short "s"
                                :equiv (lambda (a b) (eql (third a) (third b)))
                                :prefix *invocation-name*
                                :exit-code +exit-usage+)
             ((#\s) (setf (tty-config-silent config) t))
             (:help (print-help)
                    (finish-output)
                    (sb-ext:exit :code 0 :abort t))
             (:version (print-version)
                       (finish-output)
                       (sb-ext:exit :code 0 :abort t)))))
    (when operands
      (usage-failure "extra operand '~a'" (first operands)))
    config))

;;; cli-options.cl ends here

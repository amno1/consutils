;;; cli-options.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Command-line option parsing and help/version text for dirname.

;;; Code:

(in-package #:dirname.driver)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (dirname-config (:copier nil))
  (names nil :type list)
  (zero nil :type boolean))

;;; Help / version

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION] NAME...
Output each NAME with its last non-slash component and trailing slashes
removed; if NAME contains no /'s, output '.' (meaning the current directory).

  -z, --zero
         end each output line with NUL, not newline
      --help
         display this help and exit
      --version
         output version information and exit

Examples:
  ~:*~a /usr/bin/          -> \"/usr\"
  ~:*~a dir1/str dir2/str  -> \"dir1\" followed by \"dir2\"
  ~:*~a stdio.h            -> \".\"
~%~?" *invocation-name* *help-header* '("dirname")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "dirname" "David MacKenzie and Jim Meyering" stream))


;;; Parser
;;;
;;; getopt_long(argc, argv, "z", ...) allows options to be intermixed with
;;; operands (GNU permutation behaviour). "--" terminates option parsing.

(defparameter *long-options*
  '(("zero" :zero)
    ("help" :help)
    ("version" :version)))

(defun parse-cli-args (argv)
  "Parse command-line arguments ARGV (excluding argv[0]).
   Returns a populated DIRNAME-CONFIG. Exits on error."
  (let* ((config (make-dirname-config))
         (names (with-cli-args (argv :long *long-options*
                                     :short "z"
                                     :diag-long-arg-p t
                                     :fail #'usage-failure
                                     :key key)
                  ((#\z :zero)
                   (setf (dirname-config-zero config) t))
                  (:help
                   (print-help)
                   (finish-output)
                   (sb-ext:exit :code 0 :abort t))
                  (:version
                   (print-version)
                   (finish-output)
                   (sb-ext:exit :code 0 :abort t)))))
    (unless names
      (program-usage-failure "missing operand"))
    (setf (dirname-config-names config) names)
    config))

;;; cli-options.cl ends here

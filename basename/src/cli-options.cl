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

;;; Command-line option parsing and help/version text for basename.

;;; Code:

(in-package :basename)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (basename-config (:copier nil))
  (names nil :type list)
  (suffix nil :type (or null string))
  (multiple nil :type boolean)
  (zero nil :type boolean))

(defvar *program-name* "basename"
  "Name shown in usage messages, set from argv[0].")


;;; Help / version
(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a NAME [SUFFIX]
  or:  ~:*~a OPTION... NAME...
Print NAME with any leading directory components removed.
If specified, also remove a trailing SUFFIX.

Mandatory arguments to long options are mandatory for short options too.
-a, --multiple         support multiple arguments and treat each as a NAME
-s, --suffix=SUFFIX    remove a trailing SUFFIX; implies -a
-z, --zero             end each output line with NUL, not newline
--help             display this help and exit
--version          output version information and exit

Examples:
~:*~a /usr/bin/sort          -> \"sort\"
~:*~a include/stdio.h .h     -> \"stdio\"
~:*~a -s .h include/stdio.h  -> \"stdio\"
~:*~a -a any/str1 any/str2   -> \"str1\" followed by \"str2\"
~%~?" *program-name* *help-header* '("basename")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "basename (CL consutils) ~a~%~a
Original coreutils version written by David MacKenzie.
" *version* *copyright-header*))

(defun print-help-and-quit (format-string &rest args)
  (apply #'usage-fail *program-name* *program-name* 1 format-string args))


;;; Parser
;;;
;;; As `getopt_long(argc, argv, "+as:z", ...)': the leading '+' stops option
;;; parsing at the first operand.

(defparameter *long-options*
  '(("multiple" :multiple)
    ("suffix" :required :suffix)
    ("zero" :zero)
    ("help" :help)
    ("version" :version)))

(declaim (inline %check-operands))
(defun %check-operands (config)
  "Require a NAME, and split NAME SUFFIX unless there are multiple names."
  (declare (type basename-config config))
  (let ((names (basename-config-names config)))
    (unless names
      (print-help-and-quit "missing operand"))
    (unless (or (basename-config-multiple config) (null (rest names)))
      (when (cddr names)
        (print-help-and-quit "extra operand '~a'" (third names)))
      (setf (basename-config-suffix config) (second names)
            (basename-config-names config) (list (first names))))))

(defun parse-cli-args (argv)
  "Parse command-line arguments ARGV (excluding argv[0]).
   Returns a populated BASENAME-CONFIG. Exits on error."
  (let* ((config (make-basename-config))
         (names (with-cli-args (argv :long *long-options*
                                     :short "+as:z"
                                     :diag-long-arg-p t
                                     :prefix *program-name*
                                     :help-name *program-name*
                                     :key key
                                     :value value)
                  ((#\a :multiple)
                   (setf (basename-config-multiple config) t))
                  ((#\s :suffix)
                   (setf (basename-config-suffix config) value
                         (basename-config-multiple config) t))
                  ((#\z :zero)
                   (setf (basename-config-zero config) t))
                  (:help
                   (print-help)
                   (sb-ext:exit :code 0 :abort t))
                  (:version
                   (print-version)
                   (sb-ext:exit :code 0 :abort t)))))
    (setf (basename-config-names config) (mapcar #'cstr names))
    (%check-operands config)
    config))

;;; cli-options.cl ends here

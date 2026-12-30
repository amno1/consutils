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

;;; Command-line option parsing, GNU getopt matching, help and version output.

;;; Code:

(in-package #:readlink.driver)

(defstruct (readlink-config (:copier nil))
  (action :run :type (member :run :help :version))
  (canonicalize nil :type (or null canonicalize-mode))
  (no-newline nil :type boolean)
  (verbose nil :type boolean)
  (zero nil :type boolean)
  (files nil :type list))

(declaim (type list *long-options*))
(defparameter *long-options*
  '(("canonicalize" nil #\f)
    ("canonicalize-existing" nil #\e)
    ("canonicalize-missing" nil #\m)
    ("no-newline" nil #\n)
    ("quiet" nil #\q)
    ("silent" nil #\s)
    ("verbose" nil #\v)
    ("zero" nil #\z)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... FILE...
Print value of a symbolic link or canonical file name

  -f, --canonicalize
         canonicalize by following every symlink
         in every component of the given name recursively;
         all but the last component must exist
  -e, --canonicalize-existing
         canonicalize by following every symlink
         in every component of the given name recursively;
         all components must exist
  -m, --canonicalize-missing
         canonicalize by following every symlink
         in every component of the given name recursively,
         without requirements on components existence
  -n, --no-newline
         do not output the trailing delimiter
  -q, --quiet
  -s, --silent
         suppress most error messages
         (on by default if POSIXLY_CORRECT is not set)
  -v, --verbose
         report error messages
         (on by default if POSIXLY_CORRECT is set)
  -z, --zero
         end each output line with NUL, not newline
      --help
         display this help and exit
      --version
         output version information and exit
~%~?" *invocation-name* *help-header* '("readlink")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "readlink" "Dmitry V. Levin" stream))

(defun parse-cli-args (args)
  "Parse ARGS (without the program name). Handles options, permutations,
   POSIXLY_CORRECT, --help, --version, and missing operands."
  (let* ((config (make-readlink-config))
         (posix (and (sb-ext:posix-getenv "POSIXLY_CORRECT") t))
         (operands
           (with-cli-args (args :long *long-options*
                                :short "efmnqsvz"
                                :prefix *invocation-name*
                                :diag-long-arg-p t)
             (#\f (setf (readlink-config-canonicalize config)
                        +can-all-but-last+))
             (#\e (setf (readlink-config-canonicalize config) +can-existing+))
             (#\m (setf (readlink-config-canonicalize config) +can-missing+))
             (#\n (setf (readlink-config-no-newline config) t))
             ((#\q #\s) (setf (readlink-config-verbose config) nil))
             (#\v (setf (readlink-config-verbose config) t))
             (#\z (setf (readlink-config-zero config) t))
             (:help (setf (readlink-config-action config) :help)
                    (return-from parse-cli-args config))
             (:version (setf (readlink-config-action config) :version)
                       (return-from parse-cli-args config)))))
    (when (null operands)
      (program-usage-failure "missing operand"))

    ;; POSIXLY_CORRECT overrides quiet/silent options, as in readlink.c.
    (when posix
      (setf (readlink-config-verbose config) t))

    ;; Handle --no-newline with multiple arguments
    (when (and (readlink-config-no-newline config) (> (length operands) 1))
      (diag "ignoring --no-newline with multiple arguments")
      (setf (readlink-config-no-newline config) nil))

    (setf (readlink-config-files config) operands)
    config))

;;; cli-options.cl ends here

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

(in-package :readlink)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (readlink-config (:copier nil))
  ;; NIL, :all-but-last, :existing, :missing
  (canonicalize nil)
  (no-newline nil :type boolean)
  (verbose nil :type boolean)
  (verbose-given nil :type boolean)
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

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "readlink (CL consutils) ~a~%~a
Original coreutils version written by Dmitry V. Levin.
" *version* *copyright-header*))

(defun missing-operand ()
  "Print missing operand diagnostic and exit with status 1."
  (let ((err *error-output*))
    (format err "~a: missing operand~%" *program-name*)
    (format err "Try '~a --help' for more information.~%" *invocation-name*)
    (finish-output err)
    (sb-ext:exit :code 1 :abort t)))

(defun parse-cli-args (args)
  "Parse ARGS (without the program name). Handles options, permutations,
   POSIXLY_CORRECT, --help, --version, and missing operands."
  (let* ((config (make-readlink-config))
         (posix (and (sb-ext:posix-getenv "POSIXLY_CORRECT") t))
         (operands
           (with-cli-args (args :long *long-options*
                                :short "efmnqsvz"
                                :prefix *invocation-name*)
             (#\f (setf (readlink-config-canonicalize config) :all-but-last))
             (#\e (setf (readlink-config-canonicalize config) :existing))
             (#\m (setf (readlink-config-canonicalize config) :missing))
             (#\n (setf (readlink-config-no-newline config) t))
             ((#\q #\s)
              (setf (readlink-config-verbose config) nil
                    (readlink-config-verbose-given config) t))
             (#\v
              (setf (readlink-config-verbose config) t
                    (readlink-config-verbose-given config) t))
             (#\z (setf (readlink-config-zero config) t))
             (:help (print-help) (finish-output) (sb-ext:exit :code 0 :abort t))
             (:version (print-version) (finish-output)
                       (sb-ext:exit :code 0 :abort t)))))
    (when (null operands)
      (missing-operand))

    ;; POSIXLY_CORRECT overrides quiet/silent options
    (when posix
      (setf (readlink-config-verbose config) t))

    ;; Handle --no-newline with multiple arguments
    (when (and (readlink-config-no-newline config) (> (length operands) 1))
      (format *error-output*
              "~a: ignoring --no-newline with multiple arguments~%"
              *program-name*)
      (finish-output *error-output*)
      (setf (readlink-config-no-newline config) nil))

    (setf (readlink-config-files config) operands)
    config))

;;; cli-options.cl ends here

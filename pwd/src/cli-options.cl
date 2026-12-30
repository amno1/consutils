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

;;; Option parsing for pwd: -L/-P/--logical/--physical/--help/--version.
;;; Extra non-option arguments are collected into EXTRA-ARGS for the
;;; caller to warn about (never fatal). Mirrors GNU permutation: options
;;; may appear after operands.

;;; Code:

(in-package #:pwd.driver)

(defstruct (pwd-config (:copier nil))
  (action :run :type (member :run :help :version))
  ;; Default: -P unless POSIXLY_CORRECT is set, in which case -L.
  (logical (not (null (sb-ext:posix-getenv "POSIXLY_CORRECT")))
           :type boolean)
  (extra-args nil :type list))

(defparameter *long-options*
  '(("logical" nil #\L)
    ("physical" nil #\P)
    ("help" nil :help)
    ("version" nil :version)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]...
Print the full filename of the current working directory.

Mandatory arguments to long options are mandatory for short options too.
  -L, --logical     use PWD from environment, even if it contains symlinks
  -P, --physical    resolve all symlinks
      --help        display this help and exit
      --version     output version information and exit

If no option is specified, -P is assumed.

NOTE: your shell may have its own version of pwd, which usually supersedes
the version described here.  Please refer to your shell's documentation
for details about the options it supports.
~%~?" *invocation-name* *help-header* '("pwd")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "pwd" "Jim Meyering" stream))

(defun parse-cli-args (argv)
  "Parse argv (excluding argv[0]) and return a PWD-CONFIG.  Exits on bad
options."
  (let ((config (make-pwd-config)))
    (setf (pwd-config-extra-args config)
          (with-cli-args (argv :long *long-options*
                               :short "LP"
                               :prefix *invocation-name*
                               :diag-long-arg-p t
                               :fail #'usage-failure
                               :key key)
            (#\L (setf (pwd-config-logical config) t))
            (#\P (setf (pwd-config-logical config) nil))
            ((:help :version)
             (setf (pwd-config-action config) key)
             (return-from parse-cli-args config))))
    config))

;;; cli-options.cl ends here

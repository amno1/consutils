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

(in-package :pwd)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (pwd-config (:copier nil))
  ;; Default: -P unless POSIXLY_CORRECT is set, in which case -L.
  (logical (not (null (sb-ext:posix-getenv "POSIXLY_CORRECT")))
           :type boolean)
  (extra-args nil :type list))

(defvar *program-name* "pwd")

(defun %invalid-option (fmt &rest args)
  (apply #'usage-fail *program-name* *program-name* 1 fmt args))

(defparameter *long-options*
  '(("logical" #\L)
    ("physical" #\P)
    ("help" :help)
    ("version" :version)))

(defun parse-cli-args (argv)
  "Parse argv (excluding argv[0]) and return a PWD-CONFIG.  Exits on bad
options."
  (let ((config (make-pwd-config)))
    (setf (pwd-config-extra-args config)
          (with-cli-args (argv :long *long-options*
                               :short "LP"
                               :diag-long-arg-p t
                               :fail #'%invalid-option
                               :key key)
            (#\L (setf (pwd-config-logical config) t))
            (#\P (setf (pwd-config-logical config) nil))
            (:help
             (print-help)
             (sb-ext:exit :code 0 :abort t))
            (:version
             (print-version)
             (sb-ext:exit :code 0 :abort t))))
    config))

;;; cli-options.cl ends here

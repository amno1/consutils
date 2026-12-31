;;; cli-options.cl -- the command line of tac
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

;;; Code:

(in-package #:tac.driver)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (tac-config (:copier nil))
  "The files and settings from the command line."
  (files nil :type list)
  (separator nil :type (or null string))
  (before nil :type boolean)
  (regex nil :type boolean))

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("before"    nil       #\b)
    ("regex"     nil       #\r)
    ("separator" :required #\s)
    ("help"      nil       :help)
    ("version"   nil       :version)))

(defparameter *short-options* "brs:")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]...
Write each FILE to standard output, last line first.

With no FILE, or when FILE is -, read standard input.

Mandatory arguments to long options are mandatory for short options too.
  -b, --before             attach the separator before instead of after
  -r, --regex              interpret the separator as a regular expression
  -s, --separator=STRING   use STRING as the separator instead of newline
      --help
         display this help and exit
      --version
         output version information and exit

Non-seekable input is buffered to $TMPDIR, defaulting to /tmp.

~%~?" *invocation-name* *help-header* '("tac")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "tac" "Jay Lepreau and David MacKenzie" stream))

(defun %apply-option (config key value)
  "Apply the option KEY with its argument VALUE to CONFIG."
  (declare (type tac-config config))
  ;; The argument is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (case key
    (#\b (setf (tac-config-before config) t))
    (#\r (setf (tac-config-regex config) t))
    (#\s (setf (tac-config-separator config) value))))

(defun parse-cli-args (args)
  "Parse ARGS, the command line without the program name.

Returns the config and the action, which is :HELP, :VERSION or NIL.
Exits on a usage error."
  (declare (type list args))
  (let ((config (make-tac-config)))
    ;; GNU tac stops at the first bad option.
    (flet ((complain (control &rest args)
             (apply #'diag control args)
             (write-try-help)
             (throw 'tac-exit 1)))
      (setf (tac-config-files config)
            (with-cli-args (args :long *long-options*
                                 :short *short-options*
                                 :fail #'complain
                                 :key key
                                 :value value)
              ((:help :version)
               (return-from parse-cli-args (values config key)))
              (t
               (%apply-option config key value)))))
    (values config nil)))

(defun config-reverser (config)
  "Return the reverser for CONFIG.  Exit if the separator is not valid."
  (declare (type tac-config config))
  ;; The separator is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((octets (system-octets (or (tac-config-separator config)
                                   (string #\Newline))))
        (before (tac-config-before config)))
    (cond ((not (tac-config-regex config))
           (make-string-reverser octets before))
          ((zerop (length octets))
           (diag "separator cannot be empty")
           (throw 'tac-exit 1))
          (t
           (handler-case
               (make-regexp-reverser octets (utf8-locale-p) before)
             (invalid-regexp (e)
               (diag "~a" (invalid-regexp-message e))
               (throw 'tac-exit 1)))))))

;;; cli-options.cl ends here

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

;;; echo.c does not use getopt.  --help and --version count only as the
;;; sole argument; leading words made only of the letters e, E and n after
;;; one dash are options (-n, -e, -E, -neE ...), and the first word that
;;; is not such an option ends them (it and the rest are echoed).  With
;;; POSIXLY_CORRECT options are only recognised if the first word is -n,
;;; and escapes are always interpreted.  No diagnostics exist: everything
;;; else is just echoed.

;;; Code:

(in-package :echo)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (echo-config (:copier nil))
  (display-return t)
  (interpret nil)
  (words nil :type list)
  (action :echo))                       ; :ECHO, :HELP or :VERSION

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [SHORT-OPTION]... [STRING]...
  or:  ~a LONG-OPTION
Echo the STRING(s) to standard output.

  -n     do not output the trailing newline
  -e     enable interpretation of backslash escapes
  -E     disable interpretation of backslash escapes (default)
      --help
         display this help and exit
      --version
         output version information and exit

If -e is in effect, the following sequences are recognized:

  \\\\      backslash
  \\a      alert (bell)
  \\b      backspace
  \\c      produce no further output
  \\e      escape
  \\f      form feed
  \\n      new line
  \\r      carriage return
  \\t      horizontal tab
  \\v      vertical tab
  \\0NNN   byte with octal value NNN (1 to 3 digits)
  \\xHH    byte with hexadecimal value HH (1 to 2 digits)

Your shell may have its own version of echo, which usually supersedes
the version described here.  Please refer to your shell's documentation
for details about the options it supports.

Consider using the printf(1) command instead,
as it avoids problems when outputting option-like strings.
~%~?" *invocation-name* *invocation-name* *help-header* '("echo")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "echo (CL consutils) ~a~%~a
Original coreutils version written by Brian Fox and Chet Ramey.
" *version* *copyright-header*))

(defun parse-cli-args (args &key (posixly-correct (and (sb-ext:posix-getenv
                                                        "POSIXLY_CORRECT") t)))
  "Classify ARGS (the command line without the program name)."
  (declare (type list args))
  (let ((config (make-echo-config))
        (allow-options (or (not posixly-correct)
                           (and args (string= (cstr (first args)) "-n")))))
    (when (and allow-options (= (length args) 1))
      (cond ((string= (cstr (first args)) "--help")
             (setf (echo-config-action config) :help)
             (return-from parse-cli-args config))
            ((string= (cstr (first args)) "--version")
             (setf (echo-config-action config) :version)
             (return-from parse-cli-args config))))
    (when allow-options
      (loop while (and args (plusp (length (cstr (first args))))
                       (char= (char (cstr (first args)) 0) #\-))
            do (let ((letters (subseq (cstr (first args)) 1)))
                 (unless (and (plusp (length letters))
                              (every (lambda (c)
                                       (or (char= c #\e) (char= c #\E)
                                           (char= c #\n)))
                                     letters))
                   (return))
                 (loop for c across letters
                       do (case c
                            (#\e (setf (echo-config-interpret config) t))
                            (#\E (setf (echo-config-interpret config) nil))
                            (#\n
                             (setf (echo-config-display-return config) nil))))
                 (pop args))))
    (when posixly-correct (setf (echo-config-interpret config) t))
    (setf (echo-config-words config) args)
    config))

;;; cli-options.cl ends here

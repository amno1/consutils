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

;;; Option / trailing-`]' handling for `[` (:lbracket) and `test` (:test).

;;; Code:

(in-package #:lbracket.driver)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (test-config (:copier nil))
  (mode :lbracket :type (member :lbracket :test))
  (action :eval :type (member :eval :help :version))
  (args (vector) :type simple-vector))

(defun %print-help-usage (stream)
  "Write the usage lines and the options to STREAM."
  (format stream "Usage: test EXPRESSION
  or:  test
  or:  [ EXPRESSION ]
  or:  [ ]
  or:  [ OPTION
Exit with the status determined by EXPRESSION.

      --help
         display this help and exit
      --version
         output version information and exit

"))

(defun %print-help-expressions (stream)
  "Write the string and integer tests to STREAM."
  (write-string "An omitted EXPRESSION defaults to false.  Otherwise,
EXPRESSION is true or false and sets exit status.  It is one of:

  ( EXPRESSION )               EXPRESSION is true
  ! EXPRESSION                 EXPRESSION is false
  EXPRESSION1 -a EXPRESSION2   both EXPRESSION1 and EXPRESSION2 are true
  EXPRESSION1 -o EXPRESSION2   either EXPRESSION1 or EXPRESSION2 is true

  -n STRING            the length of STRING is nonzero
  STRING               equivalent to -n STRING
  -z STRING            the length of STRING is zero
  STRING1 = STRING2    the strings are equal
  STRING1 != STRING2   the strings are not equal
  STRING1 > STRING2    STRING1 is greater than STRING2 in the current locale
  STRING1 < STRING2    STRING1 is less than STRING2 in the current locale

  INTEGER1 -eq INTEGER2   INTEGER1 is equal to INTEGER2
  INTEGER1 -ge INTEGER2   INTEGER1 is greater than or equal to INTEGER2
  INTEGER1 -gt INTEGER2   INTEGER1 is greater than INTEGER2
  INTEGER1 -le INTEGER2   INTEGER1 is less than or equal to INTEGER2
  INTEGER1 -lt INTEGER2   INTEGER1 is less than INTEGER2
  INTEGER1 -ne INTEGER2   INTEGER1 is not equal to INTEGER2

"
                stream))

(defun %print-help-files (stream)
  "Write the file tests and the closing notes to STREAM."
  (format stream
          "  FILE1 -ef FILE2   FILE1 and FILE2 have the same device and inode numbers
  FILE1 -nt FILE2   FILE1 is newer (modification date) than FILE2
  FILE1 -ot FILE2   FILE1 is older than FILE2

  -b FILE     FILE exists and is block special
  -c FILE     FILE exists and is character special
  -d FILE     FILE exists and is a directory
  -e FILE     FILE exists
  -f FILE     FILE exists and is a regular file
  -g FILE     FILE exists and its set-group-ID bit is set
  -G FILE     FILE exists and is owned by the effective group ID
  -h FILE     FILE exists and is a symbolic link (same as -L)
  -k FILE     FILE exists and has its sticky bit set
  -L FILE     FILE exists and is a symbolic link (same as -h)
  -N FILE     FILE exists and has been modified since it was last read
  -O FILE     FILE exists and is owned by the effective user ID
  -p FILE     FILE exists and is a named pipe
  -r FILE     FILE exists and the user has read access
  -s FILE     FILE exists and has a size greater than zero
  -S FILE     FILE exists and is a socket
  -t FD       file descriptor FD is opened on a terminal
  -u FILE     FILE exists and its set-user-ID bit is set
  -w FILE     FILE exists and the user has write access
  -x FILE     FILE exists and the user has execute (or search) access

Except for -h and -L, all FILE-related tests dereference symbolic links.
Beware that parentheses need to be escaped (e.g., by backslashes) for shells.
INTEGER may also be -l STRING, which evaluates to the length of STRING.

Binary -a and -o are ambiguous.  Use 'test EXPR1 && test EXPR2'
or 'test EXPR1 || test EXPR2' instead.

'[' honors --help and --version, but 'test' treats them as STRINGs.

Your shell may have its own version of test and/or [, which usually supersedes
the version described here.  Please refer to your shell's documentation
for details about the options it supports.
~%~?" *help-header* '("test")))

(defun print-help (&optional (stream *standard-output*))
  "Write the help text to STREAM."
  (%print-help-usage stream)
  (%print-help-expressions stream)
  (%print-help-files stream))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "[" "Kevin Braunsdorf and Matthew Bradburn"
                      stream))

(defun parse-cli-args (args &optional (mode :lbracket))
  "Parse ARGS (without argv[0]) for MODE (:LBRACKET or :TEST) into
TEST-CONFIG."
  (declare (type list args))
  (let ((config (make-test-config :mode mode))
        (len (length args)))
    (declare (type fixnum len))
    (when (eq mode :lbracket)
      (when (= len 1)
        (let ((only (cstr (first args))))
          (declare (type cstring only))
          (cond ((string= only "--help")
                 (setf (test-config-action config) :help)
                 (return-from parse-cli-args config))
                ((string= only "--version")
                 (setf (test-config-action config) :version)
                 (return-from parse-cli-args config)))))
      (when (or (zerop len)
                (string/= (cstr (first (last args))) "]"))
        (diag "missing ~a" (quote-arg "]"))
        (maybe-exit +exit-failure+))
      (decf len))
    (let ((vec (make-array len)))
      (declare (type simple-vector vec))
      (loop for i of-type fixnum below len
            for a in args
            do (setf (svref vec i) (cstr a)))
      (setf (test-config-args config) vec)
      config)))

;;; cli-options.cl ends here

;;; repl.cl -- printenv as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:printenv.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun printenv:printenv (&key variables null quoting-style
                               (environment (sb-ext:posix-environ))
                               (stream *standard-output*))
  "Query environment variables. With no VARIABLES, returns ENVIRONMENT (list
of \"VAR=VAL\" strings). With a single string variable, returns its value
string (or NIL if unset). With a list of variables, returns an alist of
`(NAME . VALUE)` pairs. Writes output to STREAM if non-nil."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((qs (conslib.lisp:quoting-style "printenv" quoting-style
                                        #'printenv.api:match-quoting-style))
        (term (if null #\Nul #\Newline)))
    (flet ((emit-entry (str)
             (when stream
               (write-string (if qs
                                 (conslib.lisp:quoted-text
                                  str (lambda (octets)
                                        (printenv.api:format-entry octets qs)))
                                 str)
                             stream)
               (write-char term stream))))
      (cond
        ((null variables)
         (dolist (entry environment)
           (emit-entry entry))
         environment)
        ((stringp variables)
         (let ((vals (printenv.api:lookup-variable variables environment)))
           (dolist (v vals) (emit-entry v))
           (first vals)))
        (t
         (loop for name in variables
               for vals = (printenv.api:lookup-variable name environment)
               do (dolist (v vals) (emit-entry v))
               collect (cons name (first vals))))))))

(defun printenv:printenv-string (&rest options)
  "Return what PRINTENV writes, as a string.

OPTIONS are the keyword arguments of PRINTENV other than STREAM."
  (with-output-to-string (out)
    (apply #'printenv:printenv :stream out options)))

;;; repl.cl ends here

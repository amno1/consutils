;;; repl.cl -- tac as Lisp functions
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

;;; TAC writes files to a stream with their lines in reverse order.
;;; TAC-STRING does the same for a string or a vector of octets, and returns
;;; the result.

;;; Code:

(in-package #:tac.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %lisp-reverser (separator before regex)
  "Make a reverser from the keyword arguments of TAC:TAC."
  (declare (type string separator))
  (let ((octets (conslib.lisp:encode separator :utf-8)))
    (if regex
        (make-regexp-reverser octets t before)
        (make-string-reverser octets before))))

(defun %lisp-input (reverser fd name)
  "Reverse FD with REVERSER.  NAME is for error messages.
Returns true if there was no error."
  (declare (type reverser reverser)
           (type fixnum fd)
           (type string name))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (kind errno) (reverse-fd reverser fd)
    (when kind
      (format *error-output* "tac: ~a: ~a~%" name (strerror errno)))
    (not kind)))

(defun %lisp-files (reverser files out)
  "Reverse FILES with REVERSER and write to the descriptor OUT.
Returns the exit status."
  (declare (type reverser reverser)
           (type list files)
           (type fixnum out))
  (start-reversing reverser out)
  (unwind-protect
       (loop with status of-type bit = 0
             for item in files
             unless (conslib.util:call-with-input-item
                     "tac" item out nil
                     (lambda (name fd)
                       (%lisp-input reverser fd name)))
               do (setf status 1)
             finally (when (finish-reversing reverser)
                       (setf status 1))
                     (return status))
    (stop-reversing reverser)))

(defun tac:tac (files &key (separator (string #\Newline)) before regex
                           (stream *standard-output*))
  "Write FILES to STREAM with their records in reverse order, and return the
exit status, 0 or 1.

FILES     is a path, a list of paths, or NIL or \"-\" for standard input.
SEPARATOR is the string between records.  The default is a newline, and an
          empty string means a NUL character.
BEFORE    is true if a separator belongs to the record after it.
REGEX     is true if SEPARATOR is a regular expression in the Emacs syntax."
  (declare (type (or list string pathname) files)
           (type stream stream))
  (let ((reverser (%lisp-reverser separator before regex))
        (items (if (listp files) (or files '("-")) (list files))))
    (conslib.io:call-with-output-fd
     stream
     (lambda (out)
       (%lisp-files reverser items out)))))

(defun tac:tac-string (input &rest options &key separator before regex)
  "Return INPUT, a string or a vector of octets, with its records in reverse
order.

See TAC:TAC for the other arguments.  If INPUT is a string, so is the result."
  (declare (ignore separator before regex))
  (declare (type (or string (vector (unsigned-byte 8))) input))
  (conslib.lisp:run-filter
   input
   (lambda (path stream)
     (apply #'tac:tac path :stream stream options))))

;;; repl.cl ends here

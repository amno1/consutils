;;; repl.cl -- nl as Lisp functions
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

;;; NL numbers the lines of files and writes them to a stream.  NL-STRING
;;; does the same for a string or a vector of octets, and returns the result.

;;; Code:

(in-package #:nl.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %lisp-style (style)
  "Convert STYLE, a keyword or a regexp string, to a numberer style."
  (if (stringp style)
      (compile-style (conslib.lisp:encode style :utf-8) t)
      (progn (check-type style (member :all :nonempty :none))
             style)))

(defun %lisp-numberer (&key (header :none) (body :nonempty) (footer :none)
                            (start 1) (increment 1) (join 1) (renumber t)
                            (format :rn) (width 6) (separator (string #\Tab))
                            (delimiter "\\:"))
  "Make a numberer from the keyword arguments of NL:NL."
  (declare (type string separator)
           (type string delimiter))
  (make-numberer
   :header (%lisp-style header)
   :body (%lisp-style body)
   :footer (%lisp-style footer)
   :start start
   :increment increment
   :join join
   :renumber (and renumber t)
   :format format
   :width width
   :separator (conslib.lisp:encode separator :utf-8)
   :delimiter (section-delimiter (conslib.lisp:encode delimiter :utf-8) t)))

(defun %lisp-input (numberer fd name)
  "Number the lines of FD.  NAME is for error messages.
Returns true if there was no error."
  (declare (type numberer numberer)
           (type fixnum fd)
           (type string name))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (kind errno) (number-fd numberer fd)
    (when kind
      (format *error-output* "nl: ~a: ~a~%" name
              (if errno (strerror errno) "line number overflow")))
    (not kind)))

(defun %lisp-number (numberer files out)
  "Number FILES with NUMBERER and write to the descriptor OUT.
Returns the exit status."
  (declare (type numberer numberer)
           (type list files)
           (type fixnum out))
  (start-numbering numberer out)
  (unwind-protect
       (loop with status of-type bit = 0
             for item in files
             unless (conslib.util:call-with-input-item
                     "nl" item out nil
                     (lambda (name fd)
                       (%lisp-input numberer fd name)))
               do (setf status 1)
             finally (return status))
    (stop-numbering numberer)))

(defun nl:nl (files &rest options
              &key header body footer start increment join renumber format
                   width separator delimiter (stream *standard-output*))
  "Write the lines of FILES to STREAM with line numbers, and return the exit
status, 0 or 1.

FILES     is a path, a list of paths, or NIL or \"-\" for standard input.
BODY      selects the text lines to number: :NONEMPTY (the default), :ALL,
          :NONE, or a string with a basic regular expression.
HEADER    does the same for header sections.  The default is :NONE.
FOOTER    does the same for footer sections.  The default is :NONE.
START     is the first line number of each section.  The default is 1.
INCREMENT is added to the number after each numbered line.
JOIN      is the number of empty lines that count as one with :ALL.
RENUMBER  is NIL to keep counting across sections.
FORMAT    is :RN (the default), :LN or :RZ.
WIDTH     is the number of columns for the line number.  The default is 6.
SEPARATOR is the string after the number.  The default is a tab.
DELIMITER is the string that marks sections.  The default is \"\\\\:\"."
  (declare (ignore header body footer start increment join renumber format
                   width separator delimiter))
  (declare (type (or list string pathname) files)
           (type stream stream))
  (let ((numberer (apply #'%lisp-numberer
                         (loop for (key value) on options by #'cddr
                               unless (eq key :stream)
                                 append (list key value))))
        (items (if (listp files) (or files '("-")) (list files))))
    (conslib.io:call-with-output-fd
     stream
     (lambda (out)
       (%lisp-number numberer items out)))))

(defun nl:nl-string (input &rest options
                     &key header body footer start increment join renumber
                          format width separator delimiter)
  "Return the lines of INPUT, a string or a vector of octets, with line numbers.

See NL:NL for the other arguments.  If INPUT is a string, so is the result."
  (declare (ignore header body footer start increment join renumber format
                   width separator delimiter))
  (declare (type (or string (vector (unsigned-byte 8))) input))
  (conslib.lisp:run-filter
   input
   (lambda (path stream)
     (apply #'nl:nl path :stream stream options))))

;;; repl.cl ends here

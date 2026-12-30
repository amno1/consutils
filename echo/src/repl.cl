;;; repl.cl -- echo as Lisp functions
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

(in-package #:echo.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %echo-escapes (text)
  "Return TEXT with its escapes interpreted, and true if \\c ended it."
  ;; Public Lisp API: the string is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((format (conslib.lisp:text-format text))
         (out (make-array 64 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0))
         (stop (echo.api:interpret-escapes
                (conslib.lisp:encode text format) out)))
    (values (conslib.lisp:decode
             (coerce out '(simple-array (unsigned-byte 8) (*))) format)
            stop)))

(defun echo:echo (args &key no-newline escapes (stream *standard-output*))
  "Output ARGS separated by spaces and followed by a newline unless NO-NEWLINE
is true. If ESCAPES is true, backslash escapes (and \\c truncation) are
interpreted. Writes to STREAM if non-nil and returns the emitted string."
  ;; Public Lisp API: arguments are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((joined (format nil "~{~a~^ ~}" (conslib.lisp:ensure-list args))))
    (multiple-value-bind (result stop)
        (if escapes (%echo-escapes joined) (values joined nil))
      (let ((final (if (or no-newline stop)
                       result
                       (concatenate 'string result (string #\Newline)))))
        (when stream
          (write-string final stream))
        final))))

(defun echo:echo-string (args &rest options)
  "Return what ECHO writes for ARGS, as a string.

OPTIONS are the keyword arguments of ECHO other than STREAM."
  (values (apply #'echo:echo args :stream nil options)))

;;; repl.cl ends here

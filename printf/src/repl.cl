;;; repl.cl -- printf as Lisp functions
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

(in-package #:printf.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %printf-stream (arguments)
  "ARGUMENTS may end with :STREAM and a stream.  Return that stream and the
arguments before it."
  (declare (type list arguments))
  ;; The arguments are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (length arguments)))
    (if (and (>= n 2)
             (eq (nth (- n 2) arguments) :stream)
             (typep (car (last arguments)) '(or null stream)))
        (values (car (last arguments)) (butlast arguments 2))
        (values *standard-output* arguments))))

(defun printf:printf (format-string &rest arguments)
  "Format and print ARGUMENTS according to C/POSIX printf FORMAT-STRING.
ARGUMENTS may end in :STREAM and a stream to write to in place of
*STANDARD-OUTPUT*, or NIL to write nowhere. Returns the formatted string."
  ;; Public Lisp API: arguments are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (stream arguments) (%printf-stream arguments)
    (let* ((strings (mapcar #'princ-to-string arguments))
           (format (apply #'conslib.lisp:text-format format-string strings)))
      (flet ((as-name (string)
               ;; Where names are bytes, give wider text to printf as UTF-8.
               (if (eq format (conslib.common:name-external-format))
                   string
                   (conslib.lisp:decode (conslib.lisp:encode string format)
                                        :latin-1))))
        (let* ((bytes (with-output-to-string (out)
                        (let ((printf.api:*out-stream* out))
                          (printf.api:run (as-name format-string)
                                          (mapcar #'as-name strings)))))
               ;; a stream of characters has taken wide text already decoded
               (text (if (some (lambda (char) (> (char-code char) 255)) bytes)
                         bytes
                         (conslib.lisp:decode
                          (conslib.common:string-bytes bytes) format))))
          (when stream
            (write-string text stream))
          text)))))

(defun printf:printf-string (format-string &rest arguments)
  "Return what PRINTF writes for FORMAT-STRING and ARGUMENTS, as a string."
  (apply #'printf:printf format-string
         (append arguments (list :stream nil))))

;;; repl.cl ends here

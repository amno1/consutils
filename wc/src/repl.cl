;;; repl.cl -- wc as Lisp functions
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

(in-package #:wordcount.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun wc:wc (files &key lines words chars bytes utf8-strict
                         (implementation :auto)
                         (threads (min 8 (wordcount.api:ncpus)))
                         (chunk-size wordcount.api:+default-chunk-size+)
                         debug stream)
  "Count lines, words, characters, and bytes in FILES (path or list, NIL for
stdin) according to GNU wc options. Defaults to lines, words, and bytes when no
count flag is given. Returns (VALUES RESULTS ANY-ERRORS-P), and prints
formatted lines to STREAM when non-nil."
  ;; Public Lisp API: accepts designators/lists/streams.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((file-list (mapcar #'princ-to-string
                            (conslib.lisp:ensure-list files)))
         (default-p (not (or lines words chars bytes)))
         (cl (or default-p lines))
         (cw (or default-p words))
         (cc chars)
         (cb (or default-p bytes))
         (char-mode (if utf8-strict :chars-strict (if cc :chars nil))))
    (multiple-value-bind (results any-errors)
        (wordcount.api:wc file-list
                          :count-lines cl
                          :count-words cw
                          :count-characters cc
                          :count-bytes cb
                          :char-mode char-mode
                          :implementation (or implementation :auto)
                          :number-threads threads
                          :chunk-size chunk-size
                          :debug debug
                          :close-fd (not (null (cdr file-list))))
      (when stream
        (dolist (row results)
          (let ((counts (butlast row))
                (path (car (last row))))
            (format stream "~{~d~^ ~}~@[ ~a~]~%"
                    counts (and path (plusp (length path)) path)))))
      (values results any-errors))))

(defun wc:wc-string (input &rest options)
  "Return what WC writes for INPUT, a string or a vector of octets.

OPTIONS are the keyword arguments of WC other than STREAM."
  (conslib.lisp:call-with-memory-file
   input
   (lambda (path)
     (format nil "~{~{~d~^ ~}~%~}"
             (mapcar #'butlast (apply #'wc:wc path options))))))

;;; repl.cl ends here

;;; repl.cl -- cat as Lisp functions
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

(in-package #:cat.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun cat:cat (files &key number number-nonblank nonblank squeeze
                           squeeze-blank show-ends ends show-nonprinting vmode
                           show-tabs tabs
                           show-all all implementation threads
                           (chunk-size cat.api:+default-chunk-size+)
                           (stream *standard-output*))
  "Concatenate FILES to STREAM according to GNU cat options, using cat's
zero-copy/streaming/parallel SIMD path. Returns exit status (0 or 1)."
  (conslib.io:call-with-output-fd
   stream
   (lambda (fd)
     (cat.api:cat (conslib.lisp:ensure-list files)
                  :number number
                  :number-nonblank number-nonblank :nonblank nonblank
                  :squeeze squeeze :squeeze-blank squeeze-blank
                  :show-ends show-ends :ends ends
                  :show-nonprinting show-nonprinting :vmode vmode
                  :show-tabs show-tabs :tabs tabs
                  :show-all show-all :all all
                  :implementation implementation
                  :threads threads
                  :chunk-size chunk-size
                  :out-fd fd))
   (conslib.lisp:ensure-list files)))

(defun cat:cat-string (input &rest options)
  "Return what CAT writes for INPUT, a string or a vector of octets.

The result is of the same kind as INPUT.  OPTIONS are the keyword arguments of
CAT other than STREAM."
  (conslib.lisp:run-filter
   input
   (lambda (path stream)
     (apply #'cat:cat path :stream stream options))))

;;; repl.cl ends here

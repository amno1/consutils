;;; repl.cl -- basename as Lisp functions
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

(in-package #:basename.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun basename:basename (names &key suffix multiple zero quote stream)
  "Strip directory prefix and optional SUFFIX from NAMES.
When NAMES is a string and MULTIPLE is NIL, returns the stripped string.
When NAMES is a list or MULTIPLE is true, processes each name and returns
the list of results. If STREAM is non-nil, writes output formatted according
to ZERO (NUL terminator) and QUOTE (shell quoting)."
  (if (and (stringp names) (not multiple))
      (if stream
          (basename.api:output-basename names
                                        :suffix suffix :zero zero
                                        :quote quote :stream stream)
          (basename.api:basename names :suffix suffix))
      (let* ((list (conslib.lisp:ensure-list names))
             (results
              (mapcar (lambda (n) (basename.api:basename n :suffix suffix))
                      list)))
        (when stream
          (basename.api:basename-batch list
                                       :suffix suffix :zero zero
                                       :quote quote :stream stream))
        results)))

(defun basename:basename-string (names &rest options)
  "Return what BASENAME writes for NAMES, as a string.

OPTIONS are the keyword arguments of BASENAME other than STREAM."
  (with-output-to-string (out)
    (apply #'basename:basename names :stream out options)))

;;; repl.cl ends here

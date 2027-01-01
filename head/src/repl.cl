;;; repl.cl -- head as Lisp functions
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

;;; HEAD writes the first or last part of files to a stream, and
;;; HEAD-STRING returns that part of a string or of octets.

;;; Code:

(in-package #:head.driver)

(declaim (optimize (speed 3) (safety 1)))


;;; Counts

;; A count can be a bignum, so the general functions are called.
(declaim (ftype (function (integer)
                        (values (and fixnum unsigned-byte)
                                boolean &optional))
                %count-and-sign))
(defun %count-and-sign (number)
  "Return how many units NUMBER asks for, as a fixnum, and whether they are
counted from the end."
  (declare (type integer number))
  (declare (notinline abs min minusp))
  (values (the (and fixnum unsigned-byte)
               (min (abs number) most-positive-fixnum))
          (minusp number)))


;;; Files

(defun %head-one (name fd out count delim elide)
  "Copy the asked-for part of FD to OUT.  Returns true unless it failed."
  (multiple-value-bind (kind errno)
      (head.api:head-fd fd out count delim elide)
    (when kind
      (format *error-output* "head: ~a: ~a~%" name
              (conslib.common:strerror errno)))
    (not kind)))

(defun head:head (files &key lines bytes quiet verbose zero-terminated
                             (stream *standard-output*))
  "Write the first part of FILES to STREAM and return the exit status, 0 or 1.

FILES           is a path, a list of paths, or NIL or \"-\" for standard input.
LINES           is how many lines to write, 10 if neither it nor BYTES is set.
BYTES           is how many bytes to write instead.
QUIET           means to write no headers and VERBOSE to always write them.
ZERO-TERMINATED means that lines end in NUL.

A negative LINES or BYTES writes all but the last that many."
  (declare (type (or null integer) lines)
           (type (or null integer) bytes))
  (let* ((items (if (listp files) (or files '("-")) (list files)))
         (delim (and (not bytes) (if zero-terminated 0 10)))
         (headers (or verbose (and (not quiet) (rest items))))
         (status 0))
    (multiple-value-bind (count elide) (%count-and-sign (or bytes lines 10))
      (conslib.io:call-with-output-fd
       stream
       (lambda (out)
         (loop for item in items
               for header = (and headers :first) then (and headers :next)
               unless (conslib.util:call-with-input-item
                       "head" item out header
                       (lambda (name fd)
                         (%head-one name fd out count delim elide)))
                 do (setf status 1))
         status)))))


;;; Strings

(defun head:head-string (input &key lines bytes zero-terminated)
  "Return the first part of INPUT, a string or a vector of octets.

LINES           is how many lines to return, 10 if neither it nor BYTES is set.
BYTES           is how many bytes to return instead.
ZERO-TERMINATED means that lines end in NUL.

A negative LINES or BYTES returns all but the last that many.

A string gives a string.  BYTES counts the bytes of its UTF-8 form, and a
character that is cut in two becomes a question mark."
  (declare (type (or null integer) lines)
           (type (or null integer) bytes))
  (let ((delim (and (not bytes) (if zero-terminated 0 10))))
    (multiple-value-bind (count elide) (%count-and-sign (or bytes lines 10))
      (conslib.lastn:input-part
       input
       (lambda (octets)
         (values 0
                 (conslib.lastn:skip-units
                  octets
                  (if elide
                      (max 0 (- (the fixnum
                                     (conslib.lastn:count-units octets delim))
                                count))
                      count)
                  delim)))))))
;;; repl.cl ends here

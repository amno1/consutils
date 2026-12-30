;;; lisp.cl -- tail as Lisp functions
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

;;; TAIL writes the last part of files to a stream and TAIL-STRING returns the
;;; last part of a string or of octets.  Neither follows a file.

;;; Code:

(in-package #:tail)

(declaim (optimize (speed 3) (safety 1)))


;;; Files

(defun %tail-one (name fd out count delim from-start)
  "Copy the asked-for part of FD to OUT.  Returns true unless it failed."
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((info (fd-status fd)))
    (multiple-value-bind (kind errno)
        (if info
            (tail-fd fd out info count delim from-start)
            (values :read (errno)))
      (when kind
        (format *error-output* "tail: ~a: ~a~%" name (strerror errno)))
      (not kind))))

(defun tail (files &key lines bytes from-start quiet verbose zero-terminated
                        (stream *standard-output*))
  "Write the last part of FILES to STREAM and return the exit status, 0 or 1.

FILES           is a path, a list of paths, or NIL or \"-\" for standard input.
LINES           is how many lines to write, 10 if neither it nor BYTES is set.
BYTES           is how many bytes to write instead.
FROM-START      means to write from line or byte number LINES or BYTES on.
QUIET           means to write no headers and VERBOSE to always write them.
ZERO-TERMINATED means that lines end in NUL."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((items (if (listp files) (or files '("-")) (list files)))
         (number (min (or bytes lines 10) most-positive-fixnum))
         (count (if from-start (max 0 (1- number)) number))
         (delim (and (not bytes) (if zero-terminated 0 10)))
         (headers (or verbose (and (not quiet) (rest items))))
         (status 0))
    (call-with-output-fd
     stream
     (lambda (out)
       (loop for item in items
             for header = (and headers :first) then (and headers :next)
             unless (call-with-input-item
                     "tail" item out header
                     (lambda (name fd)
                       (%tail-one name fd out count delim from-start)))
               do (setf status 1))
       status))))


;;; Strings

(defun %tail-start (octets count delim from-start)
  "Return where the part of OCTETS that is asked for begins."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type index count)
           (type (or null (unsigned-byte 8)) delim))
  (if from-start
      (skip-units octets count delim)
      (let ((units (count-units octets delim)))
        (declare (type index units))
        (skip-units octets (max 0 (- units count)) delim))))

(defun tail-string (input &key lines bytes from-start zero-terminated)
  "Return the last part of INPUT, a string or a vector of octets.

LINES           is how many lines to return, 10 if neither it nor BYTES is set.
BYTES           is how many bytes to return instead.
FROM-START      means to return from line or byte number LINES or BYTES on.
ZERO-TERMINATED means that lines end in NUL.

A string gives a string.  BYTES counts the bytes of its UTF-8 form, and a
character that is cut in two becomes a question mark."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((number (min (or bytes lines 10) most-positive-fixnum))
         (count (if from-start (max 0 (1- number)) number))
         (delim (and (not bytes) (if zero-terminated 0 10))))
    (input-part input
                (lambda (octets)
                  (values (%tail-start octets count delim from-start)
                          (length octets))))))

;;; lisp.cl ends here

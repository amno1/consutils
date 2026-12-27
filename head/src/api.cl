;;; api.cl -- print the first part of a descriptor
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

;;; Commentary:

;;; The four things head does: the first N bytes or lines, and all but the
;;; last N bytes or lines.  Each takes the descriptors to read and write and
;;; returns NIL, or :READ or :WRITE and the errno of the call that failed.

;;; Code:

(in-package #:head.api)

(declaim (optimize (speed 3) (safety 1)))


;;; The first part

(defun %copy (in out limit)
  "Copy at most LIMIT bytes from IN to OUT.  Returns NIL, or :READ or :WRITE and
the errno."
  (declare (type fixnum in out limit))
  ;; A closed descriptor has no mode, and reading it then reports the error.
  (copy-plain in out (or (fd-mode in) 0) (or (fd-mode out) 0) nil limit))


(defun head-fd (in out count)
  "Write the first COUNT bytes of the descriptor IN to the descriptor OUT.
Returns NIL, or :READ or :WRITE and the errno of the call that failed."
  (declare (type fixnum in out count))
  (%copy in out count))

;;; api.cl ends here

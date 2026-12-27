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

;; The first read is small, so that the default ten lines do not take much more
;; from a pipe than they need.  Each later read is twice as large.
(defconstant +first-read+ 8192)
(defconstant +largest-read+ (* 256 1024))


;;; The first part

(defun %copy (in out limit)
  "Copy at most LIMIT bytes from IN to OUT.  Returns NIL, or :READ or :WRITE and
the errno."
  (declare (type fixnum in out limit))
  ;; A closed descriptor has no mode, and reading it then reports the error.
  (copy-plain in out (or (fd-mode in) 0) (or (fd-mode out) 0) nil limit))

(defun %give-back (in bytes)
  "Seek IN back over BYTES bytes that were read but not wanted."
  (declare (type fixnum in bytes))
  ;; A pipe or a terminal cannot seek, and then there is nothing to do.
  (handler-case (progn (sb-posix:lseek in (- bytes) sb-posix:seek-cur) nil)
    (sb-posix:syscall-error () nil)))

(defun %copy-lines (in out count delim buffer)
  "Do the work of %FIRST-LINES, reading into BUFFER."
  (declare (type fixnum in out count)
           (type (unsigned-byte 8) delim)
           (type sb-sys:system-area-pointer buffer))
  (loop with left of-type fixnum = count
        with size of-type fixnum = +first-read+
        while (plusp left)
        for n of-type fixnum = (%read in buffer size)
        do (cond ((> n 0)
                  (multiple-value-bind (end missing)
                      (simd-find-nth-u8-sap-forward buffer 0 n delim left)
                    (declare (type fixnum end missing))
                    (let ((failed (full-write out buffer end)))
                      (when failed
                        (return (values :write failed))))
                    (when (zerop missing)
                      (%give-back in (- n end)))
                    (setf left missing
                          size (min (* 2 size) +largest-read+))))
                 ((= n 0) (return nil))
                 ((/= (errno) sb-posix:eintr)
                  (return (values :read (errno)))))))

(defun %first-lines (in out count delim)
  "Copy the first COUNT lines of IN to OUT.  DELIM ends a line."
  (declare (type fixnum in out count)
           (type (unsigned-byte 8) delim))
  ;; The buffer address and the errno are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buffer (alloc-pages +largest-read+)))
    (unwind-protect (%copy-lines in out count delim buffer)
      (%free buffer))))


(defun head-fd (in out count delim)
  "Write the first part of the descriptor IN to the descriptor OUT.

COUNT is a number of lines or bytes.
DELIM is the byte that ends a line, or NIL to count bytes.

Returns NIL, or :READ or :WRITE and the errno of the call that failed."
  (declare (type fixnum in out count)
           (type (or null (unsigned-byte 8)) delim))
  (if delim
      (%first-lines in out count delim)
      (%copy in out count)))

;;; api.cl ends here

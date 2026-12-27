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
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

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


;;; All but the last part

(defvar *presume-input-pipe* nil
  "True to read every input as if it could not be read backwards.")

(defun %file-position (in)
  "Return the position and size of IN if it is a regular file, else NIL."
  (declare (type fixnum in))
  ;; The status is a structure with boxed fields.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((status (fd-status in)))
    (when (and status
               (not *presume-input-pipe*)
               (mode-type-p (file-status-mode status) +s-ifreg+))
      (values (sb-posix:lseek in 0 sb-posix:seek-cur)
              (file-status-size status)))))

;; Some files, as in /proc, do not tell their size.  GNU head therefore trusts
;; only a size larger than a block, and reads smaller files like a pipe.
(defun %elide-in-file (in out count delim start size)
  "Copy IN from START to where its last COUNT lines or bytes begin."
  (declare (type fixnum in)
           (type fixnum out)
           (type (and fixnum unsigned-byte) count)
           (type (and fixnum unsigned-byte) start)
           (type (and fixnum unsigned-byte) size))
  (multiple-value-bind (cut errno)
      (if delim
          (last-lines-offset in start size count delim)
          (values (max start (- size count)) nil))
    (if errno
        (values :read errno)
        (%copy in out (- (the (and fixnum unsigned-byte) cut) start)))))

(defun %elide-held (in out count delim)
  "Copy IN but for its last COUNT lines or bytes, holding those in memory.
Returns the number of bytes copied, then NIL, or :READ or :WRITE and the errno."
  (declare (type fixnum in out count))
  ;; The pointer given to EMIT is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((queue (make-holdback count delim))
        (written 0)
        (failed nil))
    (declare (type fixnum written))
    (flet ((emit (sap start end)
             (declare (type fixnum start end))
             (unless failed
               (setf failed (full-write out (sb-sys:sap+ sap start)
                                        (- end start)))
               (incf written (- end start)))))
      (unwind-protect
           (loop for n of-type fixnum = (holdback-read queue in)
                 do (cond (failed
                           (return (values written :write failed)))
                          ((plusp n)
                           (holdback-release queue #'emit))
                          ((zerop n)
                           (holdback-finish queue #'emit)
                           (return (values written (and failed :write)
                                           failed)))
                          ((/= (errno) sb-posix:eintr)
                           (return (values written :read (errno))))))
        (holdback-free queue)))))

(defun %all-but-last (in out count delim)
  "Copy IN to OUT but for its last COUNT lines or bytes."
  (declare (type fixnum in out count))
  ;; The position and size of a file are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (start size) (%file-position in)
    (if (and start (> (the fixnum size) +page-size+))
        (%elide-in-file in out count delim start size)
        (multiple-value-bind (written kind errno)
            (%elide-held in out count delim)
          ;; A file is left right after what was copied, as GNU head does.
          (when (and start (not kind))
            (sb-posix:lseek in (+ (the fixnum start) written)
                            sb-posix:seek-set))
          (values kind errno)))))

(defun head-fd (in out count delim elide)
  "Write the first part of the descriptor IN to the descriptor OUT.

COUNT is a number of lines or bytes.
DELIM is the byte that ends a line, or NIL to count bytes.
ELIDE means to write all but the last COUNT instead of the first COUNT.

Returns NIL, or :READ or :WRITE and the errno of the call that failed."
  (declare (type fixnum in out count)
           (type (or null (unsigned-byte 8)) delim))
  (cond ((not elide)
         (if delim
             (%first-lines in out count delim)
             (%copy in out count)))
        ((= count most-positive-fixnum) nil)
        ((zerop count) (%copy in out most-positive-fixnum))
        (t (%all-but-last in out count delim))))

;;; api.cl ends here

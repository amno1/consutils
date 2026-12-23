;;; stream.cl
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

;;; The sequential formatting path, used for pipes, terminals, small
;;; files and anything else that cannot be split up: read a block, run
;;; the engine over it, write what it produced.  The engine's state
;;; carries over from one block, and one file, to the next.

;;; Code:

(in-package :cat.api)

(declaim (optimize (speed 3) (safety 1)))

(defun fmt-flush (fmt fd)
  "Write out whatever FMT has produced.  Returns NIL or an errno."
  (declare (type fmt fmt)
           (type fixnum fd)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (fmt-out-len fmt)))
    (declare (type fixnum n))
    (when (> n 0)
      (setf (fmt-out-len fmt) 0)
      (full-write fd (fmt-out fmt) n))))

(defun format-stream (fmt in out ibuf isize &key (flush-each t))
  "Read descriptor IN to the end, formatting onto descriptor OUT.
   IBUF must have at least 63 readable bytes past ISIZE. When FLUSH-EACH is NIL,
   formatted output stays buffered in FMT until full (or FINISH-FORMAT).
   Returns NIL on success, or :READ / :WRITE and an errno."
  (declare (type fmt fmt)
           (type fixnum in out isize)
           (type sb-sys:system-area-pointer ibuf)
           (optimize (speed 3) (safety 1)))
  (when (and flush-each (plusp (fmt-out-len fmt)))
    (let ((e (fmt-flush fmt out)))
      (when e (return-from format-stream (values :write e)))))
  (loop for n of-type fixnum = (%read in ibuf isize)
        do (cond
             ((> n 0)
              (loop with start of-type fixnum = 0
                    while (< start n)
                    do (setf start (format-block fmt ibuf start n -1))
                       (when (or flush-each (< start n))
                         (let ((e (fmt-flush fmt out)))
                           (when e
                             (return-from format-stream (values :write e)))))))
             ((= n 0) (return nil))
             (t (let ((e (errno)))
                  (unless (= e sb-posix:eintr)
                    (return (values :read e))))))))

(defun finish-format (fmt out)
  "Flushes any remaining output."
  (declare (type fmt fmt)
           (type fixnum out)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (fmt-pending-cr fmt)
    (setf (fmt-pending-cr fmt) nil)
    (setf (sb-sys:sap-ref-8 (fmt-out fmt) (fmt-out-len fmt)) 13)
    (incf (fmt-out-len fmt)))
  (fmt-flush fmt out))

;;; stream.cl ends here

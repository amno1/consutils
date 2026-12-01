;;; common.cl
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

;;; Foreign I/O bindings, atomic pipe/TTY line buffering, diagnostics,
;;; and quoting helpers for factor.

;;; Code:

(in-package :factor.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +exit-failure+ 1)
(defconstant +factor-pipe-buf+ 4096)

(defvar *invocation-name* "factor"
  "argv[0] as typed, which getopt-style diagnostics and usage use.")

;;; Atomic line-buffered output matching factor.c's lbuf_* for parallel runs
(declaim (type (simple-array (unsigned-byte 8) (*)) *lbuf*)
         (type fixnum *lbuf-len*))
(defvar *lbuf* (make-array (* 2 +factor-pipe-buf+)
                           :element-type '(unsigned-byte 8)))
(defvar *lbuf-len* 0)
(defvar *stdout-tty* nil)

(defun lbuf-flush ()
  (let ((n *lbuf-len*)
        (buf *lbuf*))
    (when (plusp n)
      (setf *lbuf-len* 0)
      (let ((err (write-all 1 buf 0 n *out-stream*)))
        (when err
          (diag-errno err "write error")
          (maybe-exit +exit-failure+))))))

(defun lbuf-half-flush ()
  (let* ((buf *lbuf*)
         (len *lbuf-len*)
         (nl (position 10 buf :end +factor-pipe-buf+ :from-end t))
         (prefix-size (if nl (1+ nl) +factor-pipe-buf+))
         (suffix-size (- len prefix-size)))
    (declare (type fixnum prefix-size suffix-size))
    (setf *lbuf-len* prefix-size)
    (lbuf-flush)
    (when (plusp suffix-size)
      (replace buf buf :start1 0 :start2 prefix-size :end2 len))
    (setf *lbuf-len* suffix-size)))

(defun lbuf-write-line (line)
  "Append LINE plus newline to *LBUF*, flushing on TTY or at +FACTOR-PIPE-BUF+."
  (with-cstrings (line)
    (let* ((n (length line))
           (buf *lbuf*)
           (cap (length buf))
           (pos *lbuf-len*))
      (declare (type fixnum n cap pos))
      (when (>= (+ pos n 1) cap)
        (lbuf-flush)
        (setf pos 0)
        (when (>= (1+ n) cap)
          (let ((err (write-string-fd 1 (concatenate 'string line
                                                     (string #\Newline)))))
            (when err
              (diag-errno err "write error")
              (maybe-exit +exit-failure+)))
          (return-from lbuf-write-line nil)))
      (dotimes (i n)
        (setf (aref buf (+ pos i)) (ldb (byte 8 0) (char-code (char line i)))))
      (let ((new-len (+ pos n 1)))
        (declare (type fixnum new-len))
        (setf (aref buf (+ pos n)) 10
              *lbuf-len* new-len)
        (cond
          (*stdout-tty* (lbuf-flush))
          ((>= new-len +factor-pipe-buf+) (lbuf-half-flush)))))))

;;; common.cl ends here

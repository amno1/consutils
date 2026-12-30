;;; api.cl -- print the last part of a descriptor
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

;;; tail prints the last N lines or bytes of an input, or all of it from line
;;; or byte N on.  TAIL-FD does that for one descriptor and DUMP copies what is
;;; added to it afterwards.  Both return :READ or :WRITE and the errno when a
;;; call fails.

;;; Code:

(in-package #:tail.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +buffer-size+ (* 64 1024))

;; A count this large stands for every count that GNU tail cannot hold either.
(defconstant +largest-count+ most-positive-fixnum)

;;; Reading and writing

(defun %copy (in out limit)
  "Copy at most LIMIT bytes from IN to OUT."
  (declare (type fixnum in out limit))
  (if (zerop limit)
      nil
      (multiple-value-bind (kind errno) (copy-descriptor in out limit)
        ;; An empty non-blocking pipe is no error.
        (if (and (eq kind :read) (eql errno sb-posix:eagain))
            nil
            (values kind errno)))))

(defun %dump-loop (in out limit sap before)
  "Do the work of DUMP, reading into SAP."
  (declare (type fixnum in out)
           (type index limit)
           (type sb-sys:system-area-pointer sap)
           (type (or null function) before))
  (loop with total of-type index = 0
        while (< total limit)
        for n of-type fixnum = (%read in sap (min +buffer-size+
                                                  (- limit total)))
        do (cond ((> n 0)
                  (when (and before (zerop total))
                    (funcall before))
                  (let ((failed (full-write out sap n)))
                    (when failed
                      (return (values total :write failed))))
                  (setf total (the index (+ total n))))
                 ((= n 0) (return (values total nil nil)))
                 ((= (errno) sb-posix:eintr))
                 ((= (errno) sb-posix:eagain)
                  (return (values total nil nil)))
                 (t (return (values total :read (errno)))))
        finally (return (values total nil nil))))

(defun dump (in out limit &optional before)
  "Copy what can be read from IN to OUT, at most LIMIT bytes.
BEFORE, if given, is called before the first byte is written.
Returns the number of bytes copied, then NIL, or :READ or :WRITE with
the errno."
  (declare (type fixnum in out)
           (type index limit)
           (type (or null function) before))
  ;; The buffer address and the errno are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sap (alloc-pages +buffer-size+)))
    (unwind-protect (%dump-loop in out limit sap before)
      (%free sap))))



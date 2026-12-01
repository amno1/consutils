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

;;; Small helpers: device+inode equality, `..^N` path construction,
;;; argv[0] basename.

;;; Code:

(in-package :pwd.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline st-dev st-ino))
(defun st-dev (stat)
  (values (the (unsigned-byte 62) (sb-posix:stat-dev stat))))

(defun st-ino (stat)
  (values (the (unsigned-byte 62) (sb-posix:stat-ino stat))))

(defun same-inode-p (st1 st2)
  "Return T iff ST1 and ST2 refer to the same device+inode."
  (and (= (st-dev st1) (st-dev st2))
       (= (st-ino st1) (st-ino st2))))

(defun root-stat ()
  "Return the STAT structure of \"/\"."
  (sb-posix:stat "/"))

(defun make-parent-path (n)
  "Return N '/'-separated \"..\" components, e.g. (NTH-PARENT 3) =>
   \"../../..\"."
  (declare (type (integer 0 100000) n))
  (if (zerop n)
      "."
      (with-output-to-string (out)
        (write-string ".." out)
        (loop repeat (1- n)
              do (write-string "/.." out)))))

;;; common.cl ends here

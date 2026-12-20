;;; api.cl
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

;;; Cutting the lines of an input read from a descriptor.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Inputs

(defconstant +input-size+ (* 256 1024)
  "How many bytes the first buffer for an input holds.")

(defstruct (reader (:copier nil)
                   (:constructor make-reader (fd)))
  "An input descriptor FD with the buffer it is read into. SAP points at the
buffer, which holds SIZE bytes. The first FILL bytes are data that was read, and
those from START on are not cut yet. PROBE is the offset up to which we know
there is no line delimiter after START. NL-BITS and DL-BITS hold the masks of
the block that is being cut."
  (fd 0 :type fixnum)
  (size +input-size+ :type fixnum)
  (sap (alloc-pages +input-size+) :type sb-sys:system-area-pointer)
  (fill 0 :type fixnum)
  (start 0 :type fixnum)
  (probe 0 :type fixnum)
  (nl-bits (make-array 0 :element-type '(unsigned-byte 64))
   :type (simple-array (unsigned-byte 64) (*)))
  (dl-bits (make-array 0 :element-type '(unsigned-byte 64))
   :type (simple-array (unsigned-byte 64) (*))))

(defun %cut-plain-lines (plan out reader)
  "Cut every complete line in READER one line at a time, and move START past
them."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  (loop with sap = (reader-sap reader)
        with fill of-type fixnum = (reader-fill reader)
        with line-delim = (cut-plan-line-delim plan)
        with start of-type fixnum = (reader-start reader)
        for nl of-type fixnum = (find-byte sap start fill line-delim)
        while (>= nl 0)
        do (%put-line plan out sap start nl)
           (setf start (1+ nl))
        finally (setf (reader-start reader) start)))

(defun %ensure-masks (reader n)
  "Make NL-BITS and DL-BITS of READER big enough for the masks of N bytes."
  (declare (type reader reader)
           (type fixnum n))
  (let ((words (ceiling n 64)))
    (when (< (length (reader-nl-bits reader)) words)
      (setf (reader-nl-bits reader)
            (make-array words :element-type '(unsigned-byte 64))
            (reader-dl-bits reader)
            (make-array words :element-type '(unsigned-byte 64))))))

(defun %cut-scanned-lines (plan out reader)
  "Cut every complete line in READER and move START past them. The delimiters
are found from bit masks, a whole block at a time."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  ;; The pointer gets boxed when it is passed to a function that is not inline.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((sap (reader-sap reader))
         (start (reader-start reader))
         (last (find-last-byte sap (max start (reader-probe reader))
                               (reader-fill reader)
                               (cut-plan-line-delim plan))))
    (declare (type fixnum start last))
    (cond
      ((< last 0)
       (setf (reader-probe reader) (reader-fill reader)))
      (t
       (let ((n (- (1+ last) start))
             (region (sb-sys:sap+ sap start)))
         (declare (type fixnum n))
         (%ensure-masks reader n)
         (fill-masks region n (cut-plan-line-delim plan) (cut-plan-delim plan)
                     (reader-nl-bits reader) (reader-dl-bits reader))
         (walk-region plan out region n
                      (reader-nl-bits reader) (reader-dl-bits reader))
         (setf (reader-start reader) (1+ last)
               (reader-probe reader) (reader-fill reader)))))))

(defun %cut-complete-lines (plan out reader)
  "Cut every complete line in READER and move START past them. This uses the bit
masks if PLAN has a scanner, and goes line by line if not."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  (if (cut-plan-scanner plan)
      (%cut-scanned-lines plan out reader)
      (%cut-plain-lines plan out reader)))

(declaim (inline eq-sap))
(defun eq-sap (a b)
  "True if A and B point to the same address."
  (= (sb-sys:sap-int a) (sb-sys:sap-int b)))

(defun %make-room (reader)
  "Make room in READER for a read. The last line, which is not complete, moves
to the start of the buffer, or into a bigger buffer if it fills the whole one."
  (declare (type reader reader))
  (let* ((kept (- (reader-fill reader) (reader-start reader)))
         (size (if (= kept (reader-size reader))
                   (* 2 (reader-size reader))
                   (reader-size reader)))
         (sap (if (= size (reader-size reader))
                  (reader-sap reader)
                  (alloc-pages size))))
    (declare (type fixnum kept size))
    (%memmove sap (sb-sys:sap+ (reader-sap reader) (reader-start reader)) kept)
    (unless (eq-sap sap (reader-sap reader))
      (%free (reader-sap reader)))
    (setf (reader-sap reader) sap
          (reader-size reader) size
          (reader-fill reader) kept
          (reader-start reader) 0
          (reader-probe reader) kept)))

(defun %read-more (reader)
  "Read more into READER. Returns the number of bytes read, 0 at the end of the
input, or minus the errno if the read failed."
  (declare (type reader reader))
  (loop
    for n of-type fixnum
      = (%read (reader-fd reader)
               (sb-sys:sap+ (reader-sap reader) (reader-fill reader))
               (- (reader-size reader) (reader-fill reader)))
    do
    (cond ((>= n 0)
           (incf (reader-fill reader) n)
           (return n))
          ((/= (errno) sb-posix:eintr)
           (return (- (errno)))))))

(defun cut-fd (plan fd out)
  "Cut the lines of the descriptor FD to OUT, as PLAN says. Returns NIL when the
whole input was read, or the errno of a read that failed."
  (declare (type cut-plan plan)
           (type fixnum fd)
           (type outbuf out))
  (let ((reader (make-reader fd)))
    (unwind-protect
         (loop
           for n of-type fixnum = (%read-more reader) do
           (cond
             ((< n 0) (return (- n)))
             ((= n 0)
              (when (< (reader-start reader) (reader-fill reader))
                (%put-line plan out (reader-sap reader) (reader-start reader)
                           (reader-fill reader)))
              (return nil))
             (t (%cut-complete-lines plan out reader)
                (when (= (reader-fill reader) (reader-size reader))
                  (%make-room reader)))))
      (%free (reader-sap reader)))))

;;; api.cl ends here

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

;;; Cutting lines: the selected bytes or fields of each line of an input.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (cut-plan (:copier nil))
  "What to cut.  RANGES is a vector of LO, HI, LO, HI, and so on, sorted and
from 1, of the bytes, or with FIELDS-P of the fields, that are written.  DELIM
ends a field in the input, and OUT-DELIM, bytes or NIL, is written between
ranges of bytes or between fields, and a plan for fields has one.  With
SUPPRESS a line without DELIM is not written.  LINE-DELIM ends a line.  If
WHITESPACE is :UNTRIMMED or :TRIMMED, a run of blanks ends a field instead of
DELIM, and :TRIMMED ignores the blanks at both ends of a line."
  (ranges (make-array 0 :element-type 'fixnum)
   :type (simple-array fixnum (*)))
  (fields-p nil :type boolean)
  (delim 9 :type (unsigned-byte 8))
  (out-delim nil :type (or null (simple-array (unsigned-byte 8) (*))))
  (suppress nil :type boolean)
  (line-delim 10 :type (unsigned-byte 8))
  (whitespace nil :type (member nil :untrimmed :trimmed)))

;;; Bytes

(defun %put-selected-bytes (plan out sap start end)
  "Write the selected bytes of the line SAP[START..END)."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (loop with ranges = (cut-plan-ranges plan)
        with out-delim = (cut-plan-out-delim plan)
        with len of-type fixnum = (- end start)
        with printed = nil
        for i of-type fixnum from 0 below (length ranges) by 2
        for lo of-type fixnum = (aref ranges i)
        while (<= lo len)
        do (when (and printed out-delim)
             (outbuf-put-octets out out-delim))
           (outbuf-put-span out sap (the fixnum (+ start lo -1))
                            (the fixnum (+ start (min (aref ranges (1+ i))
                                                      len))))
           (setf printed t)))

;;; Blanks

(declaim (inline %find-blank))
(defun %find-blank (sap start end)
  "The offset of the first space or tab in SAP[START..END), or -1."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (loop for i of-type fixnum from start below end
        for byte = (sb-sys:sap-ref-8 sap i)
        when (or (= byte 32) (= byte 9))
          do (return i)
        finally (return -1)))

(declaim (inline %skip-blanks))
(defun %skip-blanks (sap start end)
  "The offset of the first byte of SAP[START..END) that is not a space or a
tab, or END."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (loop for i of-type fixnum from start below end
        for byte = (sb-sys:sap-ref-8 sap i)
        unless (or (= byte 32) (= byte 9))
          do (return i)
        finally (return end)))

(declaim (inline %trim-line))
(defun %trim-line (sap start end)
  "The start and the end of the line SAP[START..END) without the blanks at
both of its ends."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((first (%skip-blanks sap start end)))
    (declare (type fixnum first))
    (loop for last of-type fixnum downfrom end above first
          for byte = (sb-sys:sap-ref-8 sap (1- last))
          unless (or (= byte 32) (= byte 9))
            do (return (values first last))
          finally (return (values first first)))))

(declaim (inline %next-delimiter))
(defun %next-delimiter (plan sap start end)
  "The offset of the next delimiter of PLAN in SAP[START..END), or -1."
  (declare (type cut-plan plan)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (if (cut-plan-whitespace plan)
      (%find-blank sap start end)
      (find-byte sap start end (cut-plan-delim plan))))

(declaim (inline %after-delimiter))
(defun %after-delimiter (plan sap delimiter end)
  "Where the next field begins, given the DELIMITER found at that offset.  A
run of blanks is one delimiter."
  (declare (type cut-plan plan)
           (type sb-sys:system-area-pointer sap)
           (type fixnum delimiter end))
  (if (cut-plan-whitespace plan)
      (%skip-blanks sap delimiter end)
      (1+ delimiter)))

;;; Fields

(defun %field-selected-p (ranges index range)
  "Whether field INDEX is in RANGES, with RANGE the position in the vector
where the search starts.  Return that and the position to go on from."
  (declare (type (simple-array fixnum (*)) ranges)
           (type fixnum index range))
  (loop while (and (< range (length ranges))
                   (< (aref ranges (1+ range)) index))
        do (incf range 2)
        finally (return (values (and (< range (length ranges))
                                     (<= (aref ranges range) index))
                                range))))

(defun %put-selected-fields (plan out sap start end)
  "Write the selected fields of the line SAP[START..END), which has a
delimiter, with the output delimiter between them."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (loop with ranges = (cut-plan-ranges plan)
        with out-delim = (the (simple-array (unsigned-byte 8) (*))
                             (cut-plan-out-delim plan))
        with field-start of-type fixnum = start
        with range of-type fixnum = 0
        with printed = nil
        for index of-type fixnum from 1
        for next of-type fixnum = (%next-delimiter plan sap field-start end)
        for field-end of-type fixnum = (if (< next 0) end next)
        do (multiple-value-bind (selected where)
               (%field-selected-p ranges index range)
             (setf range where)
             (when selected
               (when printed
                 (outbuf-put-octets out out-delim))
               (outbuf-put-span out sap field-start field-end)
               (setf printed t)))
        until (or (< next 0) (>= range (length ranges)))
        do (setf field-start (%after-delimiter plan sap next end))))

(defun %put-line (plan out sap start end)
  "Write the selected parts of the line SAP[START..END), and its end.  Write
nothing for a line without a delimiter if the plan suppresses those."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (when (eq (cut-plan-whitespace plan) :trimmed)
    (multiple-value-setq (start end) (%trim-line sap start end)))
  (cond
    ((not (cut-plan-fields-p plan))
     (%put-selected-bytes plan out sap start end))
    ((< (%next-delimiter plan sap start end) 0)
     (when (cut-plan-suppress plan)
       (return-from %put-line nil))
     (outbuf-put-span out sap start end))
    (t (%put-selected-fields plan out sap start end)))
  (outbuf-put-byte out (cut-plan-line-delim plan)))

;;; Inputs

(defconstant +input-size+ (* 256 1024)
  "The first size of the buffer that an input is read into.")

(defstruct (reader (:copier nil)
                   (:constructor make-reader (fd)))
  "An input FD and the buffer it is read into: the bytes at SAP up to FILL are
read, and those from START on are not cut yet."
  (fd 0 :type fixnum)
  (size +input-size+ :type fixnum)
  (sap (alloc-pages +input-size+) :type sb-sys:system-area-pointer)
  (fill 0 :type fixnum)
  (start 0 :type fixnum))

(defun %cut-complete-lines (plan out reader)
  "Cut the lines in READER that are complete, and move START past them."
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

(declaim (inline eq-sap))
(defun eq-sap (a b)
  "True if the pointers A and B are the same."
  (= (sb-sys:sap-int a) (sb-sys:sap-int b)))

(defun %make-room (reader)
  "Make room to read more into READER: move the line that is not complete to
the start of the buffer, or if that fills the buffer, into a larger one."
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
          (reader-start reader) 0)))

(defun %read-more (reader)
  "Read into READER.  Return the bytes read, 0 at the end, or the negative of
the errno of a failed read."
  (declare (type reader reader))
  (loop
    (let ((n (%read (reader-fd reader)
                    (sb-sys:sap+ (reader-sap reader) (reader-fill reader))
                    (- (reader-size reader) (reader-fill reader)))))
      (declare (type fixnum n))
      (cond ((>= n 0)
             (incf (reader-fill reader) n)
             (return n))
            ((/= (errno) sb-posix:eintr)
             (return (- (errno))))))))

(defun cut-fd (plan fd out)
  "Cut the lines of the descriptor FD, as PLAN says, to OUT.  Return NIL at the
end of the input, or the errno of a failed read."
  (declare (type cut-plan plan)
           (type fixnum fd)
           (type outbuf out))
  (let ((reader (make-reader fd)))
    (unwind-protect
         (loop
           (let ((n (%read-more reader)))
             (declare (type fixnum n))
             (cond
               ((< n 0) (return (- n)))
               ((= n 0)
                (when (< (reader-start reader) (reader-fill reader))
                  (%put-line plan out (reader-sap reader) (reader-start reader)
                             (reader-fill reader)))
                (return nil))
               (t (%cut-complete-lines plan out reader)
                  (when (= (reader-fill reader) (reader-size reader))
                    (%make-room reader))))))
      (%free (reader-sap reader)))))

;;; api.cl ends here

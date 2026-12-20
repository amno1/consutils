;;; plan.cl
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

;;; What to cut, and cutting one line: the selected bytes or fields.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (cut-plan (:copier nil))
  "What to cut. RANGES holds the LO and HI of each range one after the other,
sorted and counting from 1. They are bytes, or fields if FIELDS-P. DELIM is the
byte that ends a field in the input. OUT-DELIM, bytes or NIL, goes between
ranges of bytes and between fields, and a plan for fields needs one. With
SUPPRESS a line without DELIM is not written. LINE-DELIM ends a line. WHITESPACE
:UNTRIMMED or :TRIMMED means a run of blanks ends a field instead of DELIM, and
:TRIMMED also ignores the blanks at both ends of a line. SCANNER means the
fields are found from bit masks, which only works for fields, with a DELIM that
is not LINE-DELIM, and no WHITESPACE. MERGE means OUT-DELIM is DELIM, so
selected fields that follow each other are written as one span."
  (ranges (make-array 0 :element-type 'fixnum)
   :type (simple-array fixnum (*)))
  (fields-p nil :type boolean)
  (delim 9 :type (unsigned-byte 8))
  (out-delim nil :type (or null (simple-array (unsigned-byte 8) (*))))
  (suppress nil :type boolean)
  (line-delim 10 :type (unsigned-byte 8))
  (whitespace nil :type (member nil :untrimmed :trimmed))
  (scanner nil :type boolean)
  (merge nil :type boolean))

;;; Bytes

(defun %put-selected-bytes (plan out sap start end)
  "Write the selected bytes of the line SAP[START..END), with OUT-DELIM between
the ranges."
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

(declaim (inline %blank-p))
(defun %blank-p (byte)
  "True if BYTE is a space or a tab."
  (declare (type (unsigned-byte 8) byte))
  (or (= byte 32) (= byte 9)))

(declaim (inline %find-blank))
(defun %find-blank (sap start end)
  "The offset of the first space or tab in SAP[START..END), or -1."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (loop for i of-type fixnum from start below end
        when (%blank-p (sb-sys:sap-ref-8 sap i))
          do (return i)
        finally (return -1)))

(declaim (inline %skip-blanks))
(defun %skip-blanks (sap start end)
  "The offset of the first byte in SAP[START..END) that is not a space or tab,
or END if there is none."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (loop for i of-type fixnum from start below end
        unless (%blank-p (sb-sys:sap-ref-8 sap i))
          do (return i)
        finally (return end)))

(declaim (inline %trim-line))
(defun %trim-line (sap start end)
  "The start and the end of the line SAP[START..END) with the blanks at both
ends cut off."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((first (%skip-blanks sap start end)))
    (declare (type fixnum first))
    (loop for last of-type fixnum downfrom end above first
          unless (%blank-p (sb-sys:sap-ref-8 sap (1- last)))
            do (return (values first last))
          finally (return (values first first)))))

(declaim (inline %next-delimiter))
(defun %next-delimiter (plan sap start end)
  "The offset of the next field delimiter in SAP[START..END), or -1. For a plan
with WHITESPACE that is the next blank."
  (declare (type cut-plan plan)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (if (cut-plan-whitespace plan)
      (%find-blank sap start end)
      (find-byte sap start end (cut-plan-delim plan))))

(declaim (inline %after-delimiter))
(defun %after-delimiter (plan sap delimiter end)
  "Where the next field starts when a delimiter is at DELIMITER. A run of blanks
counts as one delimiter."
  (declare (type cut-plan plan)
           (type sb-sys:system-area-pointer sap)
           (type fixnum delimiter end))
  (if (cut-plan-whitespace plan)
      (%skip-blanks sap delimiter end)
      (1+ delimiter)))

;;; Fields

(declaim (inline %field-selected-p))
(defun %field-selected-p (ranges index range)
  "True if field INDEX is selected by RANGES. RANGE is the place in the vector
to start looking from. Returns that, and the place to start from for the next
field."
  (declare (type (simple-array fixnum (*)) ranges)
           (type fixnum index range))
  (loop while (and (< range (length ranges))
                   (< (aref ranges (1+ range)) index))
        do (incf range 2)
        finally (return (values (and (< range (length ranges))
                                     (<= (aref ranges range) index))
                                range))))

(defun %put-selected-fields (plan out sap start end first-delim)
  "Write the selected fields of the line SAP[START..END), whose first delimiter
is at FIRST-DELIM, with the output delimiter between them."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end first-delim))
  (let* ((ranges (cut-plan-ranges plan))
         (size (length ranges)))
    (declare (type fixnum size))
    (when (zerop size)
      (return-from %put-selected-fields nil))
    (loop with out-delim = (the (simple-array (unsigned-byte 8) (*))
                             (cut-plan-out-delim plan))
          with merge = (cut-plan-merge plan)
          with max-field of-type fixnum = (aref ranges (1- size))
          with field-start of-type fixnum = start
          with next of-type fixnum = first-delim
          with range of-type fixnum = 0
          with printed = nil
          for index of-type fixnum from 1
          for field-end of-type fixnum = (if (< next 0) end next)
          do (multiple-value-bind (selected where)
                 (%field-selected-p ranges index range)
               (setf range where)
               (when selected
                 (when printed
                   (outbuf-put-octets out out-delim))
                 (when (and merge (= (aref ranges (1+ range)) +open-end+))
                   (outbuf-put-span out sap field-start end)
                   (return nil))
                 (outbuf-put-span out sap field-start field-end)
                 (setf printed t)))
          until (or (< next 0) (>= index max-field))
          do (setf field-start (%after-delimiter plan sap next end)
                   next (%next-delimiter plan sap field-start end)))))

(defun %put-line (plan out sap start end)
  "Write the selected parts of the line SAP[START..END), then the line
delimiter. A line without a field delimiter is written whole, or not at all if
the plan suppresses those."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (when (eq (cut-plan-whitespace plan) :trimmed)
    (multiple-value-setq (start end) (%trim-line sap start end)))
  (cond
    ((not (cut-plan-fields-p plan))
     (%put-selected-bytes plan out sap start end))
    (t
     (let ((first-delim (%next-delimiter plan sap start end)))
       (declare (type fixnum first-delim))
       (cond
         ((< first-delim 0)
          (when (cut-plan-suppress plan)
            (return-from %put-line nil))
          (outbuf-put-span out sap start end))
         (t (%put-selected-fields plan out sap start end first-delim))))))
  (outbuf-put-byte out (cut-plan-line-delim plan)))

;;; plan.cl ends here

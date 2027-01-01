;;; record.cl -- cutting fields when the delimiter is the line delimiter
;;; Copyright (C) 2027  Arthur Miller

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

;;; With -d set to the newline (or to NUL with -z) the whole input is one
;;; record and its lines are the fields.  A delimiter at the very end of the
;;; input ends the record, so it does not separate two fields.  That is why a
;;; delimiter that ends a read is held back until the next read.
;;;
;;; The first field is also held back when we cannot yet tell what to do with
;;; it.  With -s it is only written if a delimiter follows it.  Without -s and
;;; not selected, it is only written if no delimiter follows it.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (record (:copier nil)
                   (:constructor %make-record (plan out)))
  "Where the cutting of one record stands."
  (plan (make-cut-plan) :type cut-plan)
  (out (make-outbuf) :type outbuf)
  (field 1 :type fixnum)
  (range 0 :type fixnum)
  ;; The current field is selected.
  (selected nil :type boolean)
  ;; A field was written, so the next one needs the output delimiter first.
  (found nil :type boolean)
  ;; The first field is being collected in HELD and not written yet.
  (hold nil :type boolean)
  (held (make-array 0 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)))
  (held-length 0 :type fixnum)
  ;; A delimiter ended the last read.
  (pending nil :type boolean)
  (seen nil :type boolean))

(defun %one-record-p (plan)
  "True if the field delimiter of PLAN is also its line delimiter."
  (declare (type cut-plan plan))
  (and (cut-plan-fields-p plan)
       (null (cut-plan-whitespace plan))
       (null (cut-plan-delim-bytes plan))
       (= (cut-plan-delim plan) (cut-plan-line-delim plan))))

(defun %record-begin-write (record)
  "Write the output delimiter of RECORD if a field was written before."
  (declare (type record record))
  (when (record-found record)
    (outbuf-put-octets (record-out record)
                       (the (simple-array (unsigned-byte 8) (*))
                            (cut-plan-out-delim (record-plan record)))))
  (setf (record-found record) t))

(defun %record-open-field (record)
  "Find out if the current field of RECORD is selected, and start writing it."
  (declare (type record record))
  (multiple-value-bind (selected range)
      (%field-selected-p (cut-plan-ranges (record-plan record))
                         (record-field record)
                         (record-range record))
    (setf (record-selected record) (not (null selected))
          (record-range record) range)
    ;; When nothing at all is selected there is nothing to hold back.
    (when (= (record-field record) 1)
      (setf (record-hold record)
            (and (not (%record-done-p record))
                 (eq (cut-plan-suppress (record-plan record))
                     (record-selected record)))))
    (when (and selected (not (record-hold record)))
      (%record-begin-write record))))

(defun %open-record (plan out)
  "Return the record that cuts to OUT as PLAN says, at its first field."
  (declare (type cut-plan plan)
           (type outbuf out))
  (let ((record (%make-record plan out)))
    (%record-open-field record)
    record))

(defun %record-hold-span (record sap start end)
  "Add SAP[START..END) to the first field that RECORD holds back."
  (declare (type record record)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let* ((length (record-held-length record))
         (needed (the fixnum (+ length (the fixnum (- end start))))))
    (when (> needed (length (record-held record)))
      (let ((larger (make-array (max needed (* 2 length) 64)
                                :element-type '(unsigned-byte 8))))
        (replace larger (record-held record) :end2 length)
        (setf (record-held record) larger)))
    (sb-kernel:copy-ub8-from-system-area
     sap start (record-held record) length (- end start))
    (setf (record-held-length record) needed)))

(declaim (inline %record-content))
(defun %record-content (record sap start end)
  "SAP[START..END) is a part of the current field of RECORD."
  (declare (type record record)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (cond ((record-hold record)
         (with-boxing (%record-hold-span record sap start end)))
        ((record-selected record)
         (outbuf-put-span (record-out record) sap start end))))

(defun %record-put-held (record)
  "Write the first field that RECORD held back."
  (declare (type record record))
  (outbuf-put-octets (record-out record)
                     (subseq (record-held record) 0
                             (record-held-length record))))

(defun %record-next-field (record)
  "A delimiter ended the current field of RECORD, so start the next one."
  (declare (type record record))
  (when (record-hold record)
    (setf (record-hold record) nil)
    (when (record-selected record)
      (%record-begin-write record)
      (%record-put-held record)))
  (incf (record-field record))
  (%record-open-field record))

(defun %record-done-p (record)
  "True if no field of RECORD from the current one on is selected."
  (declare (type record record))
  (>= (record-range record)
      (length (cut-plan-ranges (record-plan record)))))

(declaim (inline %record-chunk))
(defun %record-chunk (record sap length)
  "Cut the next LENGTH bytes of the input of RECORD, which are at SAP."
  (declare (type record record)
           (type sb-sys:system-area-pointer sap)
           (type fixnum length))
  (when (record-pending record)
    (setf (record-pending record) nil)
    (%record-next-field record))
  (setf (record-seen record) t)
  (loop with delim = (cut-plan-line-delim (record-plan record))
        with start of-type fixnum = 0
        for at of-type fixnum = (find-byte sap start length delim)
        while (and (>= at 0) (not (%record-done-p record)))
        do (%record-content record sap start at)
           (setf start (1+ at))
           (if (= start length)
               (setf (record-pending record) t)
               (%record-next-field record))
        finally (%record-content record sap start length)))

(defun %record-finish (record)
  "The input of RECORD has ended, so write what is left of it."
  (declare (type record record))
  (let ((out (record-out record))
        (delim (cut-plan-line-delim (record-plan record)))
        (suppress (cut-plan-suppress (record-plan record))))
    (cond
      ((not (record-seen record)))
      ((not (record-hold record))
       (when (or (record-found record)
                 (> (record-field record) 1)
                 (not suppress))
         (outbuf-put-byte out delim)))
      ;; Only the first field was seen, and it is held back.
      ((record-pending record)
       (when (record-selected record)
         (%record-put-held record))
       (when (or (record-selected record) (not suppress))
         (outbuf-put-byte out delim)))
      ((not suppress)
       (%record-put-held record)
       (outbuf-put-byte out delim)))))

(defun %feed-record (record reader)
  "Cut what READER reads as parts of RECORD. Returns a read errno, or NIL."
  (declare (type record record)
           (type reader reader))
  (loop for n of-type fixnum = (progn (setf (reader-fill reader) 0)
                                      (%read-more reader))
        while (> n 0)
        do (with-boxing (%record-chunk record (reader-sap reader) n))
        until (or (outbuf-error (record-out record))
                  (%record-done-p record))
        finally (return (and (< n 0) (the fixnum (- n))))))

(defun %cut-record-fd (plan fd out)
  "Cut descriptor FD to OUT as one record. Returns a read errno, or NIL."
  (declare (type cut-plan plan)
           (type fixnum fd)
           (type outbuf out))
  (let ((reader (make-reader fd))
        (record (%open-record plan out)))
    (unwind-protect
         (let ((errno (%feed-record record reader)))
           (unless errno
             (%record-finish record))
           errno)
      (%free (reader-sap reader)))))

(defun %cut-record (plan out sap length)
  "Cut the LENGTH bytes at SAP to OUT as one record."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum length))
  (let ((record (%open-record plan out)))
    (%record-chunk record sap length)
    (%record-finish record)))

;;; record.cl ends here

;;; walk.cl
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

;;; Cutting the fields of the lines in a block of bytes, using the masks of
;;; where the field delimiters and the line delimiters are.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (walk (:copier nil))
  "The current position in a line during a walk over a block.  LINE-START and
FIELD-START are the offsets where the line and the current field begin.  INDEX
is the number of the current field, from 1, and RANGE is the place in the
ranges of the plan to look it up from.  PRINTED is true once something of the
line is written, and DELIMITED once the line has a field delimiter.  DONE is
true once no field that is left in the line can be selected.  The
selected fields that are held back, not written yet, are the bytes from
PENDING-START to PENDING-END; PENDING-INDEX is the number of the last of them,
or 0 if there are none."
  (line-start 0 :type fixnum)
  (field-start 0 :type fixnum)
  (index 1 :type fixnum)
  (range 0 :type fixnum)
  (printed nil :type boolean)
  (delimited nil :type boolean)
  (done nil :type boolean)
  (pending-start 0 :type fixnum)
  (pending-end 0 :type fixnum)
  (pending-index 0 :type fixnum))

(declaim (inline %flush-pending))
(defun %flush-pending (plan out walk sap)
  "Write the selected fields that WALK is holding back."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap))
  (when (plusp (walk-pending-index walk))
    (when (walk-printed walk)
      (outbuf-put-octets out (the (simple-array (unsigned-byte 8) (*))
                                  (cut-plan-out-delim plan))))
    (outbuf-put-span out sap (walk-pending-start walk) (walk-pending-end walk))
    (setf (walk-printed walk) t
          (walk-pending-index walk) 0)))

(declaim (inline %emit-field))
(defun %emit-field (plan out walk sap end)
  "If the plan selects the field that WALK is in, which ends at END, hold it
back to be written. A field that follows the held-back ones joins them as one
span when the plan allows it. Otherwise the held-back ones are written first."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum end))
  (multiple-value-bind (selected where)
      (%field-selected-p (cut-plan-ranges plan) (walk-index walk)
                         (walk-range walk))
    (declare (type fixnum where))
    (setf (walk-range walk) where)
    (when selected
      ;; A field right after a held-back one makes one span with it, delimiter
      ;; included, when the plan writes that same delimiter there.
      (unless (and (cut-plan-merge plan)
                   (plusp (walk-pending-index walk))
                   (= (walk-pending-index walk) (1- (walk-index walk))))
        (%flush-pending plan out walk sap)
        (setf (walk-pending-start walk) (walk-field-start walk)))
      (setf (walk-pending-end walk) end
            (walk-pending-index walk) (walk-index walk)))))

(declaim (inline %end-field))
(defun %end-field (plan out walk sap position)
  "Handle the field delimiter at POSITION."
  (declare (type fixnum position))
  (setf (walk-delimited walk) t)
  (%emit-field plan out walk sap position)
  (setf (walk-field-start walk) (1+ position))
  (incf (walk-index walk)))

(declaim (inline %end-line))
(defun %end-line (plan out walk sap position)
  "Handle the line delimiter at POSITION. A line with a field delimiter gets its
last field and the line delimiter written. One without is written whole, unless
the plan suppresses those. Then a new line starts."
  (declare (type cut-plan plan)
           (type fixnum position))
  (cond
    ((walk-delimited walk)
     (unless (walk-done walk)
       (%emit-field plan out walk sap position))
     (%flush-pending plan out walk sap)
     (outbuf-put-byte out (cut-plan-line-delim plan)))
    ((not (cut-plan-suppress plan))
     (outbuf-put-span out sap (walk-line-start walk) position)
     (outbuf-put-byte out (cut-plan-line-delim plan))))
  (setf (walk-line-start walk) (1+ position)
        (walk-field-start walk) (1+ position)
        (walk-index walk) 1
        (walk-range walk) 0
        (walk-printed walk) nil
        (walk-delimited walk) nil
        (walk-done walk) nil))

(declaim (inline %fields-done-p))
(defun %fields-done-p (plan walk)
  "True if the plan selects no field from the one that WALK is at on.  That is
so when the ranges are used up, or the one that is left is the last and ends
before this field."
  (declare (type cut-plan plan)
           (type walk walk))
  (let* ((ranges (cut-plan-ranges plan))
         (range (walk-range walk))
         (size (length ranges)))
    (declare (type fixnum range size))
    (or (>= range size)
        (and (>= (+ range 2) size)
             (< (aref ranges (1+ range)) (walk-index walk))))))

(declaim (inline %walk-word))
(defun %walk-word (plan out walk sap base nl dl)
  "Handle the delimiters in the 64 bytes from BASE on. NL and DL are the masks
of the line delimiters and of the field delimiters. Once a line has no more
selected fields, its field delimiters are skipped."
  (declare (type fixnum base)
           (type (unsigned-byte 64) nl dl))
  (loop with all of-type (unsigned-byte 64) = (logior nl dl)
        with events of-type (unsigned-byte 64) = (if (walk-done walk) nl all)
        until (zerop events)
        do (let* ((low (logand events (ldb (byte 64 0) (- events))))
                  (bit (1- (integer-length low))))
             (declare (type (unsigned-byte 64) low)
                      (type (integer -1 63) bit))
             (setf events (logand events (1- events)))
             (cond
               ((logtest low nl)
                (%end-line plan out walk sap (+ base bit))
                (setf events (logandc2 all (logior low (1- low)))))
               (t
                (%end-field plan out walk sap (+ base bit))
                (when (%fields-done-p plan walk)
                  (setf (walk-done walk) t
                        events (logand events nl))))))))

(defun walk-region (plan out sap n nl-bits dl-bits)
  "Cut the N bytes at SAP, which end with a line delimiter, using the masks
NL-BITS and DL-BITS that FILL-MASKS made for them."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum n)
           (type (simple-array (unsigned-byte 64) (*)) nl-bits dl-bits))
  (loop with walk = (make-walk)
        for word of-type fixnum from 0 below (ceiling n 64)
        do (%walk-word plan out walk sap (ash word 6)
                       (aref nl-bits word) (aref dl-bits word))))

;;; walk.cl ends here

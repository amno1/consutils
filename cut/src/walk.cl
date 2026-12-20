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

;;; Writing without a check that there is room.  The walk makes room for a
;;; whole block of bytes before it starts on it, so that none of this has to
;;; call anything.

(declaim (inline %put-byte-inline))
(defun %put-byte-inline (out byte)
  "Add BYTE to OUT, which has room for it."
  (declare (type outbuf out)
           (type (unsigned-byte 8) byte))
  (setf (sb-sys:sap-ref-8 (outbuf-sap out) (outbuf-fill out)) byte)
  (incf (outbuf-fill out)))

(declaim (inline %put-span-inline))
(defun %put-span-inline (out sap start end)
  "Add the bytes SAP[START..END) to OUT, which has room for them."
  (declare (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (%copy-inline sap start (outbuf-sap out) (outbuf-fill out) (- end start))
  (incf (outbuf-fill out) (- end start)))

(declaim (inline %put-octets-inline))
(defun %put-octets-inline (out octets)
  "Add the bytes in the vector OCTETS to OUT, which has room for them."
  (declare (type outbuf out)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (loop for byte across octets
        do (%put-byte-inline out byte)))

(declaim (inline %flush-pending))
(defun %flush-pending (plan out walk sap)
  "Write the selected fields that WALK is holding back."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap))
  (when (plusp (walk-pending-index walk))
    (when (walk-printed walk)
      (%put-octets-inline out (the (simple-array (unsigned-byte 8) (*))
                                   (cut-plan-out-delim plan))))
    (%put-span-inline out sap (walk-pending-start walk)
                      (walk-pending-end walk))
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
     (%put-byte-inline out (cut-plan-line-delim plan)))
    ((not (cut-plan-suppress plan))
     (%put-span-inline out sap (walk-line-start walk) position)
     (%put-byte-inline out (cut-plan-line-delim plan))))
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

(declaim (inline %block-need))
(defun %block-need (plan walk base)
  "How many bytes the walk may write while it handles the 64 bytes from BASE
on, which is more than it does.  It writes only what is in the line it is in
and the ones after it, and a delimiter of the line makes at most as many bytes
as the output delimiter has."
  (declare (type cut-plan plan)
           (type walk walk)
           (type fixnum base))
  (let ((out-delim (cut-plan-out-delim plan)))
    (declare (type (simple-array (unsigned-byte 8) (*)) out-delim))
    (1+ (* (the (unsigned-byte 40) (- (+ base 64) (walk-line-start walk)))
           (the (unsigned-byte 20) (max 1 (length out-delim)))))))

(defun %walk-words (plan out walk sap words nl-bits dl-bits first)
  "Handle the delimiters of the words of the masks from the word FIRST on.
Returns the number of the word it stopped at, and how many bytes of room the
output needs before it can go on.  It stops before a word if OUT has no room
for what that word may write, and at the end it returns WORDS.  It makes no
call, so that the compiler can use all the registers."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum words first)
           (type (simple-array (unsigned-byte 64) (*)) nl-bits dl-bits)
           ;; Let the compiler use the registers of NIL and of the thread, if
           ;; this SBCL can free them.
           #+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
           (sb-ext:unpin-nil)
           #+#.(cl:if (cl:find-symbol "UNPIN-THREAD" "SB-EXT") '(and) '(or))
           (sb-ext:unpin-thread))
  (loop for word of-type fixnum from first below words
        for base of-type fixnum = (ash word 6)
        for need of-type fixnum = (%block-need plan walk base)
        do (when (> need (- (outbuf-size out) (outbuf-fill out)))
             (return-from %walk-words (values word need)))
           (%walk-word plan out walk sap base
                       (aref nl-bits word) (aref dl-bits word))
        finally (return (values words 0))))

(defun walk-region (plan out sap n nl-bits dl-bits)
  "Cut the N bytes at SAP, which end with a line delimiter, using the masks
NL-BITS and DL-BITS that FILL-MASKS made for them."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum n)
           (type (simple-array (unsigned-byte 64) (*)) nl-bits dl-bits))
  (loop with walk = (make-walk)
        with words of-type fixnum = (ceiling n 64)
        with word of-type fixnum = 0
        while (< word words)
        do (multiple-value-bind (stopped need)
               (%walk-words plan out walk sap words nl-bits dl-bits word)
             (declare (type fixnum stopped need))
             (setf word stopped)
             (when (< word words)
               (outbuf-reserve out need)))))

;;; walk.cl ends here

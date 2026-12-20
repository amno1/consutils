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
true once no field that is left in the line can be selected (or when OPEN is
true and the rest of the line is emitted verbatim).  The selected fields that
are held back, not written yet, are the bytes from PENDING-START to
PENDING-END; PENDING-INDEX is the number of the last of them, or 0 if there are
none."
  (line-start 0 :type fixnum)
  (field-start 0 :type fixnum)
  (index 1 :type fixnum)
  (range 0 :type fixnum)
  (printed nil :type boolean)
  (delimited nil :type boolean)
  (done nil :type boolean)
  (open nil :type boolean)
  (pending-start 0 :type fixnum)
  (pending-end 0 :type fixnum)
  (pending-index 0 :type fixnum))

(declaim (inline %flush-pending))
(defun %flush-pending (walk sap out-sap out-fill out-delim)
  "Write the selected fields that WALK is holding back and return the new
OUT-FILL."
  (declare (type walk walk)
           (type sb-sys:system-area-pointer sap out-sap)
           (type fixnum out-fill)
           (type (simple-array (unsigned-byte 8) (*)) out-delim))
  (when (plusp (walk-pending-index walk))
    (when (walk-printed walk)
      (setf out-fill (%put-octets-inline out-sap out-fill out-delim)))
    (setf out-fill (%put-span-inline out-sap out-fill sap
                                     (walk-pending-start walk)
                                     (walk-pending-end walk))
          (walk-printed walk) t
          (walk-pending-index walk) 0))
  out-fill)

(declaim (inline %emit-field))
(defun %emit-field (walk sap out-sap out-fill end ranges out-delim merge)
  "If RANGES selects the field that WALK is in, which ends at END, hold it
back to be written. A field that follows the held-back ones joins them as one
span when MERGE is true. Entering an open-ended range with MERGE marks WALK
open and done. Returns the new OUT-FILL."
  (declare (type walk walk)
           (type sb-sys:system-area-pointer sap out-sap)
           (type fixnum out-fill end)
           (type (simple-array fixnum (*)) ranges)
           (type (simple-array (unsigned-byte 8) (*)) out-delim))
  (multiple-value-bind (selected where)
      (%field-selected-p ranges (walk-index walk) (walk-range walk))
    (declare (type fixnum where))
    (setf (walk-range walk) where)
    (when selected
      ;; A field right after a held-back one makes one span with it, delimiter
      ;; included, when the plan writes that same delimiter there.
      (unless (and merge
                   (plusp (walk-pending-index walk))
                   (= (walk-pending-index walk) (1- (walk-index walk))))
        (setf out-fill (%flush-pending walk sap out-sap out-fill out-delim)
              (walk-pending-start walk) (walk-field-start walk)))
      (setf (walk-pending-end walk) end
            (walk-pending-index walk) (walk-index walk))
      (when (and merge (= (aref ranges (1+ where)) +open-end+))
        (setf (walk-open walk) t
              (walk-done walk) t))))
  out-fill)

(declaim (inline %end-field))
(defun %end-field (walk sap out-sap out-fill position ranges out-delim merge)
  "Handle the field delimiter at POSITION and return the new OUT-FILL."
  (declare (type walk walk)
           (type sb-sys:system-area-pointer sap out-sap)
           (type fixnum out-fill position)
           (type (simple-array fixnum (*)) ranges)
           (type (simple-array (unsigned-byte 8) (*)) out-delim))
  (setf (walk-delimited walk) t)
  (setf out-fill (%emit-field walk sap out-sap out-fill position
                              ranges out-delim merge))
  (setf (walk-field-start walk) (1+ position))
  (incf (walk-index walk))
  out-fill)

(declaim (inline %end-line))
(defun %end-line (walk sap out-sap out-fill position ranges out-delim
                  line-delim suppress merge)
  "Handle the line delimiter at POSITION. A line with a field delimiter gets its
last field (or open tail) and the line delimiter written. One without is written
whole, unless SUPPRESS is true. Then a new line starts. Returns the new
OUT-FILL."
  (declare (type walk walk)
           (type sb-sys:system-area-pointer sap out-sap)
           (type fixnum out-fill position)
           (type (simple-array fixnum (*)) ranges)
           (type (simple-array (unsigned-byte 8) (*)) out-delim)
           (type (unsigned-byte 8) line-delim))
  (cond
    ((walk-delimited walk)
     (cond
       ((walk-open walk)
        (setf (walk-pending-end walk) position))
       ((not (walk-done walk))
        (setf out-fill (%emit-field walk sap out-sap out-fill position
                                    ranges out-delim merge))))
     (setf out-fill (%flush-pending walk sap out-sap out-fill out-delim)
           out-fill (%put-byte-inline out-sap out-fill line-delim)))
    ((not suppress)
     (setf out-fill (%put-span-inline out-sap out-fill sap
                                      (walk-line-start walk) position)
           out-fill (%put-byte-inline out-sap out-fill line-delim))))
  (setf (walk-line-start walk) (1+ position)
        (walk-field-start walk) (1+ position)
        (walk-index walk) 1
        (walk-range walk) 0
        (walk-printed walk) nil
        (walk-delimited walk) nil
        (walk-done walk) nil
        (walk-open walk) nil)
  out-fill)

(declaim (inline %walk-word))
(defun %walk-word (walk sap out-sap out-fill base nl dl ranges max-field
                   out-delim line-delim suppress merge)
  "Handle the delimiters in the 64 bytes from BASE on. NL and DL are the masks
of the line delimiters and of the field delimiters. Once a line has no more
selected fields (or enters an open-ended merged range), its remaining field
delimiters are skipped. Returns the new OUT-FILL."
  (declare (type walk walk)
           (type sb-sys:system-area-pointer sap out-sap)
           (type fixnum out-fill base max-field)
           (type (unsigned-byte 64) nl dl)
           (type (simple-array fixnum (*)) ranges)
           (type (simple-array (unsigned-byte 8) (*)) out-delim)
           (type (unsigned-byte 8) line-delim))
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
                (setf out-fill (%end-line walk sap out-sap out-fill
                                          (the fixnum (+ base bit))
                                          ranges out-delim line-delim
                                          suppress merge)
                      events (logandc2 all (logior low (1- low)))))
               (t
                (setf out-fill (%end-field walk sap out-sap out-fill
                                           (the fixnum (+ base bit))
                                           ranges out-delim merge))
                (when (or (walk-open walk)
                          (> (walk-index walk) max-field))
                  (setf (walk-done walk) t
                        events (logand events nl)))))))
  out-fill)

(declaim (inline %flush-open-prefix))
(defun %flush-open-prefix (plan out walk sap up-to)
  "Write the already-scanned open tail SAP[PENDING-START..UP-TO) to OUT using
checked writes, so OUTBUF does not have to grow on long lines."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum up-to))
  (let ((start (walk-pending-start walk)))
    (declare (type fixnum start))
    (when (walk-printed walk)
      (outbuf-put-octets out (the (simple-array (unsigned-byte 8) (*))
                               (cut-plan-out-delim plan)))
      (setf (walk-printed walk) nil))
    (when (< start up-to)
      (outbuf-put-span out sap start up-to)
      (setf (walk-pending-start walk) up-to
            (walk-pending-end walk) up-to
            (walk-line-start walk) up-to))))

(defun walk-flush-pending (plan out walk sap)
  "Write any held-back selected fields in WALK to OUT using checked writes."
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
          (walk-pending-index walk) 0))
  nil)

(declaim (inline %block-need))
(defun %block-need (walk base dl-word out-delim-len)
  "Tight upper bound on how many bytes the walk may write while handling the 64
bytes from BASE on. Called only when the fast line-start bound does not fit."
  (declare (type walk walk)
           (type fixnum base out-delim-len)
           (type (unsigned-byte 64) dl-word))
  (let* ((delimited (walk-delimited walk))
         (done (walk-done walk))
         (pending-p (plusp (walk-pending-index walk)))
         (pre (if (not delimited)
                  (the fixnum (- base (walk-line-start walk)))
                  (the fixnum
                       (+ (if pending-p
                              (the fixnum
                                   (+ (if (walk-printed walk) out-delim-len 0)
                                      (the fixnum
                                           (- (if (walk-open walk)
                                                  base
                                                  (walk-pending-end walk))
                                              (walk-pending-start walk)))))
                              0)
                          (if done
                              0
                              (the fixnum
                                   (+ (if (or (walk-printed walk) pending-p)
                                          out-delim-len
                                          0)
                                      (the fixnum
                                           (- base
                                              (walk-field-start walk)))))))))))
    (declare (type fixnum pre))
    (if (= out-delim-len 1)
        (the fixnum (+ pre 64))
        (the fixnum (+ pre 64 (the fixnum (* (fpopcount dl-word) out-delim-len)))))))

(defmacro %fused-walk-loop ()
  "Single-pass SIMD walk over SAP[FIRST..FULL-END), where (- FULL-END FIRST)
is a multiple of 64. Returns (VALUES STOPPED NEED)."
  (if (plusp (the fixnum (regex-simd-width 1)))
      `(locally (declare (optimize (speed 3) (safety 0)))
         (let ((cn (%broadcast-8 line-delim))
               (cd (%broadcast-8 delim))
               (base first))
           (declare (type buffer-index base))
           (loop while (< base full-end)
                 do (let ((nl 0)
                          (dl 0))
                      (declare (type (unsigned-byte 64) nl dl))
                      (cond
                        ((walk-done walk)
                         ;; Tight line-delim-only scan: never computes DL while
                         ;; (zerop m). Local P is only used for loads and +64.
                         (let ((p base))
                           (declare (type buffer-index p))
                           (loop while (< p full-end)
                                 do (%with-loaded-word (v0 v1 sap p)
                                      (let ((m (%loaded-mask v0 v1 cn)))
                                        (declare (type (unsigned-byte 64) m))
                                        (unless (zerop m)
                                          (setf nl m
                                                dl (%loaded-mask v0 v1 cd))
                                          (return))))
                                    (setf p (the buffer-index (+ p 64))))
                           (setf base p))
                         (when (>= base full-end)
                           (return)))
                        (t
                         (%with-loaded-word (v0 v1 sap base)
                           (setf nl (%loaded-mask v0 v1 cn)
                                 dl (%loaded-mask v0 v1 cd)))))
                      (unless (zerop (logior nl dl))
                        (let ((avail (the fixnum (- out-size out-fill))))
                          (declare (type fixnum avail))
                          (when (> (the fixnum
                                        (+ (the fixnum (- base (walk-line-start walk)))
                                           fast-extra))
                                   avail)
                            (let ((need (%block-need walk base dl out-delim-len)))
                              (declare (type fixnum need))
                              (when (> need avail)
                                (setf (outbuf-fill out) out-fill)
                                (return-from %walk-words (values base need))))))
                        (setf out-fill
                              (%walk-word walk sap out-sap out-fill base nl dl
                                          ranges max-field out-delim
                                          line-delim suppress merge)))
                      (setf base (the buffer-index (+ base 64)))))
           (setf (outbuf-fill out) out-fill)
           (values full-end 0)))
      `(values first 0)))

(defun %walk-words (plan out walk sap first full-end)
  "Handle the delimiters of the 64-byte blocks in SAP[FIRST..FULL-END).
Returns the offset it stopped at, and how many bytes of room the output needs
before it can go on. It makes no call, so that the compiler can use all the
registers."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index first full-end)
           ;; Let the compiler use the register of NIL, if this SBCL can free it.
           #+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
           (sb-ext:unpin-nil))
  (let* ((out-sap (outbuf-sap out))
         (out-fill (outbuf-fill out))
         (out-size (outbuf-size out))
         (ranges (cut-plan-ranges plan))
         (ranges-len (length ranges))
         (max-field (if (zerop ranges-len) 0 (aref ranges (1- ranges-len))))
         (delim (cut-plan-delim plan))
         (out-delim (the (simple-array (unsigned-byte 8) (*))
                      (cut-plan-out-delim plan)))
         (out-delim-len (max 1 (length out-delim)))
         (fast-extra (if (= out-delim-len 1)
                         64
                         (the fixnum (+ 64 (the fixnum (* 66 out-delim-len))))))
         (line-delim (cut-plan-line-delim plan))
         (suppress (cut-plan-suppress plan))
         (merge (cut-plan-merge plan)))
    (declare (type sb-sys:system-area-pointer out-sap)
             (type fixnum out-fill out-size ranges-len max-field
                   out-delim-len fast-extra)
             (type (simple-array fixnum (*)) ranges)
             (type (simple-array (unsigned-byte 8) (*)) out-delim)
             (type (unsigned-byte 8) delim line-delim)
             (ignorable delim fast-extra))
    (%fused-walk-loop)))

(defun walk-chunk (plan out walk sap start end)
  "Walk all full 64-byte blocks in SAP[START..END). Returns the offset where
the remaining < 64-byte tail begins."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start end))
  (let ((full-end (the buffer-index
                       (+ start (logand (the fixnum (- end start)) -64)))))
    (declare (type buffer-index full-end))
    (loop with pos of-type buffer-index = start
          while (and (< pos full-end) (null (outbuf-error out)))
          do (multiple-value-bind (stopped need)
                 (%walk-words plan out walk sap pos full-end)
               (declare (type buffer-index stopped)
                        (type fixnum need))
               (setf pos stopped)
               (when (< pos full-end)
                 (if (walk-open walk)
                     (let* ((od (the (simple-array (unsigned-byte 8) (*))
                                  (cut-plan-out-delim plan)))
                            (od-len (max 1 (length od)))
                            (step-need (if (= od-len 1)
                                           64
                                           (the fixnum (+ 64 (* 64 od-len))))))
                       (%flush-open-prefix plan out walk sap pos)
                       (when (> step-need (the fixnum (- (outbuf-size out)
                                                         (outbuf-fill out))))
                         (outbuf-reserve out step-need)))
                     (when (> need (the fixnum (- (outbuf-size out)
                                                  (outbuf-fill out))))
                       (outbuf-reserve out need)))))
          finally (return pos))))

(defun walk-tail (plan out walk sap start end)
  "Walk the remaining < 64 bytes in SAP[START..END)."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start end))
  ;; The pointer is boxed when it is passed to a function that is not inline.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (< start end) (null (outbuf-error out)))
    (multiple-value-bind (nl dl)
        (%scalar-word-values sap start end
                             (cut-plan-line-delim plan)
                             (cut-plan-delim plan))
      (declare (type (unsigned-byte 64) nl dl))
      (unless (zerop (logior nl dl))
        (when (walk-open walk)
          (%flush-open-prefix plan out walk sap start))
        (let* ((ranges (cut-plan-ranges plan))
               (ranges-len (length ranges))
               (max-field (if (zerop ranges-len) 0 (aref ranges (1- ranges-len))))
               (out-delim (the (simple-array (unsigned-byte 8) (*))
                            (cut-plan-out-delim plan)))
               (out-delim-len (max 1 (length out-delim)))
               (need (%block-need walk start dl out-delim-len)))
          (declare (type fixnum ranges-len max-field out-delim-len need))
          (when (> need (the fixnum (- (outbuf-size out) (outbuf-fill out))))
            (outbuf-reserve out need))
          (setf (outbuf-fill out)
                (%walk-word walk sap (outbuf-sap out) (outbuf-fill out)
                            start nl dl ranges max-field out-delim
                            (cut-plan-line-delim plan)
                            (cut-plan-suppress plan)
                            (cut-plan-merge plan))))))))

(defun walk-finish-eof (plan out walk sap end)
  "Finish any incomplete line in SAP[0..END) at EOF, using checked writes."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum end))
  (when (outbuf-error out)
    (return-from walk-finish-eof nil))
  (cond
    ((walk-delimited walk)
     (cond
       ((walk-open walk)
        (setf (walk-pending-end walk) end))
       ((not (walk-done walk))
        (multiple-value-bind (selected where)
            (%field-selected-p (cut-plan-ranges plan) (walk-index walk)
                               (walk-range walk))
          (setf (walk-range walk) where)
          (when selected
            (unless (and (cut-plan-merge plan)
                         (plusp (walk-pending-index walk))
                         (= (walk-pending-index walk) (1- (walk-index walk))))
              (walk-flush-pending plan out walk sap)
              (setf (walk-pending-start walk) (walk-field-start walk)))
            (setf (walk-pending-end walk) end
                  (walk-pending-index walk) (walk-index walk))))))
     (walk-flush-pending plan out walk sap)
     (outbuf-put-byte out (cut-plan-line-delim plan)))
    ((and (< (walk-line-start walk) end)
          (not (cut-plan-suppress plan)))
     (outbuf-put-span out sap (walk-line-start walk) end)
     (outbuf-put-byte out (cut-plan-line-delim plan))))
  (setf (walk-line-start walk) 0
        (walk-field-start walk) 0
        (walk-index walk) 1
        (walk-range walk) 0
        (walk-printed walk) nil
        (walk-delimited walk) nil
        (walk-done walk) nil
        (walk-open walk) nil
        (walk-pending-index walk) 0))

;;; Bytes (-b / -c) SIMD newline scanner

(declaim (inline %put-bytes-line-inline))
(defun %put-bytes-line-inline (sap out-sap out-fill start end
                               ranges ranges-len out-delim line-delim)
  "Write the selected bytes of SAP[START..END) plus LINE-DELIM to OUT-SAP at
OUT-FILL without bounds checks. Returns the new OUT-FILL."
  (declare (type sb-sys:system-area-pointer sap out-sap)
           (type fixnum out-fill start end ranges-len)
           (type (simple-array fixnum (*)) ranges)
           (type (or null (simple-array (unsigned-byte 8) (*))) out-delim)
           (type (unsigned-byte 8) line-delim))
  (let ((len (the fixnum (- end start))))
    (declare (type fixnum len))
    (cond
      ((= ranges-len 2)
       (let ((lo (aref ranges 0)))
         (declare (type fixnum lo))
         (when (<= lo len)
           (setf out-fill
                 (%put-span-inline out-sap out-fill sap
                                   (the fixnum (+ start lo -1))
                                   (the fixnum (+ start
                                                  (min (aref ranges 1) len))))))))
      (t
       (loop with printed = nil
             for i of-type fixnum from 0 below ranges-len by 2
             for lo of-type fixnum = (aref ranges i)
             while (<= lo len)
             do (when (and printed out-delim)
                  (setf out-fill (%put-octets-inline out-sap out-fill out-delim)))
                (setf out-fill
                      (%put-span-inline out-sap out-fill sap
                                        (the fixnum (+ start lo -1))
                                        (the fixnum (+ start
                                                       (min (aref ranges (1+ i))
                                                            len))))
                      printed t)))))
  (%put-byte-inline out-sap out-fill line-delim))

(defmacro %fused-bytes-loop ()
  "Single-pass SIMD newline scan for bytes mode over SAP[FIRST..FULL-END).
Returns (VALUES LINE-START STOPPED NEED)."
  (if (plusp (the fixnum (regex-simd-width 1)))
      `(locally (declare (optimize (speed 3) (safety 0)))
         (let ((cn (%broadcast-8 line-delim))
               (base first))
           (declare (type buffer-index base))
           (loop while (< base full-end)
                 do (%with-loaded-word (v0 v1 sap base)
                      (let ((nl (%loaded-mask v0 v1 cn)))
                        (declare (type (unsigned-byte 64) nl))
                        (unless (zerop nl)
                          (let* ((pre (min (the fixnum (- base line-start)) max-byte))
                                 (extra (if (zerop per-line-extra)
                                            0
                                            (the fixnum (* (fpopcount nl)
                                                           per-line-extra))))
                                 (need (the fixnum (+ pre 64 extra))))
                            (declare (type fixnum pre extra need))
                            (when (> need (the fixnum (- out-size out-fill)))
                              (setf (outbuf-fill out) out-fill)
                              (return-from %walk-bytes-words
                                (values line-start base need))))
                          (loop until (zerop nl)
                                do (let* ((low (logand nl (ldb (byte 64 0) (- nl))))
                                          (bit (1- (integer-length low)))
                                          (nl-pos (the buffer-index (+ base bit))))
                                     (declare (type (unsigned-byte 64) low)
                                              (type (integer -1 63) bit))
                                     (setf nl (logand nl (1- nl))
                                           out-fill
                                           (%put-bytes-line-inline
                                            sap out-sap out-fill line-start nl-pos
                                            ranges ranges-len out-delim line-delim)
                                           line-start
                                           (the buffer-index (1+ nl-pos))))))))
                    (setf base (the buffer-index (+ base 64))))
           (setf (outbuf-fill out) out-fill)
           (values line-start full-end 0)))
      `(values line-start first 0)))

(defun %walk-bytes-words (plan out sap line-start first full-end)
  "Cut complete lines in bytes mode whose delimiters fall in SAP[FIRST..FULL-END),
where the current line begins at LINE-START. Returns (VALUES NEW-LINE-START
STOPPED NEED)."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index line-start first full-end)
           #+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
           (sb-ext:unpin-nil))
  (let* ((out-sap (outbuf-sap out))
         (out-fill (outbuf-fill out))
         (out-size (outbuf-size out))
         (ranges (cut-plan-ranges plan))
         (ranges-len (length ranges))
         (max-byte (if (zerop ranges-len) 0 (aref ranges (1- ranges-len))))
         (out-delim (cut-plan-out-delim plan))
         (per-line-extra (if (and out-delim (> ranges-len 2))
                             (the fixnum (* (the fixnum (1- (ash ranges-len -1)))
                                            (length out-delim)))
                             0))
         (line-delim (cut-plan-line-delim plan)))
    (declare (type sb-sys:system-area-pointer out-sap)
             (type fixnum out-fill out-size ranges-len max-byte per-line-extra)
             (type (simple-array fixnum (*)) ranges)
             (type (or null (simple-array (unsigned-byte 8) (*))) out-delim)
             (type (unsigned-byte 8) line-delim)
             (ignorable max-byte per-line-extra))
    (%fused-bytes-loop)))

(defun walk-bytes-chunk (plan out sap start probe fill)
  "Cut complete lines in bytes mode from SAP[START..FILL) using SIMD newline
scanning from (MAX START PROBE) through the last full 64-byte block. Returns
(VALUES NEW-START SCANNED-END)."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start probe fill))
  (when (or (cut-plan-chars-p plan) (cut-plan-no-partial plan))
    (return-from walk-bytes-chunk
      (walk-utf8-bytes-chunk plan out sap start probe fill)))
  (let* ((first (max start probe))
         (full-end (the buffer-index
                        (+ first (logand (the fixnum (- fill first)) -64)))))
    (declare (type buffer-index first full-end))
    (loop with line-start of-type buffer-index = start
          with pos of-type buffer-index = first
          while (and (< pos full-end) (null (outbuf-error out)))
          do (multiple-value-bind (new-start stopped need)
                 (%walk-bytes-words plan out sap line-start pos full-end)
               (declare (type buffer-index new-start stopped)
                        (type fixnum need))
               (setf line-start new-start
                     pos stopped)
               (when (< pos full-end)
                 (outbuf-reserve out need)))
          finally (return (values line-start pos)))))

(defmacro %fused-utf8-bytes-loop ()
  "ASCII-fast-path SIMD newline scan for UTF-8 -c / -b -n over SAP[FIRST..FULL-END).
Returns (VALUES LINE-START STOPPED NEED). NEED = -1 signals a non-ASCII byte at
STOPPED so the caller processes that line with %PUT-LINE."
  (if (plusp (the fixnum (regex-simd-width 1)))
      `(locally (declare (optimize (speed 3) (safety 0)))
         (let ((cn (%broadcast-8 line-delim))
               (base first))
           (declare (type buffer-index base))
           (loop while (< base full-end)
                 do (%with-loaded-word (v0 v1 sap base)
                      (unless (zerop (%loaded-nonascii-mask v0 v1))
                        (setf (outbuf-fill out) out-fill)
                        (return-from %walk-utf8-bytes-words
                          (values line-start base -1)))
                      (let ((nl (%loaded-mask v0 v1 cn)))
                        (declare (type (unsigned-byte 64) nl))
                        (unless (zerop nl)
                          (let* ((pre (min (the fixnum (- base line-start)) max-byte))
                                 (extra (if (zerop per-line-extra)
                                            0
                                            (the fixnum (* (fpopcount nl)
                                                           per-line-extra))))
                                 (need (the fixnum (+ pre 64 extra))))
                            (declare (type fixnum pre extra need))
                            (when (> need (the fixnum (- out-size out-fill)))
                              (setf (outbuf-fill out) out-fill)
                              (return-from %walk-utf8-bytes-words
                                (values line-start base need))))
                          (loop until (zerop nl)
                                do (let* ((low (logand nl (ldb (byte 64 0) (- nl))))
                                          (bit (1- (integer-length low)))
                                          (nl-pos (the buffer-index (+ base bit))))
                                     (declare (type (unsigned-byte 64) low)
                                              (type (integer -1 63) bit))
                                     (setf nl (logand nl (1- nl))
                                           out-fill
                                           (%put-bytes-line-inline
                                            sap out-sap out-fill line-start nl-pos
                                            ranges ranges-len out-delim line-delim)
                                           line-start
                                           (the buffer-index (1+ nl-pos))))))))
                    (setf base (the buffer-index (+ base 64))))
           (setf (outbuf-fill out) out-fill)
           (values line-start full-end 0)))
      `(values line-start first 0)))

(defun %walk-utf8-bytes-words (plan out sap line-start first full-end)
  "ASCII-fast-path SIMD walker for UTF-8 -c / -b -n."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index line-start first full-end)
           #+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
           (sb-ext:unpin-nil)
           #+#.(cl:if (cl:find-symbol "UNPIN-THREAD" "SB-EXT") '(and) '(or))
           (sb-ext:unpin-thread))
  (let* ((out-sap (outbuf-sap out))
         (out-fill (outbuf-fill out))
         (out-size (outbuf-size out))
         (ranges (cut-plan-ranges plan))
         (ranges-len (length ranges))
         (max-byte (if (zerop ranges-len) 0 (aref ranges (1- ranges-len))))
         (out-delim (cut-plan-out-delim plan))
         (per-line-extra (if (and out-delim (> ranges-len 2))
                             (the fixnum (* (the fixnum (1- (ash ranges-len -1)))
                                            (length out-delim)))
                             0))
         (line-delim (cut-plan-line-delim plan)))
    (declare (type sb-sys:system-area-pointer out-sap)
             (type fixnum out-fill out-size ranges-len max-byte per-line-extra)
             (type (simple-array fixnum (*)) ranges)
             (type (or null (simple-array (unsigned-byte 8) (*))) out-delim)
             (type (unsigned-byte 8) line-delim)
             (ignorable max-byte per-line-extra))
    (%fused-utf8-bytes-loop)))

(defun walk-utf8-bytes-chunk (plan out sap start probe fill)
  "Cut complete lines for UTF-8 -c / -b -n from SAP[START..FILL). Pure-ASCII
lines stay on SIMD; non-ASCII lines fall back to %PUT-LINE."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start probe fill))
  (let ((line-delim (cut-plan-line-delim plan))
        (line-start start))
    (declare (type (unsigned-byte 8) line-delim)
             (type buffer-index line-start))
    ;; If a partial line carried over from an earlier read, finish it first
    ;; because its prefix [START..PROBE) may contain non-ASCII bytes.
    (when (> probe start)
      (let ((nl (find-byte sap probe fill line-delim)))
        (declare (type fixnum nl))
        (when (< nl 0)
          (return-from walk-utf8-bytes-chunk (values start fill)))
        (%put-line plan out sap start nl)
        (setf line-start (the buffer-index (1+ nl)))))
    (loop with pos of-type buffer-index = line-start
          with utf8-streak of-type fixnum = 0
          for full-end of-type buffer-index
            = (the buffer-index (+ pos (logand (the fixnum (- fill pos)) -64)))
          while (and (< pos full-end) (null (outbuf-error out)))
          do (multiple-value-bind (new-start stopped need)
                 (%walk-utf8-bytes-words plan out sap line-start pos full-end)
               (declare (type buffer-index new-start stopped)
                        (type fixnum need))
               (when (> stopped pos)
                 (setf utf8-streak 0))
               (setf line-start new-start
                     pos stopped)
               (when (< pos full-end)
                 (cond
                   ((< need 0)
                    (let ((nl (find-byte sap pos fill line-delim)))
                      (declare (type fixnum nl))
                      (when (< nl 0)
                        (return-from walk-utf8-bytes-chunk
                          (values line-start fill)))
                      (%put-line plan out sap line-start nl)
                      (setf line-start (the buffer-index (1+ nl))
                            pos line-start)
                      (incf utf8-streak)
                      ;; Stop ping-ponging on UTF-8-dense chunks; let
                      ;; %CUT-PLAIN-LINES finish the rest of the buffer.
                      (when (>= utf8-streak 4)
                        (return-from walk-utf8-bytes-chunk
                          (values line-start line-start)))))
                   (t
                    (outbuf-reserve out need)))))
          finally (return (values line-start pos)))))

;;; walk.cl ends here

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
;;; where the field delimiters and the line delimiters are.  AVX-512, AVX2, and
;;; portable 64-bit SWAR variants are compiled when supported and dispatched at
;;; run time (AVX-512 -> AVX2 -> SWAR -> scalar).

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
  (pending-index 0 :type fixnum)
  (in-ws nil :type boolean)
  (ws-carry 0 :type (integer 0 2)))

(declaim (inline %flush-open-prefix %block-need %ws-block-need %resolve-simd-tier
                 %reset-walk %walk-keep-from %walk-ws-keep-from %ws-holdback-end
                 %shift-ws-walk-offsets %select-nth-bit %chars-holdback-end))

(defun %select-nth-bit (mask k)
  "Bit index (0..63) of the K-th (0-based) set bit in MASK."
  (declare (type (unsigned-byte 64) mask)
           (type (mod 64) k)
           (optimize (speed 3) (safety 0)))
  (when (<= k 3)
    (loop repeat k do (setf mask (logand mask (1- mask))))
    (return-from %select-nth-bit (the (mod 64) (ftzcnt mask))))
  (let ((pos 0))
    (declare (type (mod 64) pos))
    (let ((c32 (fpopcount (ldb (byte 32 0) mask))))
      (declare (type (integer 0 32) c32))
      (when (>= k c32)
        (setf mask (ash mask -32)
              k (the (mod 64) (- k c32))
              pos 32)))
    (let ((c16 (fpopcount (ldb (byte 16 0) mask))))
      (declare (type (integer 0 16) c16))
      (when (>= k c16)
        (setf mask (ash mask -16)
              k (the (mod 64) (- k c16))
              pos (the (mod 64) (+ pos 16)))))
    (let ((c8 (fpopcount (ldb (byte 8 0) mask))))
      (declare (type (integer 0 8) c8))
      (when (>= k c8)
        (setf mask (ash mask -8)
              k (the (mod 64) (- k c8))
              pos (the (mod 64) (+ pos 8)))))
    (loop repeat k do (setf mask (logand mask (1- mask))))
    (the (mod 64) (+ pos (the (mod 64) (ftzcnt mask))))))

(defun %chars-holdback-end (sap start fill)
  "Return the largest offset in [START..FILL] before any potentially incomplete
trailing 2..4-byte UTF-8 sequence at the end of a non-EOF read buffer."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start fill))
  (let ((avail (- fill start)))
    (declare (type fixnum avail))
    (cond
      ((and (>= avail 1) (>= (sb-sys:sap-ref-8 sap (1- fill)) #xC2))
       (1- fill))
      ((and (>= avail 2) (>= (sb-sys:sap-ref-8 sap (- fill 2)) #xE0))
       (- fill 2))
      ((and (>= avail 3) (>= (sb-sys:sap-ref-8 sap (- fill 3)) #xF0))
       (- fill 3))
      (t fill))))

(defun %walk-keep-from (plan out walk sap len)
  "Flush any pending selected output for WALK and return the offset in
SAP[0..LEN) from which bytes must be retained across a buffer refill.
Drops unselected fields and (under -s when field 1 is unselected) undelimited
prefixes so memory stays O(1)."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum len))
  (cond
    ((walk-delimited walk)
     (walk-flush-pending plan out walk sap)
     (multiple-value-bind (selected where)
         (%field-selected-p (cut-plan-ranges plan)
                            (walk-index walk)
                            (walk-range walk))
       (setf (walk-range walk) where)
       (if selected (walk-field-start walk) len)))
    ((and (cut-plan-suppress plan)
          (not (%field-selected-p (cut-plan-ranges plan) 1 0)))
     len)
    (t (walk-line-start walk))))

(defun %ws-holdback-end (plan sap start fill)
  "Return the offset in SAP[START..FILL] where mid-file whitespace scanning
should stop so a 3-byte UTF-8 blank lead (#xE1..#xE3) at FILL-1 or FILL-2 is
never split across a buffer refill."
  (declare (type cut-plan plan)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start fill))
  (cond
    ((not (cut-plan-utf8 plan)) fill)
    ((and (> fill start) (<= #xe1 (sb-sys:sap-ref-8 sap (1- fill)) #xe3))
     (1- fill))
    ((and (>= (- fill start) 2) (<= #xe1 (sb-sys:sap-ref-8 sap (- fill 2)) #xe3))
     (- fill 2))
    (t fill)))

(defun %walk-ws-keep-from (plan walk tail-end)
  "Earliest offset in SAP[0..TAIL-END) that must be retained across reads for a
whitespace plan. Drops leading blanks, interior blank runs, and unselected fields."
  (declare (type cut-plan plan)
           (type walk walk)
           (type fixnum tail-end))
  (let ((trimmed-p (eq (cut-plan-whitespace plan) :trimmed))
        (ranges (cut-plan-ranges plan)))
    (cond
      ((walk-done walk) tail-end)
      (trimmed-p
       (cond
         ((walk-delimited walk)
          (if (not (walk-in-ws walk))
              tail-end
              (multiple-value-bind (sel where)
                  (%field-selected-p ranges (walk-index walk) (walk-range walk))
                (setf (walk-range walk) where)
                (if sel (walk-field-start walk) tail-end))))
         ((= (walk-index walk) 1)
          (if (and (cut-plan-suppress plan)
                   (not (%field-selected-p ranges 1 0)))
              tail-end
              (walk-pending-start walk)))
         (t tail-end)))
      (t
       (cond
         ((walk-delimited walk)
          (if (walk-in-ws walk)
              tail-end
              (multiple-value-bind (sel where)
                  (%field-selected-p ranges (walk-index walk) (walk-range walk))
                (setf (walk-range walk) where)
                (if sel (walk-field-start walk) tail-end))))
         ((and (cut-plan-suppress plan)
               (not (%field-selected-p ranges 1 0)))
          tail-end)
         (t (walk-line-start walk)))))))

(defun %reset-walk (walk &optional (pos 0) (start-index 1))
  "Reset WALK to the start of a new line at offset POS."
  (declare (type walk walk)
           (type fixnum pos start-index))
  (setf (walk-line-start walk) pos
        (walk-field-start walk) pos
        (walk-index walk) start-index
        (walk-range walk) 0
        (walk-printed walk) nil
        (walk-delimited walk) nil
        (walk-done walk) nil
        (walk-open walk) nil
        (walk-pending-start walk) 0
        (walk-pending-end walk) 0
        (walk-pending-index walk) 0
        (walk-in-ws walk) nil
        (walk-ws-carry walk) 0)
  walk)

(defun %shift-ws-walk-offsets (walk trimmed-p keep-from)
  "Adjust WALK offsets after compacting SAP by KEEP-FROM bytes."
  (declare (type walk walk)
           (type fixnum keep-from))
  (cond
    ((and trimmed-p (not (walk-delimited walk)) (= (walk-index walk) 1))
     (if (<= keep-from (walk-pending-start walk))
         (progn
           (decf (walk-pending-start walk) keep-from)
           (unless (walk-in-ws walk)
             (decf (walk-pending-end walk) keep-from)))
         (setf (walk-pending-start walk) 0
               (walk-pending-end walk) 0))
     (setf (walk-line-start walk) 0
           (walk-field-start walk) 0))
    ((and (walk-delimited walk) (not (walk-done walk))
          (if trimmed-p (walk-in-ws walk) (not (walk-in-ws walk))))
     (setf (walk-line-start walk) 0
           (walk-field-start walk) (max 0 (- (walk-field-start walk) keep-from))))
    (t
     (setf (walk-line-start walk) 0
           (walk-field-start walk) 0))))

(defun %ws-block-need (walk base ws-word out-delim-len suppress trimmed-p ranges)
  "Upper bound on bytes emitted while walking up to 64 bytes starting at BASE."
  (declare (type walk walk)
           (type fixnum base out-delim-len)
           (type (unsigned-byte 64) ws-word)
           (type (simple-array fixnum (*)) ranges))
  (let* ((delimited (walk-delimited walk))
         (in-ws (walk-in-ws walk))
         (pre (cond
                (trimmed-p
                 (cond
                   ((not delimited)
                    (if (or (/= (walk-index walk) 1)
                            (and suppress (not (%field-selected-p ranges 1 0))))
                        0
                        (the fixnum (- (if in-ws base (walk-pending-end walk))
                                       (walk-pending-start walk)))))
                   ((or (walk-done walk) (not in-ws)) 0)
                   (t (the fixnum (+ (if (walk-printed walk) out-delim-len 0)
                                     (the fixnum (- base (walk-field-start walk))))))))
                (t
                 (cond
                   ((not delimited)
                    (if (and suppress
                             (or (zerop ws-word)
                                 (not (%field-selected-p ranges 1 0))))
                        0
                        (the fixnum (- base (walk-line-start walk)))))
                   ((or (walk-done walk) in-ws) 0)
                   (t (the fixnum (+ (if (walk-printed walk) out-delim-len 0)
                                     (the fixnum (- base (walk-field-start walk)))))))))))
    (declare (type fixnum pre))
    (the fixnum (+ pre 64 (if (= out-delim-len 1) 33 (the fixnum (* 33 out-delim-len)))))))

(defun %resolve-simd-tier (scanner)
  "Resolve CUT-PLAN-SCANNER (:AVX512, :AVX2, :SWAR, T, or NIL) to a runtime tier."
  (case scanner
    (:avx512 :avx512)
    (:avx2 :avx2)
    (:swar :swar)
    ((t) (simd-tier))
    (t nil)))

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

(defun %block-need (walk base dl-word out-delim-len suppress ranges)
  "Tight upper bound on how many bytes the walk may write while handling the 64
bytes from BASE on. Called only when the fast line-start bound does not fit."
  (declare (type walk walk)
           (type fixnum base out-delim-len)
           (type (unsigned-byte 64) dl-word)
           (type (simple-array fixnum (*)) ranges))
  (let* ((delimited (walk-delimited walk))
         (done (walk-done walk))
         (pending-p (plusp (walk-pending-index walk)))
         (pre (if (not delimited)
                  (if (and suppress
                           (or (zerop dl-word)
                               (not (%field-selected-p ranges 1 0))))
                      0
                      (the fixnum (- base (walk-line-start walk))))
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

(defmacro %define-walk-word-helpers (tier)
  "Define inline field/line walk helpers specialized for copy TIER
(:AVX512, :AVX2, :SWAR, or NIL)."
  (let ((suffix (if tier (symbol-name tier) "SCALAR")))
    (flet ((sym (prefix) (intern (format nil "~a/~a" prefix suffix) :cut.api)))
      (let ((s-flush  (sym "%FLUSH-PENDING"))
            (s-emit   (sym "%EMIT-FIELD"))
            (s-efield (sym "%END-FIELD"))
            (s-eline  (sym "%END-LINE"))
            (s-word   (sym "%WALK-WORD"))
            (s-bline  (sym "%PUT-BYTES-LINE")))
        `(progn
           (declaim (inline ,s-flush ,s-emit ,s-efield ,s-eline ,s-word ,s-bline))

           (defun ,s-flush (walk sap out-sap out-fill out-delim)
             "Write held-back selected fields and return the new OUT-FILL."
             (declare (type walk walk)
                      (type sb-sys:system-area-pointer sap out-sap)
                      (type fixnum out-fill)
                      (type (simple-array (unsigned-byte 8) (*)) out-delim))
             (when (plusp (walk-pending-index walk))
               (when (walk-printed walk)
                 (setf out-fill (%put-octets-inline out-sap out-fill out-delim)))
               (setf out-fill (%put-span-inline/tier ,tier out-sap out-fill sap
                                                     (walk-pending-start walk)
                                                     (walk-pending-end walk))
                     (walk-printed walk) t
                     (walk-pending-index walk) 0))
             out-fill)

           (defun ,s-emit (walk sap out-sap out-fill end ranges out-delim merge)
             "Hold back the current field if RANGES selects it."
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
                 (unless (and merge
                              (plusp (walk-pending-index walk))
                              (= (walk-pending-index walk) (1- (walk-index walk))))
                   (setf out-fill (,s-flush walk sap out-sap out-fill out-delim)
                         (walk-pending-start walk) (walk-field-start walk)))
                 (setf (walk-pending-end walk) end
                       (walk-pending-index walk) (walk-index walk))
                 (when (and merge (= (aref ranges (1+ where)) +open-end+))
                   (setf (walk-open walk) t
                         (walk-done walk) t))))
             out-fill)

           (defun ,s-efield (walk sap out-sap out-fill position ranges out-delim merge)
             "Handle the field delimiter at POSITION and return the new OUT-FILL."
             (declare (type walk walk)
                      (type sb-sys:system-area-pointer sap out-sap)
                      (type fixnum out-fill position)
                      (type (simple-array fixnum (*)) ranges)
                      (type (simple-array (unsigned-byte 8) (*)) out-delim))
             (setf (walk-delimited walk) t)
             (setf out-fill (,s-emit walk sap out-sap out-fill position
                                     ranges out-delim merge))
             (setf (walk-field-start walk) (1+ position))
             (incf (walk-index walk))
             out-fill)

           (defun ,s-eline (walk sap out-sap out-fill position ranges out-delim
                            line-delim suppress merge)
             "Handle the line delimiter at POSITION and return the new OUT-FILL."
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
                   (setf out-fill (,s-emit walk sap out-sap out-fill position
                                           ranges out-delim merge))))
                (setf out-fill (,s-flush walk sap out-sap out-fill out-delim)
                      out-fill (%put-byte-inline out-sap out-fill line-delim)))
               ((not suppress)
                (setf out-fill (%put-span-inline/tier ,tier out-sap out-fill sap
                                                      (walk-line-start walk) position)
                      out-fill (%put-byte-inline out-sap out-fill line-delim))))
             (%reset-walk walk (1+ position))
             out-fill)

           (defun ,s-word (walk sap out-sap out-fill base nl dl ranges max-field
                           out-delim line-delim suppress merge)
             "Handle the delimiters in the 64 bytes from BASE on."
             (declare (type walk walk)
                      (type sb-sys:system-area-pointer sap out-sap)
                      (type fixnum out-fill base max-field)
                      (type (unsigned-byte 64) nl dl)
                      (type (simple-array fixnum (*)) ranges)
                      (type (simple-array (unsigned-byte 8) (*)) out-delim)
                      (type (unsigned-byte 8) line-delim))
             (loop with ranges-len of-type fixnum = (length ranges)
                   with all of-type (unsigned-byte 64) = (logior nl dl)
                   with events of-type (unsigned-byte 64) = (if (walk-done walk) nl all)
                   until (zerop events)
                   do (tagbody
                         (unless (walk-done walk)
                           (let ((idx (walk-index walk))
                                 (r (walk-range walk)))
                             (declare (type fixnum idx r))
                             (loop while (and (< r ranges-len)
                                              (< (aref ranges (1+ r)) idx))
                                   do (incf r 2))
                             (setf (walk-range walk) r)
                             (when (and (< r ranges-len) (< idx (aref ranges r)))
                               (let* ((lo (aref ranges r))
                                      (skip (the fixnum (- lo idx)))
                                      (nl-rem (logand events nl))
                                      (dl-line (if (zerop nl-rem)
                                                   events
                                                   (logand events
                                                           (1- (logand nl-rem
                                                                       (ldb (byte 64 0)
                                                                            (- nl-rem))))))))
                                 (declare (type fixnum lo skip)
                                          (type (unsigned-byte 64) nl-rem dl-line))
                                 (unless (zerop dl-line)
                                   (let ((cnt (fpopcount dl-line)))
                                     (declare (type (integer 1 64) cnt))
                                     (setf (walk-delimited walk) t)
                                     (cond
                                       ((> skip cnt)
                                        (setf (walk-index walk) (the fixnum (+ idx cnt))
                                              (walk-field-start walk) (the fixnum (+ base 64))
                                              events (logxor events dl-line)))
                                       ((= skip cnt)
                                        (setf (walk-index walk) lo
                                              (walk-field-start walk)
                                              (the fixnum (+ base (the (integer 1 64)
                                                                       (integer-length dl-line))))
                                              events (logxor events dl-line)))
                                       (t
                                        (loop repeat (the fixnum (1- skip))
                                              do (setf events (logand events (1- events))))
                                        (let ((bit (the (mod 64) (ftzcnt events))))
                                          (declare (type (mod 64) bit))
                                          (setf events (logand events (1- events))
                                                (walk-index walk) lo
                                                (walk-field-start walk)
                                                (the fixnum (+ base 1 bit))))))
                                     (go next-iter)))))))
                         (let ((bit (the (mod 64) (ftzcnt events))))
                           (declare (type (mod 64) bit))
                           (setf events (logand events (1- events)))
                           (cond
                             ((logbitp bit nl)
                              (setf out-fill (,s-eline walk sap out-sap out-fill
                                                       (the fixnum (+ base bit))
                                                       ranges out-delim line-delim
                                                       suppress merge))
                              (setf events
                                    (logand all
                                            (ldb (byte 64 0)
                                                 (ash #xfffffffffffffffe bit)))))
                             (t
                              (setf out-fill (,s-efield walk sap out-sap out-fill
                                                        (the fixnum (+ base bit))
                                                        ranges out-delim merge))
                              (when (or (walk-open walk)
                                        (> (walk-index walk) max-field))
                                (setf (walk-done walk) t
                                      events (logand events nl))))))
                       next-iter))
             out-fill)

           (defun ,s-bline (sap out-sap out-fill start end
                            ranges ranges-len out-delim line-delim)
             "Write the selected bytes of SAP[START..END) plus LINE-DELIM."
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
                            (%put-span-inline/tier
                             ,tier out-sap out-fill sap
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
                                 (%put-span-inline/tier
                                  ,tier out-sap out-fill sap
                                  (the fixnum (+ start lo -1))
                                  (the fixnum (+ start
                                                 (min (aref ranges (1+ i))
                                                      len))))
                                 printed t)))))
             (%put-byte-inline out-sap out-fill line-delim)))))))

(defmacro %define-walk-bytes-words (name tier s-bline utf8-p)
  "Define a fused bytes-mode SIMD/SWAR line walker for TIER. When UTF8-P is
true, bail out with NEED = -1 whenever a 64-byte block contains bytes >= 128."
  `(defun ,name (plan out sap line-start first full-end)
     ,(if utf8-p
          "ASCII-fast-path SIMD/SWAR walker for UTF-8 -c / -b -n."
          "Cut complete lines in bytes mode whose delimiters fall in SAP[FIRST..FULL-END).")
     (declare (type cut-plan plan)
              (type outbuf out)
              (type sb-sys:system-area-pointer sap)
              (type buffer-index line-start first full-end)
              ,@(when (not (eq tier :swar))
                  `(#+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
                    (sb-ext:unpin-nil)
                    ,@(when utf8-p
                        `(#+#.(cl:if (cl:find-symbol "UNPIN-THREAD" "SB-EXT") '(and) '(or))
                          (sb-ext:unpin-thread))))))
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
                (type (unsigned-byte 8) line-delim))
       (locally (declare (optimize (speed 3) (safety 0)))
         (let ((cn (%broadcast-8/tier ,tier line-delim))
               (base first))
           (declare (type buffer-index base))
           (loop while (< base full-end)
                 do (%with-loaded-word/tier ,tier (v0 v1 sap base)
                      ,@(if utf8-p
                            `((multiple-value-bind (has-nonascii nl)
                                  (%loaded-nonascii-and-mask/tier ,tier v0 v1 cn)
                                (declare (type (unsigned-byte 64) nl))
                                (when has-nonascii
                                  (setf (outbuf-fill out) out-fill)
                                  (return-from ,name (values line-start base -1)))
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
                                      (return-from ,name (values line-start base need))))
                                  (loop until (zerop nl)
                                        do (let* ((bit (the (mod 64) (ftzcnt nl)))
                                                  (nl-pos (the buffer-index (+ base bit))))
                                             (declare (type (mod 64) bit))
                                             (setf nl (logand nl (1- nl))
                                                   out-fill
                                                   (,s-bline sap out-sap out-fill
                                                             line-start nl-pos
                                                             ranges ranges-len
                                                             out-delim line-delim)
                                                   line-start
                                                   (the buffer-index (1+ nl-pos))))))))
                            `((let ((nl (%loaded-mask/tier ,tier v0 v1 cn)))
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
                                      (return-from ,name (values line-start base need))))
                                  (loop until (zerop nl)
                                        do (let* ((bit (the (mod 64) (ftzcnt nl)))
                                                  (nl-pos (the buffer-index (+ base bit))))
                                             (declare (type (mod 64) bit))
                                             (setf nl (logand nl (1- nl))
                                                   out-fill
                                                   (,s-bline sap out-sap out-fill
                                                             line-start nl-pos
                                                             ranges ranges-len
                                                             out-delim line-delim)
                                                   line-start
                                                   (the buffer-index (1+ nl-pos))))))))))
                    (setf base (the buffer-index (+ base 64))))
           (setf (outbuf-fill out) out-fill)
           (values line-start full-end 0))))))

(defmacro %define-walk-backend (tier)
  "Define the three fused SIMD/SWAR word-walking loops specialized for TIER
(:AVX512, :AVX2, or :SWAR), using only instructions valid for TIER."
  (let ((suffix (symbol-name tier)))
    (flet ((sym (prefix) (intern (format nil "~a/~a" prefix suffix) :cut.api)))
      (let ((s-word    (sym "%WALK-WORD"))
            (s-words   (sym "%WALK-WORDS"))
            (s-bline   (sym "%PUT-BYTES-LINE"))
            (s-bwords  (sym "%WALK-BYTES-WORDS"))
            (s-u8words (sym "%WALK-UTF8-BYTES-WORDS")))
        `(progn
           (%define-walk-word-helpers ,tier)

           (defun ,s-words (plan out walk sap first full-end)
             "Handle the delimiters of the 64-byte blocks in SAP[FIRST..FULL-END)."
             (declare (type cut-plan plan)
                      (type outbuf out)
                      (type walk walk)
                      (type sb-sys:system-area-pointer sap)
                      (type buffer-index first full-end)
                      ,@(when (not (eq tier :swar))
                          `(#+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
                            (sb-ext:unpin-nil))))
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
                        (type (unsigned-byte 8) delim line-delim))
               (locally (declare (optimize (speed 3) (safety 0)))
                 (let ((cn (%broadcast-8/tier ,tier line-delim))
                       (cd (%broadcast-8/tier ,tier delim))
                       (base first))
                   (declare (type buffer-index base))
                   (loop while (< base full-end)
                         do (let ((nl 0)
                                  (dl 0))
                              (declare (type (unsigned-byte 64) nl dl))
                              (cond
                                ((walk-done walk)
                                 (let ((p base))
                                   (declare (type buffer-index p))
                                   (loop while (< p full-end)
                                         do (%with-loaded-word/tier ,tier (v0 v1 sap p)
                                              (let ((m (%loaded-mask/tier ,tier v0 v1 cn)))
                                                (declare (type (unsigned-byte 64) m))
                                                (unless (zerop m)
                                                  (setf nl m
                                                        dl (%loaded-mask/tier ,tier v0 v1 cd))
                                                  (return))))
                                            (setf p (the buffer-index (+ p 64))))
                                   (setf base p))
                                 (when (>= base full-end)
                                   (return)))
                                (t
                                 (%with-loaded-word/tier ,tier (v0 v1 sap base)
                                   (multiple-value-setq (nl dl)
                                     (%loaded-two-masks/tier ,tier v0 v1 cn cd)))))
                              (unless (zerop (logior nl dl))
                                (let ((avail (the fixnum (- out-size out-fill))))
                                  (declare (type fixnum avail))
                                  (when (> (the fixnum
                                                (+ (the fixnum (- base (walk-line-start walk)))
                                                   fast-extra))
                                           avail)
                                    (let ((need (%block-need walk base dl out-delim-len suppress ranges)))
                                      (declare (type fixnum need))
                                      (when (> need avail)
                                        (setf (outbuf-fill out) out-fill)
                                        (return-from ,s-words (values base need))))))
                                (setf out-fill
                                      (,s-word walk sap out-sap out-fill base nl dl
                                               ranges max-field out-delim
                                               line-delim suppress merge)))
                              (setf base (the buffer-index (+ base 64)))))
                   (setf (outbuf-fill out) out-fill)
                   (values full-end 0)))))

           (%define-walk-bytes-words ,s-bwords ,tier ,s-bline nil)
           (%define-walk-bytes-words ,s-u8words ,tier ,s-bline t)
           (%define-walk-ws-helpers ,tier)
           (%define-walk-ws-words ,tier)
           (%define-walk-chars-helpers ,tier)
           (%define-walk-chars-words ,tier))))))

(defmacro %define-walk-ws-helpers (tier)
  "Define inline whitespace field/line helpers specialized for TIER
(:AVX512, :AVX2, :SWAR, or NIL)."
  (let ((suffix (if tier (symbol-name tier) "SCALAR")))
    (flet ((sym (prefix) (intern (format nil "~a/~a" prefix suffix) :cut.api)))
      (let ((s-emit (sym "%WS-EMIT"))
            (s-untr (sym "%WALK-WS-UNTRIMMED-WORD"))
            (s-trim (sym "%WALK-WS-TRIMMED-WORD")))
        `(progn
           (declaim (inline ,s-emit ,s-untr ,s-trim))

           (defun ,s-emit (walk sap out-sap out-fill start end idx ranges out-delim)
             "Emit SAP[START..END) if field IDX is selected by RANGES."
             (declare (type walk walk)
                      (type sb-sys:system-area-pointer sap out-sap)
                      (type fixnum out-fill start end idx)
                      (type (simple-array fixnum (*)) ranges)
                      (type (simple-array (unsigned-byte 8) (*)) out-delim))
             (multiple-value-bind (sel where)
                 (%field-selected-p ranges idx (walk-range walk))
               (declare (type fixnum where))
               (setf (walk-range walk) where)
               (when sel
                 (when (walk-printed walk)
                   (setf out-fill (%put-octets-inline out-sap out-fill out-delim)))
                 (when (< start end)
                   (setf out-fill (%put-span-inline/tier ,tier out-sap out-fill sap start end)))
                 (setf (walk-printed walk) t)))
             out-fill)

           (defun ,s-untr (walk sap out-sap out-fill base nl ws valid-mask nbytes
                           ranges max-field out-delim line-delim suppress)
             "Process up to 64 bytes at BASE in :UNTRIMMED whitespace mode."
             (declare (type walk walk)
                      (type sb-sys:system-area-pointer sap out-sap)
                      (type fixnum out-fill base max-field)
                      (type (unsigned-byte 64) nl ws valid-mask)
                      (type (integer 1 64) nbytes)
                      (type (simple-array fixnum (*)) ranges)
                      (type (simple-array (unsigned-byte 8) (*)) out-delim)
                      (type (unsigned-byte 8) line-delim))
             (let* ((prev (logand (logior (ldb (byte 64 0) (ash ws 1))
                                          (if (walk-in-ws walk) 1 0))
                                  valid-mask))
                    (ws-start (logandc2 ws prev))
                    (ws-end (logandc2 prev (logior ws nl)))
                    (all (logior nl ws-start ws-end))
                    (events (if (walk-done walk) nl all)))
               (declare (type (unsigned-byte 64) prev ws-start ws-end all events))
               (loop until (zerop events)
                     do (let* ((bit (the (mod 64) (ftzcnt events)))
                               (pos (the fixnum (+ base bit))))
                          (declare (type (mod 64) bit)
                                   (type fixnum pos))
                          (setf events (logand events (1- events)))
                          (cond
                            ((logbitp bit nl)
                             (cond
                               ((walk-delimited walk)
                                (unless (walk-done walk)
                                  (setf out-fill
                                        (,s-emit walk sap out-sap out-fill
                                                 (if (walk-in-ws walk) pos (walk-field-start walk))
                                                 pos (walk-index walk) ranges out-delim)))
                                (setf out-fill (%put-byte-inline out-sap out-fill line-delim)))
                               ((not suppress)
                                (setf out-fill (%put-span-inline/tier ,tier out-sap out-fill sap
                                                                      (walk-line-start walk) pos)
                                      out-fill (%put-byte-inline out-sap out-fill line-delim))))
                             (%reset-walk walk (1+ pos) 1)
                             (setf events (logand all (ldb (byte 64 0)
                                                           (ash #xfffffffffffffffe bit)))))
                            ((logbitp bit ws-start)
                             (setf (walk-delimited walk) t
                                   (walk-in-ws walk) t
                                   out-fill (,s-emit walk sap out-sap out-fill
                                                     (walk-field-start walk) pos
                                                     (walk-index walk) ranges out-delim))
                             (incf (walk-index walk))
                             (when (> (walk-index walk) max-field)
                               (setf (walk-done walk) t
                                     events (logand events nl))))
                            (t
                             (setf (walk-in-ws walk) nil
                                   (walk-field-start walk) pos)))))
               (setf (walk-in-ws walk) (logbitp (the (mod 64) (1- nbytes)) ws))
               out-fill))

           (defun ,s-trim (walk sap out-sap out-fill base nl ws valid-mask nbytes
                           ranges max-field out-delim line-delim suppress)
             "Process up to 64 bytes at BASE in :TRIMMED whitespace mode."
             (declare (type walk walk)
                      (type sb-sys:system-area-pointer sap out-sap)
                      (type fixnum out-fill base max-field)
                      (type (unsigned-byte 64) nl ws valid-mask)
                      (type (integer 1 64) nbytes)
                      (type (simple-array fixnum (*)) ranges)
                      (type (simple-array (unsigned-byte 8) (*)) out-delim)
                      (type (unsigned-byte 8) line-delim))
             (let* ((tok (logandc2 valid-mask (logior ws nl)))
                    (prev-tok (logand (logior (ldb (byte 64 0) (ash tok 1))
                                              (if (walk-in-ws walk) 1 0))
                                      valid-mask))
                    (tok-start (logandc2 tok prev-tok))
                    (tok-end (logandc2 prev-tok (logior tok nl)))
                    (all (logior nl tok-start tok-end))
                    (events (if (walk-done walk) nl all)))
               (declare (type (unsigned-byte 64) tok prev-tok tok-start tok-end all events))
               (loop until (zerop events)
                     do (let* ((bit (the (mod 64) (ftzcnt events)))
                               (pos (the fixnum (+ base bit))))
                          (declare (type (mod 64) bit)
                                   (type fixnum pos))
                          (setf events (logand events (1- events)))
                          (cond
                            ((logbitp bit nl)
                             (cond
                               ((walk-delimited walk)
                                (when (and (not (walk-done walk)) (walk-in-ws walk))
                                  (setf out-fill (,s-emit walk sap out-sap out-fill
                                                          (walk-field-start walk) pos
                                                          (walk-index walk) ranges out-delim)))
                                (setf out-fill (%put-byte-inline out-sap out-fill line-delim)))
                               ((not suppress)
                                (when (= (walk-index walk) 1)
                                  (setf out-fill (%put-span-inline/tier
                                                  ,tier out-sap out-fill sap
                                                  (walk-pending-start walk)
                                                  (if (walk-in-ws walk) pos (walk-pending-end walk)))))
                                (setf out-fill (%put-byte-inline out-sap out-fill line-delim))))
                             (%reset-walk walk (1+ pos) 0)
                             (setf events (logand all (ldb (byte 64 0)
                                                           (ash #xfffffffffffffffe bit)))))
                            ((logbitp bit tok-start)
                             (let ((idx (incf (walk-index walk))))
                               (declare (type fixnum idx))
                               (setf (walk-in-ws walk) t)
                               (cond
                                 ((= idx 1)
                                  (setf (walk-pending-start walk) pos
                                        (walk-field-start walk) pos))
                                 ((= idx 2)
                                  (setf (walk-delimited walk) t
                                        out-fill (,s-emit walk sap out-sap out-fill
                                                          (walk-pending-start walk)
                                                          (walk-pending-end walk)
                                                          1 ranges out-delim)
                                        (walk-field-start walk) pos)
                                  (when (> 2 max-field)
                                    (setf (walk-done walk) t
                                          events (logand events nl))))
                                 (t
                                  (setf (walk-field-start walk) pos)))))
                            (t
                             (setf (walk-in-ws walk) nil)
                             (if (= (walk-index walk) 1)
                                 (setf (walk-pending-end walk) pos)
                                 (progn
                                   (setf out-fill (,s-emit walk sap out-sap out-fill
                                                           (walk-field-start walk) pos
                                                           (walk-index walk) ranges out-delim))
                                   (when (>= (walk-index walk) max-field)
                                     (setf (walk-done walk) t
                                           events (logand events nl)))))))))
               (setf (walk-in-ws walk) (logbitp (the (mod 64) (1- nbytes)) tok))
               out-fill)))))))

(defmacro %define-walk-ws-words (tier)
  "Define the fused whitespace SIMD/SWAR block loop for TIER."
  (let ((suffix (symbol-name tier)))
    (flet ((sym (prefix) (intern (format nil "~a/~a" prefix suffix) :cut.api)))
      (let ((s-wswords (sym "%WALK-WS-WORDS"))
            (s-untr    (sym "%WALK-WS-UNTRIMMED-WORD"))
            (s-trim    (sym "%WALK-WS-TRIMMED-WORD")))
        `(defun ,s-wswords (plan out walk sap first full-end limit)
           "Walk full 64-byte blocks in SAP[FIRST..FULL-END) in whitespace mode."
           (declare (type cut-plan plan)
                    (type outbuf out)
                    (type walk walk)
                    (type sb-sys:system-area-pointer sap)
                    (type buffer-index first full-end limit)
                    ,@(when (not (eq tier :swar))
                        `(#+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
                          (sb-ext:unpin-nil))))
           (let* ((out-sap (outbuf-sap out))
                  (out-fill (outbuf-fill out))
                  (out-size (outbuf-size out))
                  (ranges (cut-plan-ranges plan))
                  (ranges-len (length ranges))
                  (max-field (if (zerop ranges-len) 0 (aref ranges (1- ranges-len))))
                  (out-delim (the (simple-array (unsigned-byte 8) (*))
                               (cut-plan-out-delim plan)))
                  (out-delim-len (max 1 (length out-delim)))
                  (line-delim (cut-plan-line-delim plan))
                  (suppress (cut-plan-suppress plan))
                  (trimmed-p (eq (cut-plan-whitespace plan) :trimmed))
                  (utf8-p (cut-plan-utf8 plan))
                  (fast-extra (the fixnum (+ 64 (if (= out-delim-len 1)
                                                    33
                                                    (the fixnum (* 33 out-delim-len)))))))
             (declare (type sb-sys:system-area-pointer out-sap)
                      (type fixnum out-fill out-size ranges-len max-field
                            out-delim-len fast-extra)
                      (type (simple-array fixnum (*)) ranges)
                      (type (simple-array (unsigned-byte 8) (*)) out-delim)
                      (type (unsigned-byte 8) line-delim))
             (locally (declare (optimize (speed 3) (safety 0)))
               (let ((cn (%broadcast-8/tier ,tier line-delim))
                     (csp (%broadcast-8/tier ,tier 32))
                     (ctab (%broadcast-8/tier ,tier 9))
                     (base first))
                 (declare (type buffer-index base))
                 (loop while (< base full-end)
                       do (let ((nl 0)
                                (ws 0)
                                (has-nonascii nil)
                                (saved-carry (walk-ws-carry walk)))
                            (declare (type (unsigned-byte 64) nl ws)
                                     (type (integer 0 2) saved-carry))
                            (cond
                              ((walk-done walk)
                               (let ((p base))
                                 (declare (type buffer-index p))
                                 (loop while (< p full-end)
                                       do (%with-loaded-word/tier ,tier (v0 v1 sap p)
                                            (let ((m (%loaded-mask/tier ,tier v0 v1 cn)))
                                              (declare (type (unsigned-byte 64) m))
                                              (unless (zerop m)
                                                (multiple-value-setq (nl ws has-nonascii)
                                                  (%loaded-ws-masks/tier ,tier v0 v1 cn csp ctab utf8-p))
                                                (return))))
                                          (setf p (the buffer-index (+ p 64))))
                                 (setf base p
                                       (walk-ws-carry walk) 0
                                       saved-carry 0))
                               (when (>= base full-end)
                                 (return))
                               (when has-nonascii
                                 (multiple-value-bind (patched new-carry)
                                     (%patch-utf8-blanks sap base limit ws)
                                   (declare (type (unsigned-byte 64) patched)
                                            (type (integer 0 2) new-carry))
                                   (setf ws patched
                                         (walk-ws-carry walk) new-carry))))
                              (t
                               (%with-loaded-word/tier ,tier (v0 v1 sap base)
                                 (multiple-value-setq (nl ws has-nonascii)
                                   (%loaded-ws-masks/tier ,tier v0 v1 cn csp ctab utf8-p)))
                               (let ((carry saved-carry))
                                 (declare (type (integer 0 2) carry))
                                 (unless (zerop carry)
                                   (setf ws (logior ws (if (= carry 1) 1 3))
                                         (walk-ws-carry walk) 0)))
                               (when has-nonascii
                                 (multiple-value-bind (patched new-carry)
                                     (%patch-utf8-blanks sap base limit ws)
                                   (declare (type (unsigned-byte 64) patched)
                                            (type (integer 0 2) new-carry))
                                   (setf ws patched
                                         (walk-ws-carry walk) new-carry)))))
                            (let ((avail (the fixnum (- out-size out-fill))))
                              (declare (type fixnum avail))
                              (when (and (or (plusp nl) (plusp ws)
                                             (and trimmed-p (not (walk-in-ws walk))))
                                         (> (the fixnum
                                                 (+ (the fixnum (- base (if trimmed-p
                                                                            (if (walk-delimited walk)
                                                                                (walk-field-start walk)
                                                                                (if (= (walk-index walk) 1)
                                                                                    (walk-pending-start walk)
                                                                                    base))
                                                                            (walk-line-start walk))))
                                                    fast-extra))
                                            avail))
                                (let ((need (%ws-block-need walk base ws out-delim-len
                                                            suppress trimmed-p ranges)))
                                  (declare (type fixnum need))
                                  (when (> need avail)
                                    (setf (walk-ws-carry walk) saved-carry
                                          (outbuf-fill out) out-fill)
                                    (return-from ,s-wswords (values base need))))))
                            (setf out-fill
                                  (if trimmed-p
                                      (,s-trim walk sap out-sap out-fill base nl ws
                                               #xffffffffffffffff 64
                                               ranges max-field out-delim
                                               line-delim suppress)
                                      (,s-untr walk sap out-sap out-fill base nl ws
                                               #xffffffffffffffff 64
                                               ranges max-field out-delim
                                               line-delim suppress)))
                            (setf base (the buffer-index (+ base 64)))))
                 (setf (outbuf-fill out) out-fill)
                 (values full-end 0)))))))))

(defmacro %define-walk-chars-helpers (tier)
  "Define inline UTF-8 -c word walker specialized for copy TIER
(:AVX512, :AVX2, :SWAR, or NIL)."
  (let* ((suffix (if tier (symbol-name tier) "SCALAR"))
         (s-word (intern (format nil "%WALK-CHARS-WORD/~a" suffix) :cut.api)))
    `(progn
       (declaim (inline ,s-word))
       (defun ,s-word (walk sap out-sap out-fill base nl cs nbytes ascii-p
                       ranges ranges-len out-delim line-delim)
         "Process NBYTES (<= 64) from BASE in UTF-8 -c mode using NL and CS masks."
         (declare (type walk walk)
                  (type sb-sys:system-area-pointer sap out-sap)
                  (type fixnum out-fill base ranges-len)
                  (type (unsigned-byte 64) nl cs)
                  (type (integer 1 64) nbytes)
                  (type (simple-array fixnum (*)) ranges)
                  (type (or null (simple-array (unsigned-byte 8) (*))) out-delim)
                  (type (unsigned-byte 8) line-delim))
         (loop with sbit of-type (integer 0 64) = 0
               with nl-rem of-type (unsigned-byte 64) = nl
               while (< sbit nbytes)
               do (let* ((has-nl (not (zerop nl-rem)))
                         (ebit (if has-nl (the (mod 64) (ftzcnt nl-rem)) nbytes)))
                    (declare (type (integer 0 64) ebit))
                    (when has-nl
                      (setf nl-rem (logand nl-rem (1- nl-rem))))
                    (when (< sbit ebit)
                      (setf (walk-delimited walk) t)
                      (cond
                        ((walk-open walk)
                         (setf out-fill
                               (%put-span-inline/tier ,tier out-sap out-fill sap
                                                      (the fixnum (+ base sbit))
                                                      (the fixnum (+ base ebit)))))
                        ((not (walk-done walk))
                         (let* ((slice-cs
                                  (if ascii-p
                                      0
                                      (logand cs
                                              (logandc2 (if (= ebit 64)
                                                            #xffffffffffffffff
                                                            (1- (the (unsigned-byte 64)
                                                                     (ash 1 ebit))))
                                                        (1- (the (unsigned-byte 64)
                                                                 (ash 1 sbit)))))))
                                (cnt (if ascii-p
                                         (the (integer 1 64) (- ebit sbit))
                                         (the (integer 0 64) (fpopcount slice-cs))))
                                (cur (walk-index walk))
                                (end-idx (the fixnum (+ cur cnt)))
                                (r (walk-range walk))
                                (in-r (walk-in-ws walk))
                                (seg-start (the fixnum (+ base sbit)))
                                (slice-end (the fixnum (+ base ebit))))
                           (declare (type (unsigned-byte 64) slice-cs)
                                    (type (integer 0 64) cnt)
                                    (type fixnum cur end-idx r seg-start slice-end))
                           (loop while (< r ranges-len)
                                 for lo of-type fixnum = (aref ranges r)
                                 for hi of-type fixnum = (aref ranges (1+ r))
                                 do (unless in-r
                                      (when (<= end-idx lo)
                                        (return))
                                      (let ((k (the (mod 64) (- lo cur))))
                                        (declare (type (mod 64) k))
                                        (setf seg-start
                                              (if ascii-p
                                                  (the fixnum (+ base sbit k))
                                                  (the fixnum (+ base (%select-nth-bit slice-cs k))))))
                                      (when (and (walk-printed walk) out-delim)
                                        (setf out-fill (%put-octets-inline out-sap out-fill out-delim)))
                                      (setf (walk-printed walk) t
                                            in-r t)
                                      (when (= hi +open-end+)
                                        (setf out-fill (%put-span-inline/tier
                                                        ,tier out-sap out-fill sap
                                                        seg-start slice-end)
                                              (walk-open walk) t
                                              (walk-done walk) t)
                                        (return)))
                                    (cond
                                      ((< (1+ hi) end-idx)
                                       (let* ((k-end (the (mod 64) (- (1+ hi) cur)))
                                              (b-end (if ascii-p
                                                         (the fixnum (+ base sbit k-end))
                                                         (the fixnum (+ base (%select-nth-bit slice-cs k-end))))))
                                         (declare (type (mod 64) k-end)
                                                  (type fixnum b-end))
                                         (setf out-fill (%put-span-inline/tier
                                                         ,tier out-sap out-fill sap
                                                         seg-start b-end)
                                               in-r nil)
                                         (incf r 2)))
                                      ((= (1+ hi) end-idx)
                                       (setf out-fill (%put-span-inline/tier
                                                       ,tier out-sap out-fill sap
                                                       seg-start slice-end)
                                             in-r nil)
                                       (incf r 2)
                                       (return))
                                      (t
                                       (setf out-fill (%put-span-inline/tier
                                                       ,tier out-sap out-fill sap
                                                       seg-start slice-end))
                                       (return))))
                           (setf (walk-index walk) end-idx
                                 (walk-range walk) r
                                 (walk-in-ws walk) in-r)
                           (when (and (not (walk-open walk)) (>= r ranges-len))
                             (setf (walk-done walk) t))))))
                    (cond
                      (has-nl
                       (setf out-fill (%put-byte-inline out-sap out-fill line-delim))
                       (%reset-walk walk (the fixnum (+ base ebit 1)) 1)
                       (setf sbit (the (integer 0 64) (1+ ebit))))
                      (t
                       (setf sbit ebit)))))
         out-fill))))

(defmacro %define-walk-chars-words (tier)
  "Define the fused UTF-8 -c SIMD/SWAR block loop for TIER."
  (let ((suffix (symbol-name tier)))
    (flet ((sym (prefix) (intern (format nil "~a/~a" prefix suffix) :cut.api)))
      (let ((s-cwords (sym "%WALK-CHARS-WORDS"))
            (s-cword  (sym "%WALK-CHARS-WORD")))
        `(defun ,s-cwords (plan out walk sap first end)
           "Walk 64-byte blocks in SAP[FIRST..END) in UTF-8 -c mode."
           (declare (type cut-plan plan)
                    (type outbuf out)
                    (type walk walk)
                    (type sb-sys:system-area-pointer sap)
                    (type buffer-index first end)
                    ,@(when (not (eq tier :swar))
                        `(#+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
                          (sb-ext:unpin-nil))))
           (let* ((out-sap (outbuf-sap out))
                  (out-fill (outbuf-fill out))
                  (out-size (outbuf-size out))
                  (ranges (cut-plan-ranges plan))
                  (ranges-len (length ranges))
                  (out-delim (cut-plan-out-delim plan))
                  (out-delim-len (if (and out-delim (> ranges-len 2)) (length out-delim) 0))
                  (block-need (the fixnum (+ 64 (the fixnum (* 64 out-delim-len)))))
                  (line-delim (cut-plan-line-delim plan)))
             (declare (type sb-sys:system-area-pointer out-sap)
                      (type fixnum out-fill out-size ranges-len out-delim-len block-need)
                      (type (simple-array fixnum (*)) ranges)
                      (type (or null (simple-array (unsigned-byte 8) (*))) out-delim)
                      (type (unsigned-byte 8) line-delim))
             (locally (declare (optimize (speed 3) (safety 0)))
               (let ((cn (%broadcast-8/tier ,tier line-delim))
                     (base first))
                 (declare (type buffer-index base))
                 (loop while (<= (the fixnum (+ base 64)) end)
                       do (when (< (the fixnum (- out-size out-fill)) block-need)
                            (setf (outbuf-fill out) out-fill)
                            (return-from ,s-cwords (values base block-need)))
                          (cond
                            ((walk-done walk)
                             (%with-loaded-word/tier ,tier (v0 v1 sap base)
                               (let ((nl (%loaded-mask/tier ,tier v0 v1 cn)))
                                 (declare (type (unsigned-byte 64) nl))
                                 (cond
                                   ((walk-open walk)
                                    (cond
                                      ((zerop nl)
                                       (setf out-fill (%put-span-inline/tier
                                                       ,tier out-sap out-fill sap
                                                       base (the fixnum (+ base 64)))
                                             (walk-delimited walk) t
                                             base (the buffer-index (+ base 64))))
                                      (t
                                       (let* ((first-nl (the (mod 64) (ftzcnt nl)))
                                              (nl-pos (the buffer-index (+ base first-nl))))
                                         (declare (type (mod 64) first-nl))
                                         (setf out-fill (%put-span-inline/tier
                                                         ,tier out-sap out-fill sap
                                                         base nl-pos)
                                               out-fill (%put-byte-inline out-sap out-fill line-delim))
                                         (%reset-walk walk (the buffer-index (1+ nl-pos)) 1)
                                         (setf base (the buffer-index (1+ nl-pos)))))))
                                   (t
                                    (cond
                                      ((zerop nl)
                                       (setf (walk-delimited walk) t
                                             base (the buffer-index (+ base 64))))
                                      (t
                                       (let* ((first-nl (the (mod 64) (ftzcnt nl)))
                                              (nl-pos (the buffer-index (+ base first-nl))))
                                         (declare (type (mod 64) first-nl))
                                         (setf out-fill (%put-byte-inline out-sap out-fill line-delim))
                                         (%reset-walk walk (the buffer-index (1+ nl-pos)) 1)
                                         (setf base (the buffer-index (1+ nl-pos)))))))))))
                            (t
                             (%with-loaded-word/tier ,tier (v0 v1 sap base)
                               (multiple-value-bind (valid-p nl cs nbytes ascii-p)
                                   (%validate-utf8-block/tier ,tier v0 v1 cn)
                                 (declare (type (unsigned-byte 64) nl cs)
                                          (type (integer 0 64) nbytes))
                                 (cond
                                   (valid-p
                                    (setf out-fill
                                          (,s-cword walk sap out-sap out-fill base
                                                    nl cs nbytes ascii-p
                                                    ranges ranges-len out-delim line-delim)
                                          base (the buffer-index (+ base nbytes))))
                                   (t
                                    (multiple-value-bind (snl scs snbytes)
                                        (%scalar-utf8-char-starts-and-nl
                                         sap base (the fixnum (+ base 64)) end line-delim)
                                      (declare (type (unsigned-byte 64) snl scs)
                                               (type (integer 1 64) snbytes))
                                      (setf out-fill
                                            (,s-cword walk sap out-sap out-fill base
                                                      snl scs snbytes nil
                                                      ranges ranges-len out-delim line-delim)
                                            base (the buffer-index (+ base snbytes)))))))))))
                 (setf (outbuf-fill out) out-fill)
                 (values base 0)))))))))

(%define-walk-word-helpers nil)
(%define-walk-ws-helpers nil)
(%define-walk-chars-helpers nil)

#+cut-avx512bw
(%define-walk-backend :avx512)

#+cut-avx2
(%define-walk-backend :avx2)

#+cut-swar
(%define-walk-backend :swar)

(defun walk-chunk (plan out walk sap start end)
  "Walk all full 64-byte blocks in SAP[START..END). Returns the offset where
the remaining < 64-byte tail begins."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start end))
  (let ((tier (%resolve-simd-tier (cut-plan-scanner plan)))
        (full-end (the buffer-index
                       (+ start (logand (the fixnum (- end start)) -64)))))
    (declare (type buffer-index full-end))
    (unless tier
      (return-from walk-chunk start))
    (loop with pos of-type buffer-index = start
          while (and (< pos full-end) (null (outbuf-error out)))
          do (multiple-value-bind (stopped need)
                 (cond
                   #+cut-avx512bw
                   ((eq tier :avx512)
                    (%walk-words/avx512 plan out walk sap pos full-end))
                   #+cut-avx2
                   ((eq tier :avx2)
                    (%walk-words/avx2 plan out walk sap pos full-end))
                   #+cut-swar
                   ((eq tier :swar)
                    (%walk-words/swar plan out walk sap pos full-end))
                   (t (values pos 0)))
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
  "Walk the remaining bytes in SAP[START..END), normally < 64 bytes (or any
length in 64-byte slices when no SIMD/SWAR tier ran in WALK-CHUNK)."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start end))
  ;; The pointer is boxed when it is passed to a function that is not inline.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with tier = (%resolve-simd-tier (cut-plan-scanner plan))
        with ranges = (cut-plan-ranges plan)
        with ranges-len = (length ranges)
        with max-field = (if (zerop ranges-len) 0 (aref ranges (1- ranges-len)))
        with out-delim = (the (simple-array (unsigned-byte 8) (*))
                           (cut-plan-out-delim plan))
        with out-delim-len = (max 1 (length out-delim))
        with ld = (cut-plan-line-delim plan)
        with dl-byte = (cut-plan-delim plan)
        with sup = (cut-plan-suppress plan)
        with mrg = (cut-plan-merge plan)
        for pos of-type buffer-index = start then slice-end
        while (and (< pos end) (null (outbuf-error out)))
        for slice-end of-type buffer-index = (min end (the buffer-index (+ pos 64)))
        do (multiple-value-bind (nl dl)
               (%scalar-word-values sap pos slice-end ld dl-byte)
             (declare (type (unsigned-byte 64) nl dl))
             (unless (zerop (logior nl dl))
               (when (walk-open walk)
                 (%flush-open-prefix plan out walk sap pos))
               (let ((need (%block-need walk pos dl out-delim-len sup ranges)))
                 (declare (type fixnum need))
                 (when (> need (the fixnum (- (outbuf-size out) (outbuf-fill out))))
                   (outbuf-reserve out need))
                 (setf (outbuf-fill out)
                       (cond
                         #+cut-avx512bw
                         ((eq tier :avx512)
                          (%walk-word/avx512 walk sap (outbuf-sap out) (outbuf-fill out)
                                             pos nl dl ranges max-field out-delim
                                             ld sup mrg))
                         #+cut-avx2
                         ((eq tier :avx2)
                          (%walk-word/avx2 walk sap (outbuf-sap out) (outbuf-fill out)
                                           pos nl dl ranges max-field out-delim
                                           ld sup mrg))
                         #+cut-swar
                         ((eq tier :swar)
                          (%walk-word/swar walk sap (outbuf-sap out) (outbuf-fill out)
                                           pos nl dl ranges max-field out-delim
                                           ld sup mrg))
                         (t
                          (%walk-word/scalar walk sap (outbuf-sap out) (outbuf-fill out)
                                             pos nl dl ranges max-field out-delim
                                             ld sup mrg)))))))))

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
  (%reset-walk walk 0))

(defun walk-utf8-bytes-chunk (plan out sap start probe fill)
  "Cut complete lines for -b -n from SAP[START..FILL). Pure-ASCII lines stay
on SIMD; non-ASCII lines fall back to %PUT-LINE."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start probe fill))
  (let ((tier (%resolve-simd-tier (cut-plan-scanner plan)))
        (line-delim (cut-plan-line-delim plan))
        (line-start start))
    (declare (type (unsigned-byte 8) line-delim)
             (type buffer-index line-start))
    (unless tier
      (return-from walk-utf8-bytes-chunk (values start start)))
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
                 (cond
                   #+cut-avx512bw
                   ((eq tier :avx512)
                    (%walk-utf8-bytes-words/avx512 plan out sap line-start pos full-end))
                   #+cut-avx2
                   ((eq tier :avx2)
                    (%walk-utf8-bytes-words/avx2 plan out sap line-start pos full-end))
                   #+cut-swar
                   ((eq tier :swar)
                    (%walk-utf8-bytes-words/swar plan out sap line-start pos full-end))
                   (t (values line-start pos 0)))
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

(defun walk-bytes-chunk (plan out sap start probe fill)
  "Cut complete lines in bytes mode from SAP[START..FILL) using SIMD newline
scanning from (MAX START PROBE) through the last full 64-byte block. Returns
(VALUES NEW-START SCANNED-END)."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start probe fill))
  (when (cut-plan-no-partial plan)
    (return-from walk-bytes-chunk
      (walk-utf8-bytes-chunk plan out sap start probe fill)))
  (let* ((tier (%resolve-simd-tier (cut-plan-scanner plan)))
         (first (max start probe))
         (full-end (the buffer-index
                        (+ first (logand (the fixnum (- fill first)) -64)))))
    (declare (type buffer-index first full-end))
    (unless tier
      (return-from walk-bytes-chunk (values start start)))
    (loop with line-start of-type buffer-index = start
          with pos of-type buffer-index = first
          while (and (< pos full-end) (null (outbuf-error out)))
          do (multiple-value-bind (new-start stopped need)
                 (cond
                   #+cut-avx512bw
                   ((eq tier :avx512)
                    (%walk-bytes-words/avx512 plan out sap line-start pos full-end))
                   #+cut-avx2
                   ((eq tier :avx2)
                    (%walk-bytes-words/avx2 plan out sap line-start pos full-end))
                   #+cut-swar
                   ((eq tier :swar)
                    (%walk-bytes-words/swar plan out sap line-start pos full-end))
                   (t (values line-start pos 0)))
               (declare (type buffer-index new-start stopped)
                        (type fixnum need))
               (setf line-start new-start
                     pos stopped)
               (when (< pos full-end)
                 (outbuf-reserve out need)))
          finally (return (values line-start pos)))))

(defun walk-ws-chunk (plan out walk sap start end)
  "Walk full 64-byte blocks in SAP[START..END) in whitespace mode. Returns the
offset where the remaining tail begins (leaving 2 bytes of lookahead in UTF-8)."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start end))
  (let* ((tier (%resolve-simd-tier (cut-plan-scanner plan)))
         (limit (if (cut-plan-utf8 plan)
                    (max start (the fixnum (- end 2)))
                    end))
         (full-end (the buffer-index
                        (+ start (logand (the fixnum (- limit start)) -64)))))
    (declare (type buffer-index limit full-end))
    (unless tier
      (return-from walk-ws-chunk start))
    (loop with pos of-type buffer-index = start
          while (and (< pos full-end) (null (outbuf-error out)))
          do (multiple-value-bind (stopped need)
                 (cond
                   #+cut-avx512bw
                   ((eq tier :avx512)
                    (%walk-ws-words/avx512 plan out walk sap pos full-end end))
                   #+cut-avx2
                   ((eq tier :avx2)
                    (%walk-ws-words/avx2 plan out walk sap pos full-end end))
                   #+cut-swar
                   ((eq tier :swar)
                    (%walk-ws-words/swar plan out walk sap pos full-end end))
                   (t (values pos 0)))
               (declare (type buffer-index stopped)
                        (type fixnum need))
               (setf pos stopped)
               (when (< pos full-end)
                 (when (> need (the fixnum (- (outbuf-size out)
                                              (outbuf-fill out))))
                   (outbuf-reserve out need))))
          finally (return pos))))

(defun walk-ws-tail (plan out walk sap start to &optional (end to))
  "Walk remaining bytes SAP[START..TO) in 64-byte slices in whitespace mode,
peeking up to END for 3-byte UTF-8 blanks."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start to end))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with tier = (%resolve-simd-tier (cut-plan-scanner plan))
        with ranges = (cut-plan-ranges plan)
        with ranges-len = (length ranges)
        with max-field = (if (zerop ranges-len) 0 (aref ranges (1- ranges-len)))
        with out-delim = (the (simple-array (unsigned-byte 8) (*))
                           (cut-plan-out-delim plan))
        with out-delim-len = (max 1 (length out-delim))
        with ld = (cut-plan-line-delim plan)
        with sup = (cut-plan-suppress plan)
        with trimmed-p = (eq (cut-plan-whitespace plan) :trimmed)
        with utf8-p = (cut-plan-utf8 plan)
        for pos of-type buffer-index = start then slice-end
        while (and (< pos to) (null (outbuf-error out)))
        for slice-end of-type buffer-index = (min to (the buffer-index (+ pos 64)))
        for nbytes of-type (integer 1 64) = (the fixnum (- slice-end pos))
        for valid-mask of-type (unsigned-byte 64)
          = (if (= nbytes 64)
                #xffffffffffffffff
                (1- (the (unsigned-byte 64) (ash 1 nbytes))))
        do (multiple-value-bind (nl ws new-carry)
               (%scalar-ws-word-values sap pos slice-end end ld utf8-p
                                       (walk-ws-carry walk))
             (declare (type (unsigned-byte 64) nl ws)
                      (type (integer 0 2) new-carry))
             (setf (walk-ws-carry walk) new-carry)
             (let ((need (%ws-block-need walk pos ws out-delim-len sup trimmed-p ranges)))
               (declare (type fixnum need))
               (when (> need (the fixnum (- (outbuf-size out) (outbuf-fill out))))
                 (outbuf-reserve out need))
               (setf (outbuf-fill out)
                     (if trimmed-p
                         (cond
                           #+cut-avx512bw
                           ((eq tier :avx512)
                            (%walk-ws-trimmed-word/avx512
                             walk sap (outbuf-sap out) (outbuf-fill out)
                             pos nl ws valid-mask nbytes
                             ranges max-field out-delim ld sup))
                           #+cut-avx2
                           ((eq tier :avx2)
                            (%walk-ws-trimmed-word/avx2
                             walk sap (outbuf-sap out) (outbuf-fill out)
                             pos nl ws valid-mask nbytes
                             ranges max-field out-delim ld sup))
                           #+cut-swar
                           ((eq tier :swar)
                            (%walk-ws-trimmed-word/swar
                             walk sap (outbuf-sap out) (outbuf-fill out)
                             pos nl ws valid-mask nbytes
                             ranges max-field out-delim ld sup))
                           (t
                            (%walk-ws-trimmed-word/scalar
                             walk sap (outbuf-sap out) (outbuf-fill out)
                             pos nl ws valid-mask nbytes
                             ranges max-field out-delim ld sup)))
                         (cond
                           #+cut-avx512bw
                           ((eq tier :avx512)
                            (%walk-ws-untrimmed-word/avx512
                             walk sap (outbuf-sap out) (outbuf-fill out)
                             pos nl ws valid-mask nbytes
                             ranges max-field out-delim ld sup))
                           #+cut-avx2
                           ((eq tier :avx2)
                            (%walk-ws-untrimmed-word/avx2
                             walk sap (outbuf-sap out) (outbuf-fill out)
                             pos nl ws valid-mask nbytes
                             ranges max-field out-delim ld sup))
                           #+cut-swar
                           ((eq tier :swar)
                            (%walk-ws-untrimmed-word/swar
                             walk sap (outbuf-sap out) (outbuf-fill out)
                             pos nl ws valid-mask nbytes
                             ranges max-field out-delim ld sup))
                           (t
                            (%walk-ws-untrimmed-word/scalar
                             walk sap (outbuf-sap out) (outbuf-fill out)
                             pos nl ws valid-mask nbytes
                             ranges max-field out-delim ld sup)))))))))

(defun walk-ws-finish-eof (plan out walk sap end)
  "Finish any incomplete line in SAP[0..END) at EOF in whitespace mode."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum end))
  (let ((trimmed-p (eq (cut-plan-whitespace plan) :trimmed))
        (ranges (cut-plan-ranges plan))
        (out-delim (the (simple-array (unsigned-byte 8) (*))
                     (cut-plan-out-delim plan)))
        (ld (cut-plan-line-delim plan))
        (sup (cut-plan-suppress plan)))
    (when (and (null (outbuf-error out))
               (or (walk-delimited walk) (< (walk-line-start walk) end)))
      (cond
        (trimmed-p
         (cond
           ((walk-delimited walk)
            (when (and (not (walk-done walk)) (walk-in-ws walk))
              (multiple-value-bind (sel where)
                  (%field-selected-p ranges (walk-index walk) (walk-range walk))
                (setf (walk-range walk) where)
                (when sel
                  (when (walk-printed walk)
                    (outbuf-put-octets out out-delim))
                  (outbuf-put-span out sap (walk-field-start walk) end)
                  (setf (walk-printed walk) t))))
            (outbuf-put-byte out ld))
           ((not sup)
            (when (= (walk-index walk) 1)
              (let ((pend (if (walk-in-ws walk) end (walk-pending-end walk))))
                (when (< (walk-pending-start walk) pend)
                  (outbuf-put-span out sap (walk-pending-start walk) pend))))
            (outbuf-put-byte out ld))))
        (t
         (cond
           ((walk-delimited walk)
            (unless (walk-done walk)
              (multiple-value-bind (sel where)
                  (%field-selected-p ranges (walk-index walk) (walk-range walk))
                (setf (walk-range walk) where)
                (when sel
                  (when (walk-printed walk)
                    (outbuf-put-octets out out-delim))
                  (unless (walk-in-ws walk)
                    (outbuf-put-span out sap (walk-field-start walk) end))
                  (setf (walk-printed walk) t))))
            (outbuf-put-byte out ld))
           ((not sup)
            (when (< (walk-line-start walk) end)
              (outbuf-put-span out sap (walk-line-start walk) end))
            (outbuf-put-byte out ld))))))
    (%reset-walk walk 0 (if trimmed-p 0 1))))

(defun walk-chars-chunk (plan out walk sap start end)
  "Walk full 64-byte blocks in SAP[START..END) in UTF-8 -c mode. Returns the
offset where the remaining < 64-byte tail begins."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start end))
  (let ((tier (%resolve-simd-tier (cut-plan-scanner plan))))
    (unless tier
      (return-from walk-chars-chunk start))
    (loop with pos of-type buffer-index = start
          while (and (<= (the fixnum (+ pos 64)) end) (null (outbuf-error out)))
          do (multiple-value-bind (stopped need)
                 (cond
                   #+cut-avx512bw
                   ((eq tier :avx512)
                    (%walk-chars-words/avx512 plan out walk sap pos end))
                   #+cut-avx2
                   ((eq tier :avx2)
                    (%walk-chars-words/avx2 plan out walk sap pos end))
                   #+cut-swar
                   ((eq tier :swar)
                    (%walk-chars-words/swar plan out walk sap pos end))
                   (t (values pos 0)))
               (declare (type buffer-index stopped)
                        (type fixnum need))
               (setf pos stopped)
               (when (and (plusp need)
                          (<= (the fixnum (+ pos 64)) end)
                          (> need (the fixnum (- (outbuf-size out) (outbuf-fill out)))))
                 (outbuf-reserve out need)))
          finally (return pos))))

(defun walk-chars-tail (plan out walk sap start limit &optional (end limit))
  "Walk SAP[START..LIMIT) in <= 64-byte slices in UTF-8 -c mode, decoding
UTF-8 against END so valid sequences crossing LIMIT are deferred. Returns the
offset actually consumed."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start limit end))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with tier = (%resolve-simd-tier (cut-plan-scanner plan))
        with ranges = (cut-plan-ranges plan)
        with ranges-len = (length ranges)
        with out-delim = (cut-plan-out-delim plan)
        with block-need = (the fixnum
                               (+ 64 (the fixnum
                                          (* 64 (if (and out-delim (> ranges-len 2))
                                                    (length out-delim)
                                                    0)))))
        with ld = (cut-plan-line-delim plan)
        with pos of-type buffer-index = start
        while (and (< pos limit) (null (outbuf-error out)))
        do (let ((slice-end (min limit (the buffer-index (+ pos 64)))))
             (declare (type buffer-index slice-end))
             (multiple-value-bind (nl cs nbytes)
                 (%scalar-utf8-char-starts-and-nl sap pos slice-end end ld)
               (declare (type (unsigned-byte 64) nl cs)
                        (type (integer 1 64) nbytes))
               (when (> block-need (the fixnum (- (outbuf-size out) (outbuf-fill out))))
                 (outbuf-reserve out block-need))
               (setf (outbuf-fill out)
                     (cond
                       #+cut-avx512bw
                       ((eq tier :avx512)
                        (%walk-chars-word/avx512
                         walk sap (outbuf-sap out) (outbuf-fill out)
                         pos nl cs nbytes nil ranges ranges-len out-delim ld))
                       #+cut-avx2
                       ((eq tier :avx2)
                        (%walk-chars-word/avx2
                         walk sap (outbuf-sap out) (outbuf-fill out)
                         pos nl cs nbytes nil ranges ranges-len out-delim ld))
                       #+cut-swar
                       ((eq tier :swar)
                        (%walk-chars-word/swar
                         walk sap (outbuf-sap out) (outbuf-fill out)
                         pos nl cs nbytes nil ranges ranges-len out-delim ld))
                       (t
                        (%walk-chars-word/scalar
                         walk sap (outbuf-sap out) (outbuf-fill out)
                         pos nl cs nbytes nil ranges ranges-len out-delim ld))))
               (setf pos (the buffer-index (+ pos nbytes)))))
        finally (return pos)))

(defun walk-chars-finish-eof (plan out walk sap end)
  "Finish any incomplete line in UTF-8 -c mode at EOF."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum end)
           (ignore sap end))
  (when (and (null (outbuf-error out)) (walk-delimited walk))
    (outbuf-put-byte out (cut-plan-line-delim plan)))
  (%reset-walk walk 0 1))

;;; walk.cl ends here

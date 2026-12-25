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

(declaim (inline %flush-open-prefix %block-need %ws-block-need
                 %resolve-simd-tier
                 %reset-walk %walk-keep-from %walk-ws-keep-from
                 %ws-holdback-end
                 %shift-ws-walk-offsets %select-nth-bit %chars-holdback-end))

(declaim (inline %undelimited-held-need %pending-need %current-field-need
                 %ws-open-field-need %ws-trimmed-held-need
                 %ws-untrimmed-held-need))

(declaim (inline %max-field %chars-block-need))

(defun %max-field (ranges)
  "Return the highest number that RANGES select, or 0 if they are empty."
  (declare (type (simple-array fixnum (*)) ranges))
  (if (zerop (length ranges))
      0
      (aref ranges (1- (length ranges)))))

(defun %chars-block-need (out-delim ranges-len)
  "Return how much room we need in the output to cut 64 bytes in -c mode."
  (declare (type (or null (simple-array (unsigned-byte 8) (*))) out-delim)
           (type fixnum ranges-len))
  (the fixnum
       (+ 64 (the fixnum (* 64 (if (and out-delim (> ranges-len 2))
                                   (length out-delim)
                                   0))))))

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
    ((and (>= (- fill start) 2)
          (<= #xe1 (sb-sys:sap-ref-8 sap (- fill 2)) #xe3))
     (- fill 2))
    (t fill)))

(defun %walk-ws-keep-from (plan walk tail-end)
  "Earliest offset in SAP[0..TAIL-END) that must be retained across reads for a
whitespace plan. Drops leading blanks, interior blank runs, and unselected
fields."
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
                  (%field-selected-p ranges (walk-index walk)
                                     (walk-range walk))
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
                  (%field-selected-p ranges (walk-index walk)
                                     (walk-range walk))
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
           (walk-field-start walk)
           (max 0 (- (walk-field-start walk) keep-from))))
    (t
     (setf (walk-line-start walk) 0
           (walk-field-start walk) 0))))

(defun %undelimited-held-need (walk base delims suppress ranges)
  "Return how much room to reserve for the part of the line before BASE, when
the line has no field delimiter yet.  DELIMS has a bit set for each delimiter
in the block at BASE."
  (declare (type walk walk)
           (type fixnum base)
           (type (unsigned-byte 64) delims)
           (type (simple-array fixnum (*)) ranges))
  (if (and suppress
           (or (zerop delims)
               (not (%field-selected-p ranges 1 0))))
      0
      (the fixnum (- base (walk-line-start walk)))))

(defun %ws-open-field-need (walk base out-delim-len)
  "Return how much room to reserve for the field that is still open at BASE,
and for the output delimiter in front of it."
  (declare (type walk walk)
           (type fixnum base out-delim-len))
  (the fixnum
       (+ (if (walk-printed walk) out-delim-len 0)
          (the fixnum (- base (walk-field-start walk))))))

(defun %ws-trimmed-held-need (walk base out-delim-len suppress ranges)
  "Return how much room to reserve in :TRIMMED mode for the bytes before BASE
that we have not written yet."
  (declare (type walk walk)
           (type fixnum base out-delim-len)
           (type (simple-array fixnum (*)) ranges))
  ;; In this mode WALK-IN-WS is true inside a token, not inside blanks.
  (cond
    ((walk-delimited walk)
     (if (and (walk-in-ws walk) (not (walk-done walk)))
         (%ws-open-field-need walk base out-delim-len)
         0))
    ;; The line has no delimiter.  We hold nothing if it has no token yet, or
    ;; if we are going to drop it.
    ((or (/= (walk-index walk) 1)
         (and suppress (not (%field-selected-p ranges 1 0))))
     0)
    ((walk-in-ws walk)
     (the fixnum (- base (walk-pending-start walk))))
    (t
     (the fixnum (- (walk-pending-end walk) (walk-pending-start walk))))))

(defun %ws-untrimmed-held-need (walk base ws-word out-delim-len
                                suppress ranges)
  "Return how much room to reserve in :UNTRIMMED mode for the bytes before BASE
that we have not written yet."
  (declare (type walk walk)
           (type fixnum base out-delim-len)
           (type (unsigned-byte 64) ws-word)
           (type (simple-array fixnum (*)) ranges))
  (cond
    ((not (walk-delimited walk))
     (%undelimited-held-need walk base ws-word suppress ranges))
    ((or (walk-done walk) (walk-in-ws walk)) 0)
    (t (%ws-open-field-need walk base out-delim-len))))

(defun %ws-block-need (walk base ws-word out-delim-len
                       suppress trimmed-p ranges)
  "Upper bound on bytes emitted while walking up to 64 bytes starting at BASE."
  (declare (type walk walk)
           (type fixnum base out-delim-len)
           (type (unsigned-byte 64) ws-word)
           (type (simple-array fixnum (*)) ranges))
  ;; We need room for the held bytes, the 64 bytes of the block, and up to 33
  ;; output delimiters.
  (the fixnum
       (+ (the fixnum
               (if trimmed-p
                   (%ws-trimmed-held-need walk base out-delim-len
                                          suppress ranges)
                   (%ws-untrimmed-held-need walk base ws-word out-delim-len
                                            suppress ranges)))
          64
          (the fixnum (* 33 out-delim-len)))))

(defun %resolve-simd-tier (scanner)
  "Resolve CUT-PLAN-SCANNER (:AVX512, :AVX2, :SWAR, T, or NIL) to a runtime
tier."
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

(defun %pending-need (walk base out-delim-len)
  "Return how much room to reserve for the selected fields that we are holding
back."
  (declare (type walk walk)
           (type fixnum base out-delim-len))
  (if (plusp (walk-pending-index walk))
      (the fixnum
           (+ (if (walk-printed walk) out-delim-len 0)
              (the fixnum
                   (- (if (walk-open walk) base (walk-pending-end walk))
                      (walk-pending-start walk)))))
      0))

(defun %current-field-need (walk base out-delim-len)
  "Return how much room to reserve for the field that BASE is in, and for the
output delimiter in front of it."
  (declare (type walk walk)
           (type fixnum base out-delim-len))
  (if (walk-done walk)
      0
      (the fixnum
           (+ (if (or (walk-printed walk)
                      (plusp (walk-pending-index walk)))
                  out-delim-len
                  0)
              (the fixnum (- base (walk-field-start walk)))))))

(defun %block-need (walk base dl-word out-delim-len suppress ranges)
  "Tight upper bound on how many bytes the walk may write while handling the 64
bytes from BASE on. Called only when the fast line-start bound does not fit."
  (declare (type walk walk)
           (type fixnum base out-delim-len)
           (type (unsigned-byte 64) dl-word)
           (type (simple-array fixnum (*)) ranges))
  ;; We need room for the held bytes, the 64 bytes of the block, and whatever
  ;; longer output delimiters add.
  (the fixnum
       (+ (the fixnum
               (if (walk-delimited walk)
                   (the fixnum
                        (+ (%pending-need walk base out-delim-len)
                           (%current-field-need walk base out-delim-len)))
                   (%undelimited-held-need walk base dl-word suppress ranges)))
          64
          ;; A one byte delimiter takes no more room than the one it replaces.
          (the fixnum
               (if (= out-delim-len 1)
                   0
                   (* (fpopcount dl-word) out-delim-len))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %tier-symbol (prefix tier)
    "Return the name of the walker for TIER.  The name starts with PREFIX."
    (intern (format nil "~a/~a" prefix
                    (if tier (symbol-name tier) "SCALAR"))
            :cut.api))

  (defun %unpin-nil-declaration (tier)
    "Return the declarations that a walker for vector TIER needs, if any."
    (unless (eq tier :swar)
      '(#+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT") '(and) '(or))
        (sb-ext:unpin-nil))))

  (defun %unpin-thread-declaration (tier)
    "Return the declarations that unpin the thread for vector TIER, if any."
    (unless (eq tier :swar)
      '(#+#.(cl:if (cl:find-symbol "UNPIN-THREAD" "SB-EXT") '(and) '(or))
        (sb-ext:unpin-thread)))))

(defmacro %define-flush-pending (name tier)
  "Define NAME, the TIER version of the function that writes the held fields."
  `(defun ,name (walk sap out-sap out-fill out-delim)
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
     out-fill))

(defmacro %define-emit-field (name s-flush)
  "Define NAME, which holds back a selected field.  It uses S-FLUSH to write."
  `(defun ,name (walk sap out-sap out-fill end ranges out-delim merge)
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
     out-fill))

(defmacro %define-end-field (name s-emit)
  "Define NAME, which handles a field delimiter.  It calls S-EMIT for the field
that the delimiter ends."
  `(defun ,name (walk sap out-sap out-fill position ranges out-delim merge)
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
     out-fill))

(defmacro %define-end-line (name tier s-emit s-flush)
  "Define NAME, the TIER version of the function that handles a line
delimiter."
  `(defun ,name (walk sap out-sap out-fill position ranges out-delim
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
     out-fill))

(defmacro %skip-within-word (walk (events dl-line base) (idx lo skip))
  "Skip the field delimiters in DL-LINE that come before field LO.  LO is SKIP
fields after field IDX."
  `(let ((cnt (fpopcount ,dl-line)))
     (declare (type (integer 1 64) cnt))
     (setf (walk-delimited ,walk) t)
     (cond
       ((> ,skip cnt)
        (setf (walk-index ,walk) (the fixnum (+ ,idx cnt))
              (walk-field-start ,walk) (the fixnum (+ ,base 64))
              ,events (logxor ,events ,dl-line)))
       ((= ,skip cnt)
        (setf (walk-index ,walk) ,lo
              (walk-field-start ,walk)
              (the fixnum (+ ,base (the (integer 1 64)
                                        (integer-length ,dl-line))))
              ,events (logxor ,events ,dl-line)))
       (t
        (loop repeat (the fixnum (1- ,skip))
              do (setf ,events (logand ,events (1- ,events))))
        (let ((bit (the (mod 64) (ftzcnt ,events))))
          (declare (type (mod 64) bit))
          (setf ,events (logand ,events (1- ,events))
                (walk-index ,walk) ,lo
                (walk-field-start ,walk)
                (the fixnum (+ ,base 1 bit))))))))

(defmacro %skip-unselected-fields (walk (events nl base) (ranges ranges-len)
                                   next)
  "If the next selected field is further on in the line, pass the delimiters
before it all at once and go to the tag NEXT."
  `(let ((idx (walk-index ,walk))
         (r (walk-range ,walk)))
     (declare (type fixnum idx r))
     (loop while (and (< r ,ranges-len) (< (aref ,ranges (1+ r)) idx))
           do (incf r 2))
     (setf (walk-range ,walk) r)
     (when (and (< r ,ranges-len) (< idx (aref ,ranges r)))
       (let* ((lo (aref ,ranges r))
              (skip (the fixnum (- lo idx)))
              (nl-rem (logand ,events ,nl))
              (dl-line (if (zerop nl-rem)
                           ,events
                           (logand ,events
                                   (1- (logand nl-rem
                                               (ldb (byte 64 0)
                                                    (- nl-rem))))))))
         (declare (type fixnum lo skip)
                  (type (unsigned-byte 64) nl-rem dl-line))
         (unless (zerop dl-line)
           (%skip-within-word ,walk (,events dl-line ,base) (idx lo skip))
           (go ,next))))))

(defmacro %handle-next-delimiter (s-eline s-efield walk (sap out-sap out-fill)
                                  (base events nl all)
                                  (ranges max-field out-delim line-delim
                                   suppress merge))
  "Handle the first delimiter that is left in the mask EVENTS."
  `(let ((bit (the (mod 64) (ftzcnt ,events))))
     (declare (type (mod 64) bit))
     (setf ,events (logand ,events (1- ,events)))
     (cond
       ((logbitp bit ,nl)
        (setf ,out-fill (,s-eline ,walk ,sap ,out-sap ,out-fill
                                  (the fixnum (+ ,base bit))
                                  ,ranges ,out-delim ,line-delim
                                  ,suppress ,merge))
        (setf ,events
              (logand ,all
                      (ldb (byte 64 0) (ash #xfffffffffffffffe bit)))))
       (t
        (setf ,out-fill (,s-efield ,walk ,sap ,out-sap ,out-fill
                                   (the fixnum (+ ,base bit))
                                   ,ranges ,out-delim ,merge))
        (when (or (walk-open ,walk)
                  (> (walk-index ,walk) ,max-field))
          (setf (walk-done ,walk) t
                ,events (logand ,events ,nl)))))))

(defmacro %define-walk-word (name s-eline s-efield)
  "Define NAME, which walks the delimiters of a 64 byte block.  It calls
S-ELINE for line delimiters and S-EFIELD for field delimiters."
  `(defun ,name (walk sap out-sap out-fill base nl dl ranges max-field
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
           with events of-type (unsigned-byte 64)
             = (if (walk-done walk) nl all)
           until (zerop events)
           do (tagbody
                 (unless (walk-done walk)
                   (%skip-unselected-fields walk (events nl base)
                                            (ranges ranges-len) next-iter))
                 (%handle-next-delimiter
                  ,s-eline ,s-efield walk (sap out-sap out-fill)
                  (base events nl all)
                  (ranges max-field out-delim line-delim suppress merge))
               next-iter))
     out-fill))

(defmacro %define-put-bytes-line (name tier)
  "Define NAME, the TIER version of the function that writes the selected bytes
of one line."
  `(defun ,name (sap out-sap out-fill start end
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
                     (the fixnum (+ start (min (aref ranges 1) len))))))))
         (t
          (loop with printed = nil
                for i of-type fixnum from 0 below ranges-len by 2
                for lo of-type fixnum = (aref ranges i)
                while (<= lo len)
                do (when (and printed out-delim)
                     (setf out-fill
                           (%put-octets-inline out-sap out-fill out-delim)))
                   (setf out-fill
                         (%put-span-inline/tier
                          ,tier out-sap out-fill sap
                          (the fixnum (+ start lo -1))
                          (the fixnum (+ start
                                         (min (aref ranges (1+ i)) len))))
                         printed t)))))
     (%put-byte-inline out-sap out-fill line-delim)))

(defmacro %define-walk-word-helpers (tier)
  "Define inline field/line walk helpers specialized for copy TIER
(:AVX512, :AVX2, :SWAR, or NIL)."
  (let ((s-flush  (%tier-symbol "%FLUSH-PENDING" tier))
        (s-emit   (%tier-symbol "%EMIT-FIELD" tier))
        (s-efield (%tier-symbol "%END-FIELD" tier))
        (s-eline  (%tier-symbol "%END-LINE" tier))
        (s-word   (%tier-symbol "%WALK-WORD" tier))
        (s-bline  (%tier-symbol "%PUT-BYTES-LINE" tier)))
    `(progn
       (declaim (inline ,s-flush ,s-emit ,s-efield ,s-eline ,s-word ,s-bline))
       (%define-flush-pending ,s-flush ,tier)
       (%define-emit-field ,s-emit ,s-flush)
       (%define-end-field ,s-efield ,s-emit)
       (%define-end-line ,s-eline ,tier ,s-emit ,s-flush)
       (%define-walk-word ,s-word ,s-eline ,s-efield)
       (%define-put-bytes-line ,s-bline ,tier))))

(defmacro %put-newline-lines (s-bline (sap out-sap) (out out-fill out-size)
                              (nl base line-start)
                              (ranges ranges-len max-byte per-line-extra
                               out-delim line-delim)
                              name)
  "Cut the lines that end at the newlines in the mask NL of the block at BASE.
Return from NAME if they may not fit in what is left of OUT."
  `(unless (zerop ,nl)
     (let* ((pre (min (the fixnum (- ,base ,line-start)) ,max-byte))
            (extra (if (zerop ,per-line-extra)
                       0
                       (the fixnum (* (fpopcount ,nl) ,per-line-extra))))
            (need (the fixnum (+ pre 64 extra))))
       (declare (type fixnum pre extra need))
       (when (> need (the fixnum (- ,out-size ,out-fill)))
         (setf (outbuf-fill ,out) ,out-fill)
         (return-from ,name (values ,line-start ,base need))))
     (loop until (zerop ,nl)
           do (let* ((bit (the (mod 64) (ftzcnt ,nl)))
                     (nl-pos (the buffer-index (+ ,base bit))))
                (declare (type (mod 64) bit))
                (setf ,nl (logand ,nl (1- ,nl))
                      ,out-fill
                      (,s-bline ,sap ,out-sap ,out-fill
                                ,line-start nl-pos
                                ,ranges ,ranges-len
                                ,out-delim ,line-delim)
                      ,line-start
                      (the buffer-index (1+ nl-pos)))))))

(defmacro %walk-bytes-block (tier name s-bline utf8-p (sap base cn)
                             (out out-sap out-fill out-size)
                             (line-start ranges ranges-len max-byte
                              per-line-extra out-delim line-delim))
  "Cut the lines that end in the block at BASE.  When UTF8-P is true, return
from NAME with a need of -1 if the block has bytes above 127."
  (let ((put-lines
          `(%put-newline-lines
            ,s-bline (,sap ,out-sap) (,out ,out-fill ,out-size)
            (nl ,base ,line-start)
            (,ranges ,ranges-len ,max-byte ,per-line-extra ,out-delim
             ,line-delim)
            ,name)))
    `(%with-loaded-word/tier ,tier (v0 v1 ,sap ,base)
       ,(if utf8-p
            `(multiple-value-bind (has-nonascii nl)
                 (%loaded-nonascii-and-mask/tier ,tier v0 v1 ,cn)
               (declare (type (unsigned-byte 64) nl))
               (when has-nonascii
                 (setf (outbuf-fill ,out) ,out-fill)
                 (return-from ,name (values ,line-start ,base -1)))
               ,put-lines)
            `(let ((nl (%loaded-mask/tier ,tier v0 v1 ,cn)))
               (declare (type (unsigned-byte 64) nl))
               ,put-lines)))))

(defmacro %define-walk-bytes-words (name tier s-bline utf8-p)
  "Define a fused bytes-mode SIMD/SWAR line walker for TIER. When UTF8-P is
true, bail out with NEED = -1 whenever a 64-byte block contains bytes >= 128."
  `(defun ,name (plan out sap line-start first full-end)
       ,(if utf8-p
            "ASCII-fast-path SIMD/SWAR walker for UTF-8 -c / -b -n."
            "Cut the complete lines that end in SAP[FIRST..FULL-END).")
       (declare (type cut-plan plan)
                (type outbuf out)
                (type sb-sys:system-area-pointer sap)
                (type buffer-index line-start first full-end)
                ,@(%unpin-nil-declaration tier)
                ,@(when utf8-p (%unpin-thread-declaration tier)))
       (let* ((out-sap (outbuf-sap out))
              (out-fill (outbuf-fill out))
              (out-size (outbuf-size out))
              (ranges (cut-plan-ranges plan))
              (ranges-len (length ranges))
              (max-byte (if (zerop ranges-len)
                            0
                            (aref ranges (1- ranges-len))))
              (out-delim (cut-plan-out-delim plan))
              (per-line-extra (if (and out-delim (> ranges-len 2))
                                  (the fixnum
                                       (* (the fixnum (1- (ash ranges-len -1)))
                                          (length out-delim)))
                                  0))
              (line-delim (cut-plan-line-delim plan)))
         (declare (type sb-sys:system-area-pointer out-sap)
                  (type fixnum out-fill out-size ranges-len max-byte
                        per-line-extra)
                  (type (simple-array fixnum (*)) ranges)
                  (type (or null (simple-array (unsigned-byte 8) (*)))
                        out-delim)
                  (type (unsigned-byte 8) line-delim))
         (locally (declare (optimize (speed 3) (safety 0)))
           (let ((cn (%broadcast-8/tier ,tier line-delim))
                 (base first))
             (declare (type buffer-index base))
             (loop while (< base full-end)
                   do (%walk-bytes-block
                       ,tier ,name ,s-bline ,utf8-p (sap base cn)
                       (out out-sap out-fill out-size)
                       (line-start ranges ranges-len max-byte per-line-extra
                        out-delim line-delim))
                      (setf base (the buffer-index (+ base 64))))
             (setf (outbuf-fill out) out-fill)
             (values line-start full-end 0))))))

(defmacro %skip-to-newline (tier (sap base full-end) (cn cd) (nl dl))
  "Move BASE to the next block with a line delimiter and get its masks, when no
more of the line is selected.  Return from the enclosing loop if there is none."
  `(progn
     (let ((p ,base))
       (declare (type buffer-index p))
       (loop while (< p ,full-end)
             do (%with-loaded-word/tier ,tier (v0 v1 ,sap p)
                  (let ((m (%loaded-mask/tier ,tier v0 v1 ,cn)))
                    (declare (type (unsigned-byte 64) m))
                    (unless (zerop m)
                      (setf ,nl m
                            ,dl (%loaded-mask/tier ,tier v0 v1 ,cd))
                      (return))))
                (setf p (the buffer-index (+ p 64))))
       (setf ,base p))
     (when (>= ,base ,full-end)
       (return))))

(declaim (inline %fast-need))

(defun %fast-need (start base fast-extra)
  "Return a quick upper bound on the room needed for the block at BASE, when
the bytes from START on may still be written."
  (declare (type fixnum start base fast-extra))
  (the fixnum (+ (the fixnum (- base start)) fast-extra)))

(defmacro %walk-return-if-full (name walk (out out-fill out-size) (base dl)
                                (ranges out-delim-len fast-extra suppress))
  "Return from NAME if the block at BASE may not fit in what is left of OUT."
  `(let ((avail (the fixnum (- ,out-size ,out-fill))))
     (declare (type fixnum avail))
     (when (> (%fast-need (walk-line-start ,walk) ,base ,fast-extra) avail)
       (let ((need (%block-need ,walk ,base ,dl ,out-delim-len
                                ,suppress ,ranges)))
         (declare (type fixnum need))
         (when (> need avail)
           (setf (outbuf-fill ,out) ,out-fill)
           (return-from ,name (values ,base need)))))))

(defmacro %walk-block (tier name s-word walk (sap base full-end)
                       (out out-sap out-fill out-size) (cn cd)
                       (ranges max-field out-delim out-delim-len fast-extra
                        line-delim suppress merge))
  "Handle the delimiters of the block at BASE, moving BASE past lines that have
nothing more to select."
  `(let ((nl 0)
         (dl 0))
     (declare (type (unsigned-byte 64) nl dl))
     (cond
       ((walk-done ,walk)
        (%skip-to-newline ,tier (,sap ,base ,full-end) (,cn ,cd) (nl dl)))
       (t
        (%with-loaded-word/tier ,tier (v0 v1 ,sap ,base)
          (multiple-value-setq (nl dl)
            (%loaded-two-masks/tier ,tier v0 v1 ,cn ,cd)))))
     (unless (zerop (logior nl dl))
       (%walk-return-if-full ,name ,walk (,out ,out-fill ,out-size) (,base dl)
                             (,ranges ,out-delim-len ,fast-extra ,suppress))
       (setf ,out-fill
             (,s-word ,walk ,sap ,out-sap ,out-fill ,base nl dl
                      ,ranges ,max-field ,out-delim
                      ,line-delim ,suppress ,merge)))))

(defmacro %define-walk-words (name tier s-word)
  "Define NAME, the TIER walker that cuts fields and lines a block at a time."
  `(defun ,name (plan out walk sap first full-end)
     "Handle the delimiters of the 64-byte blocks in SAP[FIRST..FULL-END)."
     (declare (type cut-plan plan)
              (type outbuf out)
              (type walk walk)
              (type sb-sys:system-area-pointer sap)
              (type buffer-index first full-end)
              ,@(%unpin-nil-declaration tier))
     (let* ((out-sap (outbuf-sap out))
            (out-fill (outbuf-fill out))
            (out-size (outbuf-size out))
            (ranges (cut-plan-ranges plan))
            (max-field (%max-field ranges))
            (delim (cut-plan-delim plan))
            (out-delim (the (simple-array (unsigned-byte 8) (*))
                         (cut-plan-out-delim plan)))
            (out-delim-len (max 1 (length out-delim)))
            (fast-extra (if (= out-delim-len 1)
                            64
                            (the fixnum
                                 (+ 64 (the fixnum (* 66 out-delim-len))))))
            (line-delim (cut-plan-line-delim plan))
            (suppress (cut-plan-suppress plan))
            (merge (cut-plan-merge plan)))
       (declare (type sb-sys:system-area-pointer out-sap)
                (type fixnum out-fill out-size max-field out-delim-len
                      fast-extra)
                (type (simple-array fixnum (*)) ranges)
                (type (simple-array (unsigned-byte 8) (*)) out-delim)
                (type (unsigned-byte 8) delim line-delim))
       (locally (declare (optimize (speed 3) (safety 0)))
         (let ((cn (%broadcast-8/tier ,tier line-delim))
               (cd (%broadcast-8/tier ,tier delim))
               (base first))
           (declare (type buffer-index base))
           (loop while (< base full-end)
                 do (%walk-block
                     ,tier ,name ,s-word walk (sap base full-end)
                     (out out-sap out-fill out-size) (cn cd)
                     (ranges max-field out-delim out-delim-len fast-extra
                      line-delim suppress merge))
                    (setf base (the buffer-index (+ base 64))))
           (setf (outbuf-fill out) out-fill)
           (values full-end 0))))))

(defmacro %define-walk-backend (tier)
  "Define the fused SIMD/SWAR word-walking loops specialized for TIER
(:AVX512, :AVX2, or :SWAR), using only instructions valid for TIER."
  (let ((s-word    (%tier-symbol "%WALK-WORD" tier))
        (s-words   (%tier-symbol "%WALK-WORDS" tier))
        (s-bline   (%tier-symbol "%PUT-BYTES-LINE" tier))
        (s-bwords  (%tier-symbol "%WALK-BYTES-WORDS" tier))
        (s-u8words (%tier-symbol "%WALK-UTF8-BYTES-WORDS" tier)))
    `(progn
       (%define-walk-word-helpers ,tier)
       (%define-walk-words ,s-words ,tier ,s-word)
       (%define-walk-bytes-words ,s-bwords ,tier ,s-bline nil)
       (%define-walk-bytes-words ,s-u8words ,tier ,s-bline t)
       (%define-walk-ws-helpers ,tier)
       (%define-walk-ws-words ,tier)
       (%define-walk-chars-helpers ,tier)
       (%define-walk-chars-words ,tier))))

(defmacro %define-ws-emit (name tier)
  "Define NAME, the TIER version of the function that writes a whitespace
separated field."
  `(defun ,name (walk sap out-sap out-fill start end idx ranges out-delim)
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
           (setf out-fill (%put-span-inline/tier
                           ,tier out-sap out-fill sap start end)))
         (setf (walk-printed walk) t)))
     out-fill))

(defmacro %ws-untrimmed-newline (tier s-emit walk (sap out-sap out-fill) pos
                                 (ranges out-delim line-delim suppress))
  "Finish the line that ends at POS in :UNTRIMMED mode."
  `(cond
     ((walk-delimited ,walk)
      (unless (walk-done ,walk)
        (setf ,out-fill
              (,s-emit ,walk ,sap ,out-sap ,out-fill
                       (if (walk-in-ws ,walk) ,pos (walk-field-start ,walk))
                       ,pos (walk-index ,walk) ,ranges ,out-delim)))
      (setf ,out-fill (%put-byte-inline ,out-sap ,out-fill ,line-delim)))
     ((not ,suppress)
      (setf ,out-fill (%put-span-inline/tier ,tier ,out-sap ,out-fill ,sap
                                             (walk-line-start ,walk) ,pos)
            ,out-fill (%put-byte-inline ,out-sap ,out-fill ,line-delim)))))

(defmacro %ws-untrimmed-run-start (s-emit walk (sap out-sap out-fill) pos
                                   (ranges out-delim max-field) (events nl))
  "Handle a run of blanks that starts at POS in :UNTRIMMED mode."
  `(progn
     (setf (walk-delimited ,walk) t
           (walk-in-ws ,walk) t
           ,out-fill (,s-emit ,walk ,sap ,out-sap ,out-fill
                              (walk-field-start ,walk) ,pos
                              (walk-index ,walk) ,ranges ,out-delim))
     (incf (walk-index ,walk))
     (when (> (walk-index ,walk) ,max-field)
       (setf (walk-done ,walk) t
             ,events (logand ,events ,nl)))))

(defmacro %define-walk-ws-untrimmed-word (name tier s-emit)
  "Define NAME, the TIER version of the word walker for :UNTRIMMED whitespace
mode."
  `(defun ,name (walk sap out-sap out-fill base nl ws valid-mask nbytes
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
                     (%ws-untrimmed-newline
                      ,tier ,s-emit walk (sap out-sap out-fill) pos
                      (ranges out-delim line-delim suppress))
                     (%reset-walk walk (1+ pos) 1)
                     (setf events
                           (logand all (ldb (byte 64 0)
                                            (ash #xfffffffffffffffe bit)))))
                    ((logbitp bit ws-start)
                     (%ws-untrimmed-run-start
                      ,s-emit walk (sap out-sap out-fill) pos
                      (ranges out-delim max-field) (events nl)))
                    (t
                     (setf (walk-in-ws walk) nil
                           (walk-field-start walk) pos)))))
       (setf (walk-in-ws walk) (logbitp (the (mod 64) (1- nbytes)) ws))
       out-fill)))

(defmacro %ws-trimmed-newline (tier s-emit walk (sap out-sap out-fill) pos
                               (ranges out-delim line-delim suppress))
  "Finish the line that ends at POS in :TRIMMED mode."
  `(cond
     ((walk-delimited ,walk)
      (when (and (not (walk-done ,walk)) (walk-in-ws ,walk))
        (setf ,out-fill (,s-emit ,walk ,sap ,out-sap ,out-fill
                                 (walk-field-start ,walk) ,pos
                                 (walk-index ,walk) ,ranges ,out-delim)))
      (setf ,out-fill (%put-byte-inline ,out-sap ,out-fill ,line-delim)))
     ((not ,suppress)
      (when (= (walk-index ,walk) 1)
        (setf ,out-fill (%put-span-inline/tier
                         ,tier ,out-sap ,out-fill ,sap
                         (walk-pending-start ,walk)
                         (if (walk-in-ws ,walk)
                             ,pos
                             (walk-pending-end ,walk)))))
      (setf ,out-fill (%put-byte-inline ,out-sap ,out-fill ,line-delim)))))

(defmacro %ws-token-start (s-emit walk (sap out-sap out-fill) pos
                           (ranges out-delim max-field) (events nl))
  "Handle a token that starts at POS in :TRIMMED mode.  We hold the first field
back until the second one starts, because the line only counts as delimited
from then on."
  `(let ((idx (incf (walk-index ,walk))))
     (declare (type fixnum idx))
     (setf (walk-in-ws ,walk) t)
     (cond
       ((= idx 1)
        (setf (walk-pending-start ,walk) ,pos
              (walk-field-start ,walk) ,pos))
       ((= idx 2)
        (setf (walk-delimited ,walk) t
              ,out-fill (,s-emit ,walk ,sap ,out-sap ,out-fill
                                 (walk-pending-start ,walk)
                                 (walk-pending-end ,walk)
                                 1 ,ranges ,out-delim)
              (walk-field-start ,walk) ,pos)
        (when (> 2 ,max-field)
          (setf (walk-done ,walk) t
                ,events (logand ,events ,nl))))
       (t
        (setf (walk-field-start ,walk) ,pos)))))

(defmacro %ws-token-end (s-emit walk (sap out-sap out-fill) pos
                         (ranges out-delim max-field) (events nl))
  "Handle a token that ends at POS in :TRIMMED mode."
  `(progn
     (setf (walk-in-ws ,walk) nil)
     (if (= (walk-index ,walk) 1)
         (setf (walk-pending-end ,walk) ,pos)
         (progn
           (setf ,out-fill (,s-emit ,walk ,sap ,out-sap ,out-fill
                                    (walk-field-start ,walk) ,pos
                                    (walk-index ,walk) ,ranges ,out-delim))
           (when (>= (walk-index ,walk) ,max-field)
             (setf (walk-done ,walk) t
                   ,events (logand ,events ,nl)))))))

(defmacro %define-walk-ws-trimmed-word (name tier s-emit)
  "Define NAME, the TIER version of the word walker for :TRIMMED whitespace
mode."
  `(defun ,name (walk sap out-sap out-fill base nl ws valid-mask nbytes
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
       (declare (type (unsigned-byte 64)
                      tok prev-tok tok-start tok-end all events))
       (loop until (zerop events)
             do (let* ((bit (the (mod 64) (ftzcnt events)))
                       (pos (the fixnum (+ base bit))))
                  (declare (type (mod 64) bit)
                           (type fixnum pos))
                  (setf events (logand events (1- events)))
                  (cond
                    ((logbitp bit nl)
                     (%ws-trimmed-newline
                      ,tier ,s-emit walk (sap out-sap out-fill) pos
                      (ranges out-delim line-delim suppress))
                     (%reset-walk walk (1+ pos) 0)
                     (setf events
                           (logand all (ldb (byte 64 0)
                                            (ash #xfffffffffffffffe bit)))))
                    ((logbitp bit tok-start)
                     (%ws-token-start ,s-emit walk (sap out-sap out-fill) pos
                                      (ranges out-delim max-field)
                                      (events nl)))
                    (t
                     (%ws-token-end ,s-emit walk (sap out-sap out-fill) pos
                                    (ranges out-delim max-field)
                                    (events nl))))))
       (setf (walk-in-ws walk) (logbitp (the (mod 64) (1- nbytes)) tok))
       out-fill)))

(defmacro %define-walk-ws-helpers (tier)
  "Define inline whitespace field/line helpers specialized for TIER
(:AVX512, :AVX2, :SWAR, or NIL)."
  (let ((s-emit (%tier-symbol "%WS-EMIT" tier))
        (s-untr (%tier-symbol "%WALK-WS-UNTRIMMED-WORD" tier))
        (s-trim (%tier-symbol "%WALK-WS-TRIMMED-WORD" tier)))
    `(progn
       (declaim (inline ,s-emit ,s-untr ,s-trim))
       (%define-ws-emit ,s-emit ,tier)
       (%define-walk-ws-untrimmed-word ,s-untr ,tier ,s-emit)
       (%define-walk-ws-trimmed-word ,s-trim ,tier ,s-emit))))

(defmacro %ws-patch-blanks (walk (sap base limit) ws)
  "Add the 3 byte blanks of the block at BASE to the mask WS."
  `(multiple-value-bind (patched new-carry)
       (%patch-utf8-blanks ,sap ,base ,limit ,ws)
     (declare (type (unsigned-byte 64) patched)
              (type (integer 0 2) new-carry))
     (setf ,ws patched
           (walk-ws-carry ,walk) new-carry)))

(defmacro %ws-skip-to-newline (tier walk (sap base full-end limit)
                               (cn csp ctab utf8-p)
                               (nl ws has-nonascii saved-carry))
  "Move BASE to the next block with a line delimiter and get its masks, when no
more of the line is selected.  Return from the enclosing loop if there is none."
  `(progn
     (let ((p ,base))
       (declare (type buffer-index p))
       (loop while (< p ,full-end)
             do (%with-loaded-word/tier ,tier (v0 v1 ,sap p)
                  (let ((m (%loaded-mask/tier ,tier v0 v1 ,cn)))
                    (declare (type (unsigned-byte 64) m))
                    (unless (zerop m)
                      (multiple-value-setq (,nl ,ws ,has-nonascii)
                        (%loaded-ws-masks/tier ,tier v0 v1 ,cn ,csp ,ctab
                                               ,utf8-p))
                      (return))))
                (setf p (the buffer-index (+ p 64))))
       (setf ,base p
             (walk-ws-carry ,walk) 0
             ,saved-carry 0))
     (when (>= ,base ,full-end)
       (return))
     (when ,has-nonascii
       (%ws-patch-blanks ,walk (,sap ,base ,limit) ,ws))))

(defmacro %ws-load-block (tier walk (sap base limit) (cn csp ctab utf8-p)
                          (nl ws has-nonascii saved-carry))
  "Get the masks of the block at BASE, including any blanks carried over from
the block before it."
  `(progn
     (%with-loaded-word/tier ,tier (v0 v1 ,sap ,base)
       (multiple-value-setq (,nl ,ws ,has-nonascii)
         (%loaded-ws-masks/tier ,tier v0 v1 ,cn ,csp ,ctab ,utf8-p)))
     (let ((carry ,saved-carry))
       (declare (type (integer 0 2) carry))
       (unless (zerop carry)
         (setf ,ws (logior ,ws (if (= carry 1) 1 3))
               (walk-ws-carry ,walk) 0)))
     (when ,has-nonascii
       (%ws-patch-blanks ,walk (,sap ,base ,limit) ,ws))))

(declaim (inline %ws-held-start))

(defun %ws-held-start (walk base trimmed-p)
  "Return the offset of the first byte before BASE that may still be written,
or BASE if there is none."
  (declare (type walk walk)
           (type fixnum base))
  (if trimmed-p
      (cond
        ((walk-delimited walk) (walk-field-start walk))
        ((= (walk-index walk) 1) (walk-pending-start walk))
        (t base))
      (walk-line-start walk)))

(defmacro %ws-return-if-full (name walk (out out-fill out-size)
                              (base nl ws saved-carry)
                              (ranges out-delim-len fast-extra suppress
                               trimmed-p))
  "Return from NAME if the block at BASE may not fit in what is left of OUT."
  `(let ((avail (the fixnum (- ,out-size ,out-fill))))
     (declare (type fixnum avail))
     (when (and (or (plusp ,nl) (plusp ,ws)
                    (and ,trimmed-p (not (walk-in-ws ,walk))))
                (> (%fast-need (%ws-held-start ,walk ,base ,trimmed-p)
                               ,base ,fast-extra)
                   avail))
       (let ((need (%ws-block-need ,walk ,base ,ws ,out-delim-len
                                   ,suppress ,trimmed-p ,ranges)))
         (declare (type fixnum need))
         (when (> need avail)
           (setf (walk-ws-carry ,walk) ,saved-carry
                 (outbuf-fill ,out) ,out-fill)
           (return-from ,name (values ,base need)))))))

(defmacro %walk-ws-block (tier name walk (sap base full-end limit)
                          (out out-sap out-fill out-size) (cn csp ctab utf8-p)
                          (ranges max-field out-delim out-delim-len fast-extra
                           line-delim suppress trimmed-p))
  "Cut the block at BASE in whitespace mode, moving BASE past lines that have
nothing more to select."
  (let ((s-untr (%tier-symbol "%WALK-WS-UNTRIMMED-WORD" tier))
        (s-trim (%tier-symbol "%WALK-WS-TRIMMED-WORD" tier)))
    `(let ((nl 0)
           (ws 0)
           (has-nonascii nil)
           (saved-carry (walk-ws-carry ,walk)))
       (declare (type (unsigned-byte 64) nl ws)
                (type (integer 0 2) saved-carry))
       (cond
         ((walk-done ,walk)
          (%ws-skip-to-newline ,tier ,walk (,sap ,base ,full-end ,limit)
                               (,cn ,csp ,ctab ,utf8-p)
                               (nl ws has-nonascii saved-carry)))
         (t
          (%ws-load-block ,tier ,walk (,sap ,base ,limit)
                          (,cn ,csp ,ctab ,utf8-p)
                          (nl ws has-nonascii saved-carry))))
       (%ws-return-if-full ,name ,walk (,out ,out-fill ,out-size)
                           (,base nl ws saved-carry)
                           (,ranges ,out-delim-len ,fast-extra ,suppress
                            ,trimmed-p))
       (setf ,out-fill
             (if ,trimmed-p
                 (,s-trim ,walk ,sap ,out-sap ,out-fill ,base nl ws
                          #xffffffffffffffff 64
                          ,ranges ,max-field ,out-delim
                          ,line-delim ,suppress)
                 (,s-untr ,walk ,sap ,out-sap ,out-fill ,base nl ws
                          #xffffffffffffffff 64
                          ,ranges ,max-field ,out-delim
                          ,line-delim ,suppress))))))

(defmacro %define-walk-ws-words (tier)
  "Define the fused whitespace SIMD/SWAR block loop for TIER."
  (let ((s-wswords (%tier-symbol "%WALK-WS-WORDS" tier)))
    `(defun ,s-wswords (plan out walk sap first full-end limit)
       "Walk full 64-byte blocks in SAP[FIRST..FULL-END) in whitespace mode."
       (declare (type cut-plan plan)
                (type outbuf out)
                (type walk walk)
                (type sb-sys:system-area-pointer sap)
                (type buffer-index first full-end limit)
                ,@(%unpin-nil-declaration tier))
       (let* ((out-sap (outbuf-sap out))
              (out-fill (outbuf-fill out))
              (out-size (outbuf-size out))
              (ranges (cut-plan-ranges plan))
              (max-field (%max-field ranges))
              (out-delim (the (simple-array (unsigned-byte 8) (*))
                           (cut-plan-out-delim plan)))
              (out-delim-len (max 1 (length out-delim)))
              (line-delim (cut-plan-line-delim plan))
              (suppress (cut-plan-suppress plan))
              (trimmed-p (eq (cut-plan-whitespace plan) :trimmed))
              (utf8-p (cut-plan-utf8 plan))
              (fast-extra (the fixnum
                               (+ 64 (if (= out-delim-len 1)
                                         33
                                         (the fixnum (* 33 out-delim-len)))))))
         (declare (type sb-sys:system-area-pointer out-sap)
                  (type fixnum out-fill out-size max-field out-delim-len
                        fast-extra)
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
                   do (%walk-ws-block
                       ,tier ,s-wswords walk (sap base full-end limit)
                       (out out-sap out-fill out-size) (cn csp ctab utf8-p)
                       (ranges max-field out-delim out-delim-len fast-extra
                        line-delim suppress trimmed-p))
                      (setf base (the buffer-index (+ base 64))))
             (setf (outbuf-fill out) out-fill)
             (values full-end 0)))))))

(defmacro %chars-slice-mask (cs sbit ebit)
  "Return the bits of CS from bit SBIT up to, but not including, bit EBIT."
  `(logand ,cs
           (logandc2 (if (= ,ebit 64)
                         #xffffffffffffffff
                         (1- (the (unsigned-byte 64) (ash 1 ,ebit))))
                     (1- (the (unsigned-byte 64) (ash 1 ,sbit))))))

(defmacro %chars-offset (ascii-p base sbit k slice-cs)
  "Return the offset of the K-th character of the slice at BASE + SBIT."
  `(if ,ascii-p
       (the fixnum (+ ,base ,sbit ,k))
       (the fixnum (+ ,base (%select-nth-bit ,slice-cs ,k)))))

(defmacro %chars-open-range (tier walk (sap out-sap out-fill) out-delim
                             (ascii-p base sbit slice-cs)
                             (cur end-idx lo hi) (seg-start slice-end in-r))
  "Go to where the range from LO to HI starts in the slice, and write what goes
before it.  Return from the enclosing loop if the range starts after the slice,
or if it runs to the end of the line."
  `(progn
     (when (<= ,end-idx ,lo)
       (return))
     (let ((k (the (mod 64) (- ,lo ,cur))))
       (declare (type (mod 64) k))
       (setf ,seg-start (%chars-offset ,ascii-p ,base ,sbit k ,slice-cs)))
     (when (and (walk-printed ,walk) ,out-delim)
       (setf ,out-fill (%put-octets-inline ,out-sap ,out-fill ,out-delim)))
     (setf (walk-printed ,walk) t
           ,in-r t)
     (when (= ,hi +open-end+)
       (setf ,out-fill (%put-span-inline/tier
                        ,tier ,out-sap ,out-fill ,sap ,seg-start ,slice-end)
             (walk-open ,walk) t
             (walk-done ,walk) t)
       (return))))

(defmacro %chars-close-range (tier (sap out-sap out-fill)
                              (ascii-p base sbit slice-cs)
                              (cur end-idx hi) (seg-start slice-end in-r r))
  "Write the part of the slice that is in the range that ends at HI.  Return
from the enclosing loop unless a later range can start in the slice."
  `(cond
     ((< (1+ ,hi) ,end-idx)
      (let* ((k-end (the (mod 64) (- (1+ ,hi) ,cur)))
             (b-end (%chars-offset ,ascii-p ,base ,sbit k-end ,slice-cs)))
        (declare (type (mod 64) k-end)
                 (type fixnum b-end))
        (setf ,out-fill (%put-span-inline/tier
                         ,tier ,out-sap ,out-fill ,sap ,seg-start b-end)
              ,in-r nil)
        (incf ,r 2)))
     ((= (1+ ,hi) ,end-idx)
      (setf ,out-fill (%put-span-inline/tier
                       ,tier ,out-sap ,out-fill ,sap ,seg-start ,slice-end)
            ,in-r nil)
      (incf ,r 2)
      (return))
     (t
      (setf ,out-fill (%put-span-inline/tier
                       ,tier ,out-sap ,out-fill ,sap ,seg-start ,slice-end))
      (return))))

(defmacro %chars-cut-slice (tier walk (sap out-sap out-fill)
                            (base sbit ebit cs ascii-p)
                            (ranges ranges-len out-delim))
  "Write the selected characters from BASE + SBIT to BASE + EBIT.  There is no
line delimiter in those bytes."
  `(let* ((slice-cs (if ,ascii-p 0 (%chars-slice-mask ,cs ,sbit ,ebit)))
          (cnt (if ,ascii-p
                   (the (integer 1 64) (- ,ebit ,sbit))
                   (the (integer 0 64) (fpopcount slice-cs))))
          (cur (walk-index ,walk))
          (end-idx (the fixnum (+ cur cnt)))
          (r (walk-range ,walk))
          (in-r (walk-in-ws ,walk))
          (seg-start (the fixnum (+ ,base ,sbit)))
          (slice-end (the fixnum (+ ,base ,ebit))))
     (declare (type (unsigned-byte 64) slice-cs)
              (type (integer 0 64) cnt)
              (type fixnum cur end-idx r seg-start slice-end))
     (loop while (< r ,ranges-len)
           for lo of-type fixnum = (aref ,ranges r)
           for hi of-type fixnum = (aref ,ranges (1+ r))
           do (unless in-r
                (%chars-open-range ,tier ,walk (,sap ,out-sap ,out-fill)
                                   ,out-delim
                                   (,ascii-p ,base ,sbit slice-cs)
                                   (cur end-idx lo hi)
                                   (seg-start slice-end in-r)))
              (%chars-close-range ,tier (,sap ,out-sap ,out-fill)
                                  (,ascii-p ,base ,sbit slice-cs)
                                  (cur end-idx hi)
                                  (seg-start slice-end in-r r)))
     (setf (walk-index ,walk) end-idx
           (walk-range ,walk) r
           (walk-in-ws ,walk) in-r)
     (when (and (not (walk-open ,walk)) (>= r ,ranges-len))
       (setf (walk-done ,walk) t))))

(defmacro %define-walk-chars-helpers (tier)
  "Define inline UTF-8 -c word walker specialized for copy TIER
(:AVX512, :AVX2, :SWAR, or NIL)."
  (let* ((suffix (if tier (symbol-name tier) "SCALAR"))
         (s-word (intern (format nil "%WALK-CHARS-WORD/~a" suffix) :cut.api)))
    `(progn
       (declaim (inline ,s-word))
       (defun ,s-word (walk sap out-sap out-fill base nl cs nbytes ascii-p
                       ranges ranges-len out-delim line-delim)
         "Process NBYTES (<= 64) from BASE in UTF-8 -c mode using NL and CS."
         (declare (type walk walk)
                  (type sb-sys:system-area-pointer sap out-sap)
                  (type fixnum out-fill base ranges-len)
                  (type (unsigned-byte 64) nl cs)
                  (type (integer 1 64) nbytes)
                  (type (simple-array fixnum (*)) ranges)
                  (type (or null (simple-array (unsigned-byte 8) (*)))
                        out-delim)
                  (type (unsigned-byte 8) line-delim))
         (loop with sbit of-type (integer 0 64) = 0
               with nl-rem of-type (unsigned-byte 64) = nl
               while (< sbit nbytes)
               do (let* ((has-nl (not (zerop nl-rem)))
                         (ebit (if has-nl
                                   (the (mod 64) (ftzcnt nl-rem))
                                   nbytes)))
                    (declare (type (integer 0 64) ebit))
                    (when has-nl
                      (setf nl-rem (logand nl-rem (1- nl-rem))))
                    (when (< sbit ebit)
                      (setf (walk-delimited walk) t)
                      (cond
                        ((walk-open walk)
                         (setf out-fill
                               (%put-span-inline/tier
                                ,tier out-sap out-fill sap
                                (the fixnum (+ base sbit))
                                (the fixnum (+ base ebit)))))
                        ((not (walk-done walk))
                         (%chars-cut-slice ,tier walk (sap out-sap out-fill)
                                           (base sbit ebit cs ascii-p)
                                           (ranges ranges-len out-delim)))))
                    (cond
                      (has-nl
                       (setf out-fill
                             (%put-byte-inline out-sap out-fill line-delim))
                       (%reset-walk walk (the fixnum (+ base ebit 1)) 1)
                       (setf sbit (the (integer 0 64) (1+ ebit))))
                      (t
                       (setf sbit ebit)))))
         out-fill))))

(defmacro %chars-skip-open-block (tier walk (sap out-sap out-fill)
                                  base nl line-delim)
  "Copy the block at BASE when the rest of the line is written as it is.  If
there is a line delimiter in NL, only copy up to it."
  `(cond
     ((zerop ,nl)
      (setf ,out-fill (%put-span-inline/tier
                       ,tier ,out-sap ,out-fill ,sap
                       ,base (the fixnum (+ ,base 64)))
            (walk-delimited ,walk) t
            ,base (the buffer-index (+ ,base 64))))
     (t
      (let* ((first-nl (the (mod 64) (ftzcnt ,nl)))
             (nl-pos (the buffer-index (+ ,base first-nl))))
        (declare (type (mod 64) first-nl))
        (setf ,out-fill (%put-span-inline/tier
                         ,tier ,out-sap ,out-fill ,sap ,base nl-pos)
              ,out-fill (%put-byte-inline ,out-sap ,out-fill ,line-delim))
        (%reset-walk ,walk (the buffer-index (1+ nl-pos)) 1)
        (setf ,base (the buffer-index (1+ nl-pos)))))))

(defmacro %chars-skip-block (walk (out-sap out-fill) base nl line-delim)
  "Skip the block at BASE when no more of the line is selected.  If there is a
line delimiter in NL, only skip up to it."
  `(cond
     ((zerop ,nl)
      (setf (walk-delimited ,walk) t
            ,base (the buffer-index (+ ,base 64))))
     (t
      (let* ((first-nl (the (mod 64) (ftzcnt ,nl)))
             (nl-pos (the buffer-index (+ ,base first-nl))))
        (declare (type (mod 64) first-nl))
        (setf ,out-fill (%put-byte-inline ,out-sap ,out-fill ,line-delim))
        (%reset-walk ,walk (the buffer-index (1+ nl-pos)) 1)
        (setf ,base (the buffer-index (1+ nl-pos)))))))

(defmacro %chars-cut-block (tier s-cword walk (sap out-sap out-fill)
                            (base end cn)
                            (ranges ranges-len out-delim line-delim))
  "Validate the block at BASE and cut it, or cut it one character at a time if
it is not valid UTF-8."
  `(%with-loaded-word/tier ,tier (v0 v1 ,sap ,base)
     (multiple-value-bind (valid-p nl cs nbytes ascii-p)
         (%validate-utf8-block/tier ,tier v0 v1 ,cn)
       (declare (type (unsigned-byte 64) nl cs)
                (type (integer 0 64) nbytes))
       (cond
         (valid-p
          (setf ,out-fill
                (,s-cword ,walk ,sap ,out-sap ,out-fill ,base
                          nl cs nbytes ascii-p
                          ,ranges ,ranges-len ,out-delim ,line-delim)
                ,base (the buffer-index (+ ,base nbytes))))
         (t
          (multiple-value-bind (snl scs snbytes)
              (%scalar-utf8-char-starts-and-nl
               ,sap ,base (the fixnum (+ ,base 64)) ,end ,line-delim)
            (declare (type (unsigned-byte 64) snl scs)
                     (type (integer 1 64) snbytes))
            (setf ,out-fill
                  (,s-cword ,walk ,sap ,out-sap ,out-fill ,base
                            snl scs snbytes nil
                            ,ranges ,ranges-len ,out-delim ,line-delim)
                  ,base (the buffer-index (+ ,base snbytes)))))))))

(defmacro %walk-chars-block (tier name s-cword walk (sap base end cn)
                             (out out-sap out-fill out-size block-need)
                             (ranges ranges-len out-delim line-delim))
  "Cut the block at BASE in -c mode, or return from NAME if OUT may be full."
  `(progn
     (when (< (the fixnum (- ,out-size ,out-fill)) ,block-need)
       (setf (outbuf-fill ,out) ,out-fill)
       (return-from ,name (values ,base ,block-need)))
     (cond
       ((walk-done ,walk)
        (%with-loaded-word/tier ,tier (v0 v1 ,sap ,base)
          (let ((nl (%loaded-mask/tier ,tier v0 v1 ,cn)))
            (declare (type (unsigned-byte 64) nl))
            (if (walk-open ,walk)
                (%chars-skip-open-block ,tier ,walk (,sap ,out-sap ,out-fill)
                                        ,base nl ,line-delim)
                (%chars-skip-block ,walk (,out-sap ,out-fill)
                                   ,base nl ,line-delim)))))
       (t
        (%chars-cut-block ,tier ,s-cword ,walk (,sap ,out-sap ,out-fill)
                          (,base ,end ,cn)
                          (,ranges ,ranges-len ,out-delim ,line-delim))))))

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
                        `(#+#.(cl:if (cl:find-symbol "UNPIN-NIL" "SB-EXT")
                                     '(and) '(or))
                          (sb-ext:unpin-nil))))
           (let* ((out-sap (outbuf-sap out))
                  (out-fill (outbuf-fill out))
                  (out-size (outbuf-size out))
                  (ranges (cut-plan-ranges plan))
                  (ranges-len (length ranges))
                  (out-delim (cut-plan-out-delim plan))
                  (block-need (%chars-block-need out-delim ranges-len))
                  (line-delim (cut-plan-line-delim plan)))
             (declare (type sb-sys:system-area-pointer out-sap)
                      (type fixnum out-fill out-size ranges-len block-need)
                      (type (simple-array fixnum (*)) ranges)
                      (type (or null (simple-array (unsigned-byte 8) (*)))
                            out-delim)
                      (type (unsigned-byte 8) line-delim))
             (locally (declare (optimize (speed 3) (safety 0)))
               (let ((cn (%broadcast-8/tier ,tier line-delim))
                     (base first))
                 (declare (type buffer-index base))
                 (loop while (<= (the fixnum (+ base 64)) end)
                       do (%walk-chars-block
                           ,tier ,s-cwords ,s-cword walk (sap base end cn)
                           (out out-sap out-fill out-size block-need)
                           (ranges ranges-len out-delim line-delim)))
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

(defmacro %tier-call (tier (avx512 avx2 swar scalar) &rest args)
  "Call the kernel that fits the SIMD tier in the variable TIER with ARGS."
  (declare (ignorable avx512 avx2 swar))
  `(cond
     #+cut-avx512bw
     ((eq ,tier :avx512) (,avx512 ,@args))
     #+cut-avx2
     ((eq ,tier :avx2) (,avx2 ,@args))
     #+cut-swar
     ((eq ,tier :swar) (,swar ,@args))
     (t (,scalar ,@args))))

(declaim (inline %ensure-room))
(defun %ensure-room (out need)
  "Grow OUT unless NEED more bytes fit in it."
  (declare (type outbuf out)
           (type fixnum need))
  (when (> need (the fixnum (- (outbuf-size out) (outbuf-fill out))))
    (outbuf-reserve out need)))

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
        with max-field = (%max-field ranges)
        with out-delim = (the (simple-array (unsigned-byte 8) (*))
                           (cut-plan-out-delim plan))
        with out-delim-len = (max 1 (length out-delim))
        with ld = (cut-plan-line-delim plan)
        with dl-byte = (cut-plan-delim plan)
        with sup = (cut-plan-suppress plan)
        with mrg = (cut-plan-merge plan)
        for pos of-type buffer-index = start then slice-end
        while (and (< pos end) (null (outbuf-error out)))
        for slice-end of-type buffer-index
        = (min end (the buffer-index (+ pos 64)))
        do (multiple-value-bind (nl dl)
               (%scalar-word-values sap pos slice-end ld dl-byte)
             (declare (type (unsigned-byte 64) nl dl))
             (unless (zerop (logior nl dl))
               (when (walk-open walk)
                 (%flush-open-prefix plan out walk sap pos))
               (%ensure-room out (%block-need walk pos dl out-delim-len sup
                                              ranges))
               (setf (outbuf-fill out)
                     (%tier-call tier (%walk-word/avx512 %walk-word/avx2
                                       %walk-word/swar %walk-word/scalar)
                                 walk sap (outbuf-sap out) (outbuf-fill out)
                                 pos nl dl ranges max-field out-delim
                                 ld sup mrg))))))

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

(declaim (inline %put-next-line %walk-utf8-bytes-tier))

(defun %put-next-line (plan out sap line-start from fill)
  "Cut the line at LINE-START if its delimiter is in SAP[FROM..FILL), and return
where the following line starts, or NIL if the delimiter is not there."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index line-start from fill))
  (let ((nl (find-byte sap from fill (cut-plan-line-delim plan))))
    (declare (type fixnum nl))
    (when (>= nl 0)
      (%put-line plan out sap line-start nl)
      (the buffer-index (1+ nl)))))

(defun %walk-utf8-bytes-tier (tier plan out sap line-start pos full-end)
  "Walk SAP[POS..FULL-END) with the -b -n walker of SIMD TIER. Return the new
LINE-START, where the walk stopped, and the room it needs in OUT."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index line-start pos full-end))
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
    (t (values line-start pos 0))))

(defun walk-utf8-bytes-chunk (plan out sap start probe fill)
  "Cut complete lines for -b -n from SAP[START..FILL). Pure-ASCII lines stay
on SIMD; non-ASCII lines fall back to %PUT-LINE."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index start probe fill))
  (let ((tier (%resolve-simd-tier (cut-plan-scanner plan)))
        (line-start start))
    (declare (type buffer-index line-start))
    (unless tier
      (return-from walk-utf8-bytes-chunk (values start start)))
    ;; If a partial line carried over from an earlier read, finish it first
    ;; because its prefix [START..PROBE) may contain non-ASCII bytes.
    (when (> probe start)
      (setf line-start
            (or (%put-next-line plan out sap start probe fill)
                (return-from walk-utf8-bytes-chunk (values start fill)))))
    (loop with pos of-type buffer-index = line-start
          with utf8-streak of-type fixnum = 0
          for full-end of-type buffer-index
            = (the buffer-index (+ pos (logand (the fixnum (- fill pos)) -64)))
          while (and (< pos full-end) (null (outbuf-error out)))
          do (multiple-value-bind (new-start stopped need)
                 (%walk-utf8-bytes-tier tier plan out sap line-start pos
                                        full-end)
               (declare (type buffer-index new-start stopped)
                        (type fixnum need))
               (when (> stopped pos)
                 (setf utf8-streak 0))
               (setf line-start new-start
                     pos stopped)
               (when (< pos full-end)
                 (cond
                   ((< need 0)
                    (setf line-start
                          (or (%put-next-line plan out sap line-start pos fill)
                              (return-from walk-utf8-bytes-chunk
                                (values line-start fill)))
                          pos line-start)
                    (incf utf8-streak)
                    ;; Stop ping-ponging on UTF-8-dense chunks; let
                    ;; %CUT-PLAIN-LINES finish the rest of the buffer.
                    (when (>= utf8-streak 4)
                      (return-from walk-utf8-bytes-chunk
                        (values line-start line-start))))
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
                    (%walk-bytes-words/avx512 plan out sap line-start pos
                                              full-end))
                   #+cut-avx2
                   ((eq tier :avx2)
                    (%walk-bytes-words/avx2 plan out sap line-start pos
                                            full-end))
                   #+cut-swar
                   ((eq tier :swar)
                    (%walk-bytes-words/swar plan out sap line-start pos
                                            full-end))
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

;; This is a macro because a function returning 64 bits gets a boxing note.
(defmacro %low-bits (n)
  "Return a 64-bit mask with the lowest N bits set.
N is a variable holding a count from 1 to 64."
  (check-type n symbol)
  `(if (= ,n 64)
       #xffffffffffffffff
       (1- (the (unsigned-byte 64) (ash 1 ,n)))))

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
        with max-field = (%max-field ranges)
        with out-delim = (the (simple-array (unsigned-byte 8) (*))
                           (cut-plan-out-delim plan))
        with out-delim-len = (max 1 (length out-delim))
        with ld = (cut-plan-line-delim plan)
        with sup = (cut-plan-suppress plan)
        with trimmed-p = (eq (cut-plan-whitespace plan) :trimmed)
        with utf8-p = (cut-plan-utf8 plan)
        for pos of-type buffer-index = start then slice-end
        while (and (< pos to) (null (outbuf-error out)))
        for slice-end of-type buffer-index
        = (min to (the buffer-index (+ pos 64)))
        for nbytes of-type (integer 1 64) = (the fixnum (- slice-end pos))
        for valid-mask of-type (unsigned-byte 64) = (%low-bits nbytes)
        do (multiple-value-bind (nl ws new-carry)
               (%scalar-ws-word-values sap pos slice-end end ld utf8-p
                                       (walk-ws-carry walk))
             (declare (type (unsigned-byte 64) nl ws)
                      (type (integer 0 2) new-carry))
             (setf (walk-ws-carry walk) new-carry)
             (%ensure-room out (%ws-block-need walk pos ws out-delim-len sup
                                               trimmed-p ranges))
             (setf (outbuf-fill out)
                   (if trimmed-p
                       (%tier-call tier (%walk-ws-trimmed-word/avx512
                                         %walk-ws-trimmed-word/avx2
                                         %walk-ws-trimmed-word/swar
                                         %walk-ws-trimmed-word/scalar)
                                   walk sap (outbuf-sap out) (outbuf-fill out)
                                   pos nl ws valid-mask nbytes
                                   ranges max-field out-delim ld sup)
                       (%tier-call tier (%walk-ws-untrimmed-word/avx512
                                         %walk-ws-untrimmed-word/avx2
                                         %walk-ws-untrimmed-word/swar
                                         %walk-ws-untrimmed-word/scalar)
                                   walk sap (outbuf-sap out) (outbuf-fill out)
                                   pos nl ws valid-mask nbytes
                                   ranges max-field out-delim ld sup))))))

(declaim (inline %ws-open-last-field %ws-finish-trimmed %ws-finish-untrimmed))

(defun %ws-open-last-field (plan out walk)
  "If the last field of the line is selected, write the output delimiter in
front of it, if it needs one, and return true."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk))
  (multiple-value-bind (sel where)
      (%field-selected-p (cut-plan-ranges plan) (walk-index walk)
                         (walk-range walk))
    (setf (walk-range walk) where)
    (when sel
      (when (walk-printed walk)
        (outbuf-put-octets out (the (simple-array (unsigned-byte 8) (*))
                                 (cut-plan-out-delim plan))))
      (setf (walk-printed walk) t))))

(defun %ws-finish-trimmed (plan out walk sap end)
  "Finish the last line of the input in :TRIMMED whitespace mode."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum end))
  (cond
    ((walk-delimited walk)
     (when (and (not (walk-done walk))
                (walk-in-ws walk)
                (%ws-open-last-field plan out walk))
       (outbuf-put-span out sap (walk-field-start walk) end))
     (outbuf-put-byte out (cut-plan-line-delim plan)))
    ((not (cut-plan-suppress plan))
     (when (= (walk-index walk) 1)
       (let ((pend (if (walk-in-ws walk) end (walk-pending-end walk))))
         (when (< (walk-pending-start walk) pend)
           (outbuf-put-span out sap (walk-pending-start walk) pend))))
     (outbuf-put-byte out (cut-plan-line-delim plan)))))

(defun %ws-finish-untrimmed (plan out walk sap end)
  "Finish the last line of the input in :UNTRIMMED whitespace mode."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum end))
  (cond
    ((walk-delimited walk)
     (when (and (not (walk-done walk))
                (%ws-open-last-field plan out walk)
                (not (walk-in-ws walk)))
       (outbuf-put-span out sap (walk-field-start walk) end))
     (outbuf-put-byte out (cut-plan-line-delim plan)))
    ((not (cut-plan-suppress plan))
     (when (< (walk-line-start walk) end)
       (outbuf-put-span out sap (walk-line-start walk) end))
     (outbuf-put-byte out (cut-plan-line-delim plan)))))

(defun walk-ws-finish-eof (plan out walk sap end)
  "Finish any incomplete line in SAP[0..END) at EOF in whitespace mode."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum end))
  (let ((trimmed-p (eq (cut-plan-whitespace plan) :trimmed)))
    (when (and (null (outbuf-error out))
               (or (walk-delimited walk) (< (walk-line-start walk) end)))
      (if trimmed-p
          (%ws-finish-trimmed plan out walk sap end)
          (%ws-finish-untrimmed plan out walk sap end)))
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
          while (and (<= (the fixnum (+ pos 64)) end)
                     (null (outbuf-error out)))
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
                          (> need (the fixnum (- (outbuf-size out)
                                                 (outbuf-fill out)))))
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
        with block-need = (%chars-block-need out-delim ranges-len)
        with ld = (cut-plan-line-delim plan)
        with pos of-type buffer-index = start
        while (and (< pos limit) (null (outbuf-error out)))
        do (multiple-value-bind (nl cs nbytes)
               (%scalar-utf8-char-starts-and-nl
                sap pos (min limit (the buffer-index (+ pos 64))) end ld)
             (declare (type (unsigned-byte 64) nl cs)
                      (type (integer 1 64) nbytes))
             (%ensure-room out block-need)
             (setf (outbuf-fill out)
                   (%tier-call tier (%walk-chars-word/avx512
                                     %walk-chars-word/avx2
                                     %walk-chars-word/swar
                                     %walk-chars-word/scalar)
                               walk sap (outbuf-sap out) (outbuf-fill out)
                               pos nl cs nbytes nil ranges ranges-len
                               out-delim ld))
             (setf pos (the buffer-index (+ pos nbytes))))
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

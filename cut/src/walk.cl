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
;;; where the field delimiters and the line delimiters are.  Both AVX-512 and
;;; AVX2 variants are compiled when supported by SBCL, and dispatched at run
;;; time via CPUID (falling back AVX-512 -> AVX2 -> scalar).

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

(declaim (inline %flush-open-prefix %block-need %resolve-simd-tier))

(defun %resolve-simd-tier (scanner)
  "Resolve CUT-PLAN-SCANNER (:AVX512, :AVX2, T, or NIL) to a runtime tier."
  (case scanner
    (:avx512 :avx512)
    (:avx2 :avx2)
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

(defmacro %define-walk-word-helpers (tier)
  "Define inline field/line walk helpers specialized for copy TIER
(:AVX512, :AVX2, or NIL)."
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
             (setf (walk-line-start walk) (1+ position)
                   (walk-field-start walk) (1+ position)
                   (walk-index walk) 1
                   (walk-range walk) 0
                   (walk-printed walk) nil
                   (walk-delimited walk) nil
                   (walk-done walk) nil
                   (walk-open walk) nil)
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
                           (setf out-fill (,s-eline walk sap out-sap out-fill
                                                    (the fixnum (+ base bit))
                                                    ranges out-delim line-delim
                                                    suppress merge)
                                 events (logandc2 all (logior low (1- low)))))
                          (t
                           (setf out-fill (,s-efield walk sap out-sap out-fill
                                                     (the fixnum (+ base bit))
                                                     ranges out-delim merge))
                           (when (or (walk-open walk)
                                     (> (walk-index walk) max-field))
                             (setf (walk-done walk) t
                                   events (logand events nl)))))))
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

(defmacro %define-walk-backend (tier)
  "Define the three fused SIMD word-walking loops specialized for TIER
(:AVX512 or :AVX2), using only instructions valid for TIER."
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
                                   (setf nl (%loaded-mask/tier ,tier v0 v1 cn)
                                         dl (%loaded-mask/tier ,tier v0 v1 cd)))))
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
                                        (return-from ,s-words (values base need))))))
                                (setf out-fill
                                      (,s-word walk sap out-sap out-fill base nl dl
                                               ranges max-field out-delim
                                               line-delim suppress merge)))
                              (setf base (the buffer-index (+ base 64)))))
                   (setf (outbuf-fill out) out-fill)
                   (values full-end 0)))))

           (defun ,s-bwords (plan out sap line-start first full-end)
             "Cut complete lines in bytes mode whose delimiters fall in
SAP[FIRST..FULL-END)."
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
                        (type (unsigned-byte 8) line-delim))
               (locally (declare (optimize (speed 3) (safety 0)))
                 (let ((cn (%broadcast-8/tier ,tier line-delim))
                       (base first))
                   (declare (type buffer-index base))
                   (loop while (< base full-end)
                         do (%with-loaded-word/tier ,tier (v0 v1 sap base)
                              (let ((nl (%loaded-mask/tier ,tier v0 v1 cn)))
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
                                      (return-from ,s-bwords
                                        (values line-start base need))))
                                  (loop until (zerop nl)
                                        do (let* ((low (logand nl (ldb (byte 64 0) (- nl))))
                                                  (bit (1- (integer-length low)))
                                                  (nl-pos (the buffer-index (+ base bit))))
                                             (declare (type (unsigned-byte 64) low)
                                                      (type (integer -1 63) bit))
                                             (setf nl (logand nl (1- nl))
                                                   out-fill
                                                   (,s-bline sap out-sap out-fill
                                                             line-start nl-pos
                                                             ranges ranges-len
                                                             out-delim line-delim)
                                                   line-start
                                                   (the buffer-index (1+ nl-pos))))))))
                            (setf base (the buffer-index (+ base 64))))
                   (setf (outbuf-fill out) out-fill)
                   (values line-start full-end 0)))))

           (defun ,s-u8words (plan out sap line-start first full-end)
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
                        (type (unsigned-byte 8) line-delim))
               (locally (declare (optimize (speed 3) (safety 0)))
                 (let ((cn (%broadcast-8/tier ,tier line-delim))
                       (base first))
                   (declare (type buffer-index base))
                   (loop while (< base full-end)
                         do (%with-loaded-word/tier ,tier (v0 v1 sap base)
                              (unless (zerop (%loaded-nonascii-mask/tier ,tier v0 v1))
                                (setf (outbuf-fill out) out-fill)
                                (return-from ,s-u8words
                                  (values line-start base -1)))
                              (let ((nl (%loaded-mask/tier ,tier v0 v1 cn)))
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
                                      (return-from ,s-u8words
                                        (values line-start base need))))
                                  (loop until (zerop nl)
                                        do (let* ((low (logand nl (ldb (byte 64 0) (- nl))))
                                                  (bit (1- (integer-length low)))
                                                  (nl-pos (the buffer-index (+ base bit))))
                                             (declare (type (unsigned-byte 64) low)
                                                      (type (integer -1 63) bit))
                                             (setf nl (logand nl (1- nl))
                                                   out-fill
                                                   (,s-bline sap out-sap out-fill
                                                             line-start nl-pos
                                                             ranges ranges-len
                                                             out-delim line-delim)
                                                   line-start
                                                   (the buffer-index (1+ nl-pos))))))))
                            (setf base (the buffer-index (+ base 64))))
                   (setf (outbuf-fill out) out-fill)
                   (values line-start full-end 0))))))))))

(%define-walk-word-helpers nil)

#+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
(%define-walk-backend :avx512)

#+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
(%define-walk-backend :avx2)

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
                   #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
                   ((eq tier :avx512)
                    (%walk-words/avx512 plan out walk sap pos full-end))
                   #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
                   ((eq tier :avx2)
                    (%walk-words/avx2 plan out walk sap pos full-end))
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
        (let* ((tier (%resolve-simd-tier (cut-plan-scanner plan)))
               (ranges (cut-plan-ranges plan))
               (ranges-len (length ranges))
               (max-field (if (zerop ranges-len) 0 (aref ranges (1- ranges-len))))
               (out-delim (the (simple-array (unsigned-byte 8) (*))
                            (cut-plan-out-delim plan)))
               (out-delim-len (max 1 (length out-delim)))
               (need (%block-need walk start dl out-delim-len))
               (ld (cut-plan-line-delim plan))
               (sup (cut-plan-suppress plan))
               (mrg (cut-plan-merge plan)))
          (declare (type fixnum ranges-len max-field out-delim-len need))
          (when (> need (the fixnum (- (outbuf-size out) (outbuf-fill out))))
            (outbuf-reserve out need))
          (setf (outbuf-fill out)
                (cond
                  #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
                  ((eq tier :avx512)
                   (%walk-word/avx512 walk sap (outbuf-sap out) (outbuf-fill out)
                                      start nl dl ranges max-field out-delim
                                      ld sup mrg))
                  #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
                  ((eq tier :avx2)
                   (%walk-word/avx2 walk sap (outbuf-sap out) (outbuf-fill out)
                                    start nl dl ranges max-field out-delim
                                    ld sup mrg))
                  (t
                   (%walk-word/scalar walk sap (outbuf-sap out) (outbuf-fill out)
                                      start nl dl ranges max-field out-delim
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
  (setf (walk-line-start walk) 0
        (walk-field-start walk) 0
        (walk-index walk) 1
        (walk-range walk) 0
        (walk-printed walk) nil
        (walk-delimited walk) nil
        (walk-done walk) nil
        (walk-open walk) nil
        (walk-pending-index walk) 0))

(defun walk-utf8-bytes-chunk (plan out sap start probe fill)
  "Cut complete lines for UTF-8 -c / -b -n from SAP[START..FILL). Pure-ASCII
lines stay on SIMD; non-ASCII lines fall back to %PUT-LINE."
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
                   #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
                   ((eq tier :avx512)
                    (%walk-utf8-bytes-words/avx512 plan out sap line-start pos full-end))
                   #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
                   ((eq tier :avx2)
                    (%walk-utf8-bytes-words/avx2 plan out sap line-start pos full-end))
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
  (when (or (cut-plan-chars-p plan) (cut-plan-no-partial plan))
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
                   #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and) '(or))
                   ((eq tier :avx512)
                    (%walk-bytes-words/avx512 plan out sap line-start pos full-end))
                   #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
                   ((eq tier :avx2)
                    (%walk-bytes-words/avx2 plan out sap line-start pos full-end))
                   (t (values line-start pos 0)))
               (declare (type buffer-index new-start stopped)
                        (type fixnum need))
               (setf line-start new-start
                     pos stopped)
               (when (< pos full-end)
                 (outbuf-reserve out need)))
          finally (return (values line-start pos)))))

;;; walk.cl ends here

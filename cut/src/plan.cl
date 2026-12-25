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
:TRIMMED also ignores the blanks at both ends of a line. SCANNER selects the
tiered bit-mask scanner (:AVX512, :AVX2, :SWAR, or T) for fields (with a DELIM
that is not LINE-DELIM and no WHITESPACE) and for bytes (-b, -c, -b -n). MERGE
means OUT-DELIM is DELIM, so selected fields that follow each other are written
as one span."
  (ranges (make-array 0 :element-type 'fixnum)
   :type (simple-array fixnum (*)))
  (fields-p nil :type boolean)
  (chars-p nil :type boolean)
  (no-partial nil :type boolean)
  (utf8 nil :type boolean)
  (delim 9 :type (unsigned-byte 8))
  (delim-bytes nil :type (or null (simple-array (unsigned-byte 8) (*))))
  (out-delim nil :type (or null (simple-array (unsigned-byte 8) (*))))
  (suppress nil :type boolean)
  (line-delim 10 :type (unsigned-byte 8))
  (whitespace nil :type (member nil :untrimmed :trimmed))
  (scanner nil :type (member nil t :swar :avx2 :avx512))
  (merge nil :type boolean))

(declaim (inline %blank-p %field-selected-p))
(defun %blank-p (byte)
  "True if BYTE is a space or a tab."
  (declare (type (unsigned-byte 8) byte))
  (or (= byte 32) (= byte 9)))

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

(defun single-char-bytes-p (bytes utf8-p)
  "True if BYTES holds at most one character: 0..1 bytes in C locale, or one
valid UTF-8 sequence (1..4 bytes) / single raw byte in UTF-8."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes))
  (let ((len (length bytes)))
    (declare (type fixnum len))
    (cond
      ((<= len 1) t)
      ((not utf8-p) nil)
      ((> len 4) nil)
      (t (sb-sys:with-pinned-objects (bytes)
           (multiple-value-bind (cp next)
               (utf8-decode-sap (sb-sys:vector-sap bytes) 0 len)
             (declare (ignore cp)
                      (type fixnum next))
             (= next len)))))))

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

;;; SWAR helpers (8 bytes per step)

(defmacro %swar-eq-mask (chunk byte-val)
  "Set bit 7 of each byte lane in 64-bit CHUNK equal to BYTE-VAL."
  (let ((c (gensym "C"))
        (x (gensym "X"))
        (sub (gensym "SUB"))
        (splat (* (the (unsigned-byte 8) byte-val) #x0101010101010101)))
    `(let* ((,c ,chunk)
            (,x (logxor ,c ,splat))
            (,sub (ldb (byte 64 0)
                       (- (logior ,x #x8080808080808080) #x0101010101010101))))
       (declare (type (unsigned-byte 64) ,c ,x ,sub))
       (logandc2 #x8080808080808080 (logior ,sub ,x)))))

(defmacro %swar-ge-hi-mask (lo hi threshold)
  "Bit 7 set in each lane of high-bit word (LO, HI) with byte >= THRESHOLD."
  (let ((add-const (* (- 256 (the (integer 128 255) threshold))
                      #x0101010101010101)))
    `(logand ,hi (ldb (byte 64 0) (+ ,lo ,add-const)))))

(declaim (inline %swar-blank-mask %swar-e1-e3-mask
                 %swar-first-lane %utf8-blank-3-p))

(defun %swar-blank-mask (chunk)
  "Bit 7 set in each lane of CHUNK that is ASCII space (32) or tab (9)."
  (declare (type (unsigned-byte 64) chunk))
  (logior (%swar-eq-mask chunk 32)
          (%swar-eq-mask chunk 9)))

(defun %swar-e1-e3-mask (chunk)
  "Bit 7 set in each lane of CHUNK in 0xE1..0xE3 (lead bytes of all 13
non-ASCII glibc iswblank characters)."
  (declare (type (unsigned-byte 64) chunk))
  (let* ((lo (logand chunk #x7F7F7F7F7F7F7F7F))
         (ge-e1 (ldb (byte 64 0) (+ lo #x1F1F1F1F1F1F1F1F)))
         (ge-e4 (ldb (byte 64 0) (+ lo #x1C1C1C1C1C1C1C1C))))
    (declare (type (unsigned-byte 64) lo ge-e1 ge-e4))
    (logand (logandc2 ge-e1 ge-e4) chunk #x8080808080808080)))

(defun %swar-first-lane (mask)
  "Byte index (0..7) of the lowest set lane bit in non-zero SWAR MASK."
  (declare (type (unsigned-byte 64) mask))
  (ash (ftzcnt mask) -3))

(defun %utf8-blank-3-p (b0 b1 b2)
  "True if 3-byte UTF-8 sequence (B0 B1 B2) is a non-ASCII glibc [:blank:]
character (Unicode Zs excluding U+00A0, U+2007, U+202F)."
  (declare (type (unsigned-byte 8) b0 b1 b2))
  (cond
    ((= b0 #xe2)
     (if (= b1 #x80)
         (and (<= #x80 b2 #x8a) (/= b2 #x87))
         (and (= b1 #x81) (= b2 #x9f))))
    ((= b0 #xe3) (and (= b1 #x80) (= b2 #x80)))
    ((= b0 #xe1) (and (= b1 #x9a) (= b2 #x80)))
    (t nil)))

;;; UTF-8 characters (-c) and no-partial bytes (-b -n)

(declaim (inline %swar-utf8-end3 %swar-utf8-end4 %swar-utf8-valid-end))

(defun %swar-utf8-end3 (c lo hi m-cont m-lead3)
  "Return the mask of last bytes of the valid 3-byte characters in C. The other
arguments are the masks %SWAR-UTF8-VALID-END has built from C."
  (declare (type (unsigned-byte 64) c lo hi m-cont m-lead3))
  ;; The result is boxed in the copy of this function that is not inlined.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((m-e0 (logandc2 m-lead3 (%swar-ge-hi-mask lo hi #xE1)))
         (m-ed (%swar-eq-mask c #xED))
         (sh-l3 (ldb (byte 64 0) (ash m-lead3 8)))
         (sh-e0 (ldb (byte 64 0) (ash m-e0 8)))
         (sh-ed (ldb (byte 64 0) (ash m-ed 8)))
         (ok3-2nd
           (if (zerop (logior sh-e0 sh-ed))
               (logand sh-l3 m-cont)
               (let* ((m809f (logandc2 hi (%swar-ge-hi-mask lo hi #xA0)))
                      (m-a0-bf (logandc2 m-cont m809f))
                      (sh-plain (logandc2 sh-l3 (logior sh-e0 sh-ed))))
                 (declare (type (unsigned-byte 64) m809f m-a0-bf sh-plain))
                 (logior (logand sh-e0 m-a0-bf)
                         (logand sh-ed m809f)
                         (logand sh-plain m-cont))))))
    (declare (type (unsigned-byte 64) m-e0 m-ed sh-l3 sh-e0 sh-ed ok3-2nd))
    (logand m-cont (ldb (byte 64 0) (ash ok3-2nd 8)))))

(defun %swar-utf8-end4 (lo hi m-cont m-lead4)
  "Return the mask of last bytes of the valid 4-byte characters in a word. The
arguments are the masks %SWAR-UTF8-VALID-END has built from it."
  (declare (type (unsigned-byte 64) lo hi m-cont m-lead4))
  ;; The result is boxed in the copy of this function that is not inlined.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((m-f0 (logandc2 m-lead4 (%swar-ge-hi-mask lo hi #xF1)))
         (m-f4 (logand m-lead4 (%swar-ge-hi-mask lo hi #xF4)))
         (sh-l4 (ldb (byte 64 0) (ash m-lead4 8)))
         (sh-f0 (ldb (byte 64 0) (ash m-f0 8)))
         (sh-f4 (ldb (byte 64 0) (ash m-f4 8)))
         (m808f (logandc2 hi (%swar-ge-hi-mask lo hi #x90)))
         (m-90-bf (logandc2 m-cont m808f))
         (sh-plain (logandc2 sh-l4 (logior sh-f0 sh-f4)))
         (ok4-2nd (logior (logand sh-f0 m-90-bf)
                          (logand sh-f4 m808f)
                          (logand sh-plain m-cont)))
         (ok4-3rd (logand m-cont (ldb (byte 64 0) (ash ok4-2nd 8)))))
    (declare (type (unsigned-byte 64)
                   m-f0 m-f4 sh-l4 sh-f0 sh-f4 m808f m-90-bf
                   sh-plain ok4-2nd ok4-3rd))
    (logand m-cont (ldb (byte 64 0) (ash ok4-3rd 8)))))

(defun %swar-utf8-valid-end (c)
  "For 64-bit word C starting at a character boundary, return (VALUES VALID-END
NCHARS SPAN-BYTES) for the longest complete valid UTF-8 prefix if it has zero
invalid bytes, else (VALUES 0 0 0)."
  (declare (type (unsigned-byte 64) c))
  (let ((hi (logand c #x8080808080808080)))
    (declare (type (unsigned-byte 64) hi))
    (when (zerop hi)
      (return-from %swar-utf8-valid-end (values #x8080808080808080 8 8)))
    (let* ((lo (logand c #x7F7F7F7F7F7F7F7F))
           (m-ascii (logxor hi #x8080808080808080))
           (m-ge-c0 (%swar-ge-hi-mask lo hi #xC0))
           (m-ge-c2 (%swar-ge-hi-mask lo hi #xC2))
           (m-ge-e0 (%swar-ge-hi-mask lo hi #xE0))
           (m-cont  (logxor hi m-ge-c0))
           (m-lead2 (logxor m-ge-c2 m-ge-e0))
           (end2    (logand m-cont (ldb (byte 64 0) (ash m-lead2 8))))
           (end3 0)
           (end4 0))
      (declare (type (unsigned-byte 64)
                     lo m-ascii m-ge-c0 m-ge-c2 m-ge-e0 m-cont m-lead2
                     end2 end3 end4))
      (unless (zerop m-ge-e0)
        (let* ((m-ge-f0 (%swar-ge-hi-mask lo hi #xF0))
               (m-lead3 (logxor m-ge-e0 m-ge-f0)))
          (declare (type (unsigned-byte 64) m-ge-f0 m-lead3))
          (unless (zerop m-lead3)
            (setf end3 (%swar-utf8-end3 c lo hi m-cont m-lead3)))
          (unless (zerop m-ge-f0)
            (let ((m-lead4 (logxor m-ge-f0 (%swar-ge-hi-mask lo hi #xF5))))
              (declare (type (unsigned-byte 64) m-lead4))
              (unless (zerop m-lead4)
                (setf end4 (%swar-utf8-end4 lo hi m-cont m-lead4)))))))
      (let ((valid-end (logior m-ascii end2 end3 end4)))
        (declare (type (unsigned-byte 64) valid-end))
        (when (zerop valid-end)
          (return-from %swar-utf8-valid-end (values 0 0 0)))
        (let* ((span-bytes (1+ (ash (the (integer 0 63)
                                         (1- (integer-length valid-end)))
                                    -3)))
               (c1 (fpopcount m-ascii))
               (c2 (fpopcount end2))
               (c3 (fpopcount end3))
               (c4 (fpopcount end4))
               (covered (the fixnum (+ c1 (ash c2 1) (* 3 c3) (ash c4 2)))))
          (declare (type fixnum span-bytes c1 c2 c3 c4 covered))
          (if (= covered span-bytes)
              (values valid-end (the fixnum (+ c1 c2 c3 c4)) span-bytes)
              (values 0 0 0)))))))

(declaim (inline %advance-utf8-chars))
(defun %advance-utf8-chars (sap pos end count)
  "Advance POS forward by COUNT UTF-8 characters (or invalid raw bytes) within
SAP[POS..END). Returns the new byte offset (<= END)."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum pos end count))
  (loop while (and (>= count 4) (<= (the fixnum (+ pos 8)) end))
        do (multiple-value-bind (ve nc nb)
               (%swar-utf8-valid-end (sb-sys:sap-ref-64 sap pos))
             (declare (type (unsigned-byte 64) ve)
                      (type fixnum nc nb))
             (cond
               ((zerop nb)
                (setf pos (nth-value 1 (utf8-decode-sap sap pos end)))
                (decf count))
               ((<= nc count)
                (incf pos nb)
                (decf count nc))
               (t
                (let ((m ve))
                  (declare (type (unsigned-byte 64) m))
                  (loop repeat (1- count)
                        do (setf m (logand m (1- m))))
                  (return-from %advance-utf8-chars
                    (the fixnum (+ pos 1 (ash (the (integer 0 63) (ftzcnt m))
                                              -3)))))))))
  (loop while (and (plusp count) (< pos end))
        do (let ((b (sb-sys:sap-ref-8 sap pos)))
             (declare (type (unsigned-byte 8) b))
             (setf pos (if (< b 128)
                           (1+ pos)
                           (nth-value 1 (utf8-decode-sap sap pos end)))))
           (decf count))
  pos)

(defun %put-selected-chars (plan out sap start end)
  "Write the selected UTF-8 characters of SAP[START..END), with OUT-DELIM
between distinct ranges. Invalid UTF-8 bytes count as 1-byte characters."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (loop with ranges = (cut-plan-ranges plan)
        with size of-type fixnum = (length ranges)
        with out-delim = (cut-plan-out-delim plan)
        with pos of-type fixnum = start
        with cur-idx of-type fixnum = 1
        with printed = nil
        for i of-type fixnum from 0 below size by 2
        for lo of-type fixnum = (aref ranges i)
        for hi of-type fixnum = (aref ranges (1+ i))
        do (when (> lo cur-idx)
             (setf pos (%advance-utf8-chars sap pos end (- lo cur-idx))
                   cur-idx lo))
           (when (>= pos end)
             (return))
           (when (and printed out-delim)
             (outbuf-put-octets out out-delim))
           (when (= hi +open-end+)
             (outbuf-put-span out sap pos end)
             (return))
           (let ((rstart pos))
             (declare (type fixnum rstart))
             (setf pos (%advance-utf8-chars sap pos end (1+ (- hi lo)))
                   cur-idx (1+ hi))
             (outbuf-put-span out sap rstart pos)
             (setf printed t))))

(declaim (inline %utf8-char-span-at))
(defun %utf8-char-span-at (sap base rel floor len)
  "Return (VALUES C-START C-END) relative to BASE for the UTF-8 character (or
invalid single byte) covering relative byte REL in [FLOOR..LEN)."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum base rel floor len))
  (let* ((end (the fixnum (+ base len)))
         (abs-pos (the fixnum (+ base rel)))
         (b (sb-sys:sap-ref-8 sap abs-pos)))
    (declare (type fixnum end abs-pos)
             (type (unsigned-byte 8) b))
    (cond
      ((< b 128)
       (values rel (1+ rel)))
      ((/= (logand b #xc0) #x80)
       (values rel
               (the fixnum (- (nth-value 1 (utf8-decode-sap sap abs-pos end))
                              base))))
      (t
       (let ((p (1- rel))
             (limit (max floor (- rel 3))))
         (declare (type fixnum p limit))
         (loop while (and (> p limit)
                          (= (logand (sb-sys:sap-ref-8 sap (+ base p)) #xc0)
                             #x80))
               do (decf p))
         (when (>= p floor)
           (let ((next-rel
                   (the fixnum (- (nth-value 1 (utf8-decode-sap sap (+ base p)
                                                                end))
                                  base))))
             (declare (type fixnum next-rel))
             (when (> next-rel rel)
               (return-from %utf8-char-span-at (values p next-rel)))))
         (values rel (1+ rel)))))))

(declaim (inline %char-selection %put-split-char %put-head-char
                 %put-range-bytes))

(defun %char-selection (ranges first-byte last-byte hint)
  "Look up the 1-based byte numbers FIRST-BYTE to LAST-BYTE of one character in
RANGES, starting at HINT. Returns the first range that selects one of them, or
-1, then the last such range, and true if the character is to be written."
  (declare (type (simple-array fixnum (*)) ranges)
           (type fixnum first-byte last-byte hint))
  (loop with scan of-type fixnum = hint
        with first of-type fixnum = -1
        with last of-type fixnum = -1
        with last-selected = nil
        with gap = nil
        for byte of-type fixnum from first-byte to last-byte
        do (multiple-value-bind (selected where)
               (%field-selected-p ranges byte scan)
             (declare (type fixnum where))
             (setf scan where)
             (cond (selected
                    (when (minusp first)
                      (setf first where))
                    (setf last where)
                    (when (= byte last-byte)
                      (setf last-selected t)))
                   ((>= first 0)
                    (setf gap t))))
        finally (return (values first last (and last-selected (not gap))))))

(defun %put-split-char
    (plan out sap start c-start c-end hint last-range printed)
  "Write the character at C-START to C-END of the line at SAP+START, which the
ranges may select only in part. HINT is the range to look from, LAST-RANGE the
range of the last selected byte, and PRINTED true once output has been written.
Returns the new LAST-RANGE and PRINTED."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start c-start c-end hint last-range))
  (multiple-value-bind (first last whole-p)
      (%char-selection (cut-plan-ranges plan) (1+ c-start) c-end hint)
    (declare (type fixnum first last))
    (when (minusp first)
      (return-from %put-split-char (values last-range printed)))
    (when whole-p
      (let ((out-delim (cut-plan-out-delim plan)))
        (when (and printed out-delim (>= last-range 0) (/= first last-range))
          (outbuf-put-octets out out-delim)))
      (outbuf-put-span out sap
                       (the fixnum (+ start c-start))
                       (the fixnum (+ start c-end)))
      (setf printed t))
    (values last printed)))

(defun %put-head-char (plan out sap start len r lo0 pos last-range printed)
  "Deal with the character covering byte LO0, where range R begins, if it starts
before LO0. POS is how far the line of LEN bytes has been done. Returns the new
POS, LAST-RANGE and PRINTED."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start len r lo0 pos last-range))
  ;; The pointer is boxed in the copy of this function that is not inlined.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (c-start c-end)
      (%utf8-char-span-at sap start lo0 pos len)
    (declare (type fixnum c-start c-end))
    (cond
      ((< c-start lo0)
       (multiple-value-bind (new-last new-printed)
           (%put-split-char plan out sap start c-start c-end r
                            last-range printed)
         (declare (type fixnum new-last))
         (values c-end new-last new-printed)))
      (t
       (values c-start last-range printed)))))

(defun %put-range-bytes (plan out sap start len r hi pos last-range printed)
  "Write the bytes of range R, which ends at byte HI, from POS on. Returns the
new POS, LAST-RANGE and PRINTED."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start len r hi pos last-range))
  (multiple-value-bind (c-start c-end)
      (%utf8-char-span-at sap start (1- hi) pos len)
    (declare (type fixnum c-start c-end))
    (let ((bulk-end (if (= c-end hi) c-end c-start))
          (out-delim (cut-plan-out-delim plan)))
      (declare (type fixnum bulk-end))
      (when (< pos bulk-end)
        (when (and printed out-delim (>= last-range 0) (/= r last-range))
          (outbuf-put-octets out out-delim))
        (outbuf-put-span out sap
                         (the fixnum (+ start pos))
                         (the fixnum (+ start bulk-end)))
        (setf printed t
              last-range r
              pos bulk-end))
      (when (and (> c-end hi) (= pos c-start))
        (multiple-value-setq (last-range printed)
          (%put-split-char plan out sap start c-start c-end r
                           last-range printed))
        (setf pos c-end))
      (values pos last-range printed))))

(defun %put-selected-bytes-no-partial (plan out sap start end)
  "Write the selected bytes of SAP[START..END) without splitting multibyte
UTF-8 characters (-b -n), matching GNU cut 9.12 range and delimiter semantics."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (loop with ranges = (cut-plan-ranges plan)
        with size of-type fixnum = (length ranges)
        with len of-type fixnum = (- end start)
        with pos of-type fixnum = 0
        with last-range of-type fixnum = -1
        with printed = nil
        for r of-type fixnum from 0 below size by 2
        for lo of-type fixnum = (aref ranges r)
        for hi of-type fixnum = (min (aref ranges (1+ r)) len)
        while (<= lo len)
        when (< pos hi)
          do (when (< pos (1- lo))
               (multiple-value-setq (pos last-range printed)
                 (%put-head-char plan out sap start len r (1- lo) pos
                                 last-range printed)))
             (when (< pos hi)
               (multiple-value-setq (pos last-range printed)
                 (%put-range-bytes plan out sap start len r hi pos
                                   last-range printed)))))

;;; UTF-8 blank scanning and multibyte delimiters

(declaim (inline %find-blank-utf8 %skip-blanks-utf8))
(defun %find-blank-utf8 (sap start end)
  "Offset of the first ASCII or Unicode blank in SAP[START..END), or -1."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((i start))
    (declare (type fixnum i))
    (loop while (<= (the fixnum (+ i 8)) end)
          do (let* ((c (sb-sys:sap-ref-64 sap i))
                    (m (logior (%swar-blank-mask c) (%swar-e1-e3-mask c))))
               (declare (type (unsigned-byte 64) c m))
               (cond
                 ((zerop m) (incf i 8))
                 (t
                  (let* ((p (the fixnum (+ i (%swar-first-lane m))))
                         (b0 (sb-sys:sap-ref-8 sap p)))
                    (declare (type fixnum p)
                             (type (unsigned-byte 8) b0))
                    (when (< b0 128)
                      (return-from %find-blank-utf8 p))
                    (when (and (<= (the fixnum (+ p 3)) end)
                               (%utf8-blank-3-p b0
                                                (sb-sys:sap-ref-8 sap (1+ p))
                                                (sb-sys:sap-ref-8 sap
                                                                  (+ p 2))))
                      (return-from %find-blank-utf8 p))
                    (setf i (1+ p)))))))
    (loop while (< i end)
          do (let ((b0 (sb-sys:sap-ref-8 sap i)))
               (declare (type (unsigned-byte 8) b0))
               (cond
                 ((%blank-p b0) (return-from %find-blank-utf8 i))
                 ((and (<= #xe1 b0 #xe3)
                       (<= (the fixnum (+ i 3)) end)
                       (%utf8-blank-3-p b0
                                        (sb-sys:sap-ref-8 sap (1+ i))
                                        (sb-sys:sap-ref-8 sap (+ i 2))))
                  (return-from %find-blank-utf8 i)))
               (incf i))
          finally (return -1))))

(defun %skip-blanks-utf8 (sap start end)
  "Offset of the first non-blank in SAP[START..END) under UTF-8, or END."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((i start))
    (declare (type fixnum i))
    (loop while (< i end)
          do (let ((b0 (sb-sys:sap-ref-8 sap i)))
               (declare (type (unsigned-byte 8) b0))
               (cond
                 ((%blank-p b0)
                  (incf i)
                  (when (and (< i end) (%blank-p (sb-sys:sap-ref-8 sap i)))
                    (loop while (<= (the fixnum (+ i 8)) end)
                          do (let ((non (logxor (%swar-blank-mask
                                                 (sb-sys:sap-ref-64 sap i))
                                                #x8080808080808080)))
                               (declare (type (unsigned-byte 64) non))
                               (cond
                                 ((zerop non) (incf i 8))
                                 (t (setf i (the fixnum (+ i (%swar-first-lane
                                                              non))))
                                    (return)))))))
                 ((and (<= #xe1 b0 #xe3)
                       (<= (the fixnum (+ i 3)) end)
                       (%utf8-blank-3-p b0
                                        (sb-sys:sap-ref-8 sap (1+ i))
                                        (sb-sys:sap-ref-8 sap (+ i 2))))
                  (incf i 3))
                 (t (return-from %skip-blanks-utf8 i)))))
    end))

(defun %find-raw-byte-utf8 (sap start end target)
  "Offset of an invalid UTF-8 byte TARGET (>= 128) in SAP[START..END) without
matching bytes inside valid multibyte sequences, or -1."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type (unsigned-byte 8) target))
  (loop with i of-type fixnum = start
        while (< i end)
        do (loop while (and (<= (the fixnum (+ i 8)) end)
                            (zerop (logand (sb-sys:sap-ref-64 sap i)
                                           #x8080808080808080)))
                 do (incf i 8))
           (when (>= i end)
             (return -1))
           (let ((b (sb-sys:sap-ref-8 sap i)))
             (declare (type (unsigned-byte 8) b))
             (cond
               ((< b 128) (incf i))
               (t
                (multiple-value-bind (cp next) (utf8-decode-sap sap i end)
                  (declare (ignore cp)
                           (type fixnum next))
                  (when (and (= next (1+ i)) (= b target))
                    (return i))
                  (setf i next)))))
        finally (return -1)))

(declaim (inline %find-delim-bytes))
(defun %find-delim-bytes (sap start end literal)
  "Offset of multibyte delimiter LITERAL in SAP[START..END), or -1, using
cons-re's runtime-tiered literal scanner."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end)
           (type (simple-array (unsigned-byte 8) (*)) literal))
  (let* ((dlen (length literal))
         (limit (the fixnum (+ (- end dlen) 1))))
    (declare (type fixnum dlen limit))
    (if (<= limit start)
        -1
        (simd-find-literal-sap-forward sap start limit literal
                                       0 (1- dlen) nil))))

;;; Blanks

(declaim (inline %find-blank %skip-blanks))
(defun %find-blank (sap start end)
  "The offset of the first space or tab in SAP[START..END), or -1."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((i start))
    (declare (type fixnum i))
    (loop while (<= (the fixnum (+ i 8)) end)
          do (let ((m (%swar-blank-mask (sb-sys:sap-ref-64 sap i))))
               (declare (type (unsigned-byte 64) m))
               (unless (zerop m)
                 (return-from %find-blank
                   (the fixnum (+ i (%swar-first-lane m))))))
             (incf i 8))
    (loop while (< i end)
          when (%blank-p (sb-sys:sap-ref-8 sap i))
            do (return i)
          do (incf i)
          finally (return -1))))

(defun %skip-blanks (sap start end)
  "The offset of the first byte in SAP[START..END) that is not a space or tab,
or END if there is none."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((i start))
    (declare (type fixnum i))
    (loop while (<= (the fixnum (+ i 8)) end)
          do (let ((non (logxor (%swar-blank-mask (sb-sys:sap-ref-64 sap i))
                                #x8080808080808080)))
               (declare (type (unsigned-byte 64) non))
               (unless (zerop non)
                 (return-from %skip-blanks
                   (the fixnum (+ i (%swar-first-lane non))))))
             (incf i 8))
    (loop while (< i end)
          unless (%blank-p (sb-sys:sap-ref-8 sap i))
            do (return i)
          do (incf i)
          finally (return end))))

(declaim (inline %next-delimiter))
(defun %next-delimiter (plan sap start end)
  "The offset of the next field delimiter in SAP[START..END), or -1."
  (declare (type cut-plan plan)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((dbytes (cut-plan-delim-bytes plan)))
    (cond
      ((cut-plan-whitespace plan)
       (if (cut-plan-utf8 plan)
           (%find-blank-utf8 sap start end)
           (%find-blank sap start end)))
      (dbytes
       (%find-delim-bytes sap start end dbytes))
      ((and (cut-plan-utf8 plan) (>= (cut-plan-delim plan) 128))
       (%find-raw-byte-utf8 sap start end (cut-plan-delim plan)))
      (t
       (find-byte sap start end (cut-plan-delim plan))))))

(declaim (inline %after-delimiter))
(defun %after-delimiter (plan sap delimiter end)
  "Where the next field starts when a delimiter is at DELIMITER."
  (declare (type cut-plan plan)
           (type sb-sys:system-area-pointer sap)
           (type fixnum delimiter end))
  (let ((dbytes (cut-plan-delim-bytes plan)))
    (cond
      ((cut-plan-whitespace plan)
       (if (cut-plan-utf8 plan)
           (%skip-blanks-utf8 sap delimiter end)
           (%skip-blanks sap delimiter end)))
      (dbytes
       (the fixnum (+ delimiter (length dbytes))))
      (t
       (the fixnum (1+ delimiter))))))

;;; Fields

(defun %put-selected-fields (plan out sap start end first-delim second-start)
  "Write the selected fields of the line SAP[START..END), whose first delimiter
is at FIRST-DELIM and whose second field starts at SECOND-START, with the
output delimiter between them."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end first-delim second-start))
  (let* ((ranges (cut-plan-ranges plan))
         (size (length ranges)))
    (declare (type fixnum size))
    (when (zerop size)
      (return-from %put-selected-fields nil))
    (loop with out-delim = (the (simple-array (unsigned-byte 8) (*))
                             (cut-plan-out-delim plan))
          with merge = (cut-plan-merge plan)
          with trimmed-p = (eq (cut-plan-whitespace plan) :trimmed)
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
          do (let ((next-start (if (= index 1)
                                   second-start
                                   (%after-delimiter plan sap next end))))
               (declare (type fixnum next-start))
               (when (and trimmed-p (= next-start end))
                 (return nil))
               (setf field-start next-start
                     next (%next-delimiter plan sap next-start end))))))

(defun %put-line (plan out sap start end)
  "Write the selected parts of the line SAP[START..END), then the line
delimiter. A line without a field delimiter is written whole, or not at all if
the plan suppresses those."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start end))
  (let ((trimmed-p (eq (cut-plan-whitespace plan) :trimmed)))
    (when trimmed-p
      (setf start (if (cut-plan-utf8 plan)
                      (%skip-blanks-utf8 sap start end)
                      (%skip-blanks sap start end))))
    (cond
      ((not (cut-plan-fields-p plan))
       (cond
         ((cut-plan-chars-p plan)
          (%put-selected-chars plan out sap start end))
         ((cut-plan-no-partial plan)
          (%put-selected-bytes-no-partial plan out sap start end))
         (t
          (%put-selected-bytes plan out sap start end))))
      (t
       (let ((first-delim (%next-delimiter plan sap start end)))
         (declare (type fixnum first-delim))
         (cond
           ((< first-delim 0)
            (when (cut-plan-suppress plan)
              (return-from %put-line nil))
            (outbuf-put-span out sap start end))
           (t
            (let ((second-start (%after-delimiter plan sap first-delim end)))
              (declare (type fixnum second-start))
              (cond
                ((and trimmed-p (= second-start end))
                 (when (cut-plan-suppress plan)
                   (return-from %put-line nil))
                 (outbuf-put-span out sap start first-delim))
                (t
                 (%put-selected-fields
                  plan out sap start end first-delim second-start))))))))))
  (outbuf-put-byte out (cut-plan-line-delim plan)))

;;; plan.cl ends here

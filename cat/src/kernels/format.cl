;;; kernels/format.cl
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

;;; The formatting engine behind -n -b -s -E -T -v (and -A -e -t).
;;;
;;; cat.c processes one byte at a time with a small state machine.  The
;;; engine here runs the same machine, but looks at 64 input bytes at a
;;; time: a classifier produces a 64-bit mask with a bit set for every
;;; byte that needs attention (newline, control or high byte, tab, CR
;;; before newline -- depending on the options).  Runs of plain bytes
;;; between those bits are copied with one 64-byte load/store, and only
;;; the marked bytes go through the state machine.  An input block with
;;; no marked byte at all costs a classify, a test and a copy.
;;;
;;; State (cat.c's `newlines', `pending_cr' and the line counter) lives
;;; in the FMT structure so that it survives across blocks and files.
;;;
;;;   NEWLINES  -1  in the middle of a line
;;;              0  at the start of a line, after a non-empty line
;;;              1  after one empty line
;;;              2  after two or more empty lines
;;;
;;; The state at the start of a stream is 0, exactly as if the stream
;;; were preceded by "x\n".  That makes the state at any point a
;;; function of the last three bytes (see ENTRY-STATE), which is what
;;; lets the chunk-parallel driver start in the middle of a file.

;;; Code:

(in-package :cat.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Worst case output for one 64-byte vector: every byte a newline with
;;; "^M", "$", a 31-byte counter and slack for the 8-byte copy, i.e.
;;; well under 64 * 48 bytes.  The kernels stop and ask for a flush when
;;; less than this much room is left.
(defconstant +out-headroom+ 4096)

(defconstant +flag-number+ 1)
(defconstant +flag-numbering-blanks+ 2)
(defconstant +flag-ends+ 4)
(defconstant +flag-squeeze+ 8)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (fmt (:copier copy-fmt-struct)
                  (:constructor make-fmt-struct))
    ;; options
    (number nil :type boolean)
    (nonblank nil :type boolean)
    (ends nil :type boolean)
    (squeeze nil :type boolean)
    (vmode nil :type boolean)
    (tabs nil :type boolean)
    (implementation :generic :type (member :generic :avx2 :avx512))
    ;; carried state
    (newlines 0 :type fixnum)
    (pending-cr nil :type boolean)
    (counter nil :type (or null line-counter))
    ;; table: 256 x u64 emit entries
    (etab (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
    (etab-owned-p nil :type boolean)
    ;; output buffer
    (out (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
    (out-owned-p nil :type boolean)
    (out-cap 0 :type fixnum)
    (out-len 0 :type fixnum)))

(declaim (inline fmt-need-newlines-p fmt-cr-event-p))
(defun fmt-need-newlines-p (fmt)
  "Does the line state matter for this option set?"
  (or (fmt-number fmt) (fmt-ends fmt) (fmt-squeeze fmt)))

(defun fmt-cr-event-p (fmt)
  "A CR needs a look at its successor only for -E without -v."
  (and (fmt-ends fmt) (not (fmt-vmode fmt))))


;;; Tables

(defun %emit-entry (&rest bytes)
  (declare (type list bytes))
  (let ((e (length bytes)))
    (declare (type (unsigned-byte 62) e))
    (setf e (ash e 32))
    (loop for b of-type (unsigned-byte 8) in bytes
          for shift of-type (integer 0 32) from 0 by 8
          do (setf e (logior e (ash b shift))))
    e))

(defun %escape-entry (b vmode tabs)
  "Return the table entry of the byte B under -v if VMODE and -T if TABS."
  (declare (type (unsigned-byte 8) b))
  (cond
    ((= b 9) (if tabs (%emit-entry 94 73) 0))
    ((or (not vmode) (= b 10) (<= 32 b 126)) 0)
    ((< b 32) (%emit-entry 94 (+ b 64)))
    ((= b 127) (%emit-entry 94 63))
    ((< b 160) (%emit-entry 77 45 94 (+ (- b 128) 64)))
    ((< b 255) (%emit-entry 77 45 (- b 128)))
    (t (%emit-entry 77 45 94 63))))

(defun %make-escape-tables ()
  "Return the tables of the four ways -v and -T combine."
  ;; Run once, while loading.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((tables (make-array 1024 :element-type '(unsigned-byte 64))))
    (dotimes (i 1024 tables)
      (setf (aref tables i)
            (%escape-entry (logand i 255) (logbitp 9 i) (logbitp 8 i))))))

(declaim (type (simple-array (unsigned-byte 64) (1024)) +escape-tables+))
(sb-ext:define-load-time-global +escape-tables+ (%make-escape-tables))

(defun %fill-tables (fmt)
  "Copy into FMT the table that its options ask for."
  ;; The table is raw memory.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((etab (fmt-etab fmt))
        (tables +escape-tables+)
        (start (+ (if (fmt-vmode fmt) 512 0) (if (fmt-tabs fmt) 256 0))))
    (dotimes (b 256)
      (setf (sb-sys:sap-ref-64 etab (* 8 b)) (aref tables (+ start b))))))

(defun %allocate-fmt (fmt)
  "Give FMT its own counter (when numbering), table, and output buffer."
  (declare (type fmt fmt)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((done nil))
    (unwind-protect
         (progn
           (when (fmt-number fmt)
             (setf (fmt-counter fmt) (make-line-counter)))
           (setf (fmt-etab fmt) (make-buffer (* 8 256))
                 (fmt-etab-owned-p fmt) t
                 (fmt-out fmt) (make-buffer (fmt-out-cap fmt))
                 (fmt-out-owned-p fmt) t)
           (%fill-tables fmt)
           (setf done t)
           fmt)
      (unless done (free-fmt fmt)))))

(defun make-fmt (config &key (implementation :generic) (out-cap (* 512 1024)))
  "Build the formatting state for CONFIG, with an output buffer of
   OUT-CAP bytes (it must exceed +OUT-HEADROOM+)."
  (declare (type cat-config config)
           (type fixnum out-cap))
  (assert (> out-cap (* 2 +out-headroom+)))
  (%allocate-fmt (make-fmt-struct
                  :number (cat-config-number config)
                  :nonblank (cat-config-number-nonblank config)
                  :ends (cat-config-show-ends config)
                  :squeeze (cat-config-squeeze-blank config)
                  :vmode (cat-config-show-nonprinting config)
                  :tabs (cat-config-show-tabs config)
                  :implementation implementation
                  :out-cap out-cap)))

(defun free-fmt (fmt)
  "Release owned foreign buffers and counter in FMT. Safe to call repeatedly."
  (declare (type fmt fmt)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (fmt-etab-owned-p fmt)
    (free-buffer (fmt-etab fmt)))
  (setf (fmt-etab fmt) (sb-sys:int-sap 0)
        (fmt-etab-owned-p fmt) nil)
  (when (fmt-out-owned-p fmt)
    (free-buffer (fmt-out fmt)))
  (setf (fmt-out fmt) (sb-sys:int-sap 0)
        (fmt-out-owned-p fmt) nil
        (fmt-out-cap fmt) 0
        (fmt-out-len fmt) 0)
  (when (fmt-counter fmt)
    (free-line-counter (fmt-counter fmt))
    (setf (fmt-counter fmt) nil))
  nil)

(defun fmt-clone-borrowed (fmt out-sap out-cap)
  "Clone FMT for a worker thread, borrowing its read-only ETAB and using the
   pooled OUT-SAP / OUT-CAP as its output buffer. Allocates a line counter only
   when FMT numbers lines."
  (declare (type fmt fmt)
           (type sb-sys:system-area-pointer out-sap)
           (type fixnum out-cap)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (assert (> out-cap (* 2 +out-headroom+)))
  (let ((new (copy-fmt-struct fmt)))
    (setf (fmt-counter new) (when (fmt-number fmt) (make-line-counter))
          (fmt-etab new) (fmt-etab fmt)
          (fmt-etab-owned-p new) nil
          (fmt-out new) out-sap
          (fmt-out-owned-p new) nil
          (fmt-out-cap new) out-cap
          (fmt-out-len new) 0)
    new))

(defun fmt-clone (fmt &optional (out-cap (fmt-out-cap fmt)))
  "A new FMT with the same options and tables but its own state and
   buffers (one per worker thread), optionally with output capacity OUT-CAP."
  ;; Buffers are raw memory.
  (declare (type fmt fmt)
           (type fixnum out-cap)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (assert (> out-cap (* 2 +out-headroom+)))
  (let ((new (copy-fmt-struct fmt)))
    (setf (fmt-counter new) nil
          (fmt-etab new) (sb-sys:int-sap 0)
          (fmt-out new) (sb-sys:int-sap 0)
          (fmt-out-cap new) out-cap
          (fmt-out-len new) 0)
    (%allocate-fmt new)))


;;; Entry state from the preceding bytes

(declaim (inline entry-state))
(defun entry-state (b1 b2 b3)
  "The NEWLINES state after a stream whose last three bytes were B3 B2
   B1 (B1 is the latest).  Each argument is true when that byte was a
   newline."
  (cond ((not b1) -1)
        ((not b2) 0)
        ((not b3) 1)
        (t 2)))


;;; The kernel

(defconstant +ones+ #x0101010101010101)
(defconstant +highs+ #x8080808080808080)
(defconstant +lows7+ #x7F7F7F7F7F7F7F7F)

(declaim (inline %swar-eq %swar-nonprintable %swar-gather))
(defun %swar-eq (w byte)
  "High bit of each byte of W that equals BYTE."
  (declare (type (unsigned-byte 64) w)
           (type (unsigned-byte 8) byte)
           (optimize (speed 3) (safety 0))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((x (logxor w (* byte +ones+)))
         (sub (ldb (byte 64 0) (- (logior x +highs+) +ones+))))
    (declare (type (unsigned-byte 64) x sub))
    (logandc2 +highs+ (logior sub x))))

(defun %swar-nonprintable (w)
  "High bit of each byte of W outside 32..126 (< 32 or >= 127)."
  (declare (type (unsigned-byte 64) w)
           (optimize (speed 3) (safety 0))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((low (logand w +lows7+))
         (ge32 (ldb (byte 64 0) (+ low (* #x60 +ones+))))
         (is127 (ldb (byte 64 0) (+ low +ones+))))
    (declare (type (unsigned-byte 64) low ge32 is127))
    (logandc2 +highs+ (logandc2 ge32 (logior w is127)))))

(defun %swar-gather (m)
  "Collect the high bit of each byte of M into the low 8 bits."
  (declare (type (unsigned-byte 64) m)
           (optimize (speed 3) (safety 0)))
  (ldb (byte 8 56)
       (ldb (byte 64 0)
            (* (ash m -7) #x0102040810204080))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %reduce-tree (op forms)
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (if (null (cdr forms))
        (car forms)
        (let* ((mid (ash (length forms) -1))
               (left (subseq forms 0 mid))
               (right (subseq forms mid)))
          `(,op ,(%reduce-tree op left)
                ,(%reduce-tree op right)))))

  (defun %combine-classify-mask
      (vmode-p tabs-p nl-p cr-p nonprintable eq-byte-fn andc2-fn ior-fn)
    "Combine backend-specific byte-class primitives into an attention bitmask
     form for compile-time option flags VMODE-P, TABS-P, NL-P, CR-P."
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (cond
      (vmode-p
       (let ((drop nil))
         (unless tabs-p (push (funcall eq-byte-fn 9) drop))
         (unless nl-p (push (funcall eq-byte-fn 10) drop))
         (cond ((null drop) nonprintable)
               ((null (cdr drop))
                (funcall andc2-fn nonprintable (car drop)))
               (t
                (funcall andc2-fn nonprintable
                         (funcall ior-fn (car drop) (cadr drop)))))))
      (t
       (let ((parts nil))
         (when cr-p (push (funcall eq-byte-fn 13) parts))
         (when nl-p (push (funcall eq-byte-fn 10) parts))
         (when tabs-p (push (funcall eq-byte-fn 9) parts))
         (cond ((null parts) 0)
               ((null (cdr parts)) (car parts))
               ((null (cddr parts))
                (funcall ior-fn (car parts) (cadr parts)))
               (t
                (funcall ior-fn (car parts)
                         (funcall ior-fn (cadr parts) (caddr parts))))))))))

(defmacro %word-swar-mask (k vmode-p tabs-p nl-p cr-p)
  `(let ((w (sb-sys:sap-ref-64 in (+ i ,k))))
     (declare (type (unsigned-byte 64) w))
     ,(%combine-classify-mask
       vmode-p tabs-p nl-p cr-p
       '(%swar-nonprintable w)
       (lambda (b) `(%swar-eq w ,b))
       (lambda (a b) `(logandc2 ,a ,b))
       (lambda (a b) `(logior ,a ,b)))))

(defmacro %swar-gather-4 (m0 m1 m2 m3 base-shift)
  (declare (type (integer 0 32) base-shift))
  `(logior ,(if (zerop base-shift)
                `(%swar-gather ,m0)
                `(ldb (byte 64 0) (ash (%swar-gather ,m0) ,base-shift)))
           (ldb (byte 64 0) (ash (%swar-gather ,m1) ,(+ base-shift 8)))
           (ldb (byte 64 0) (ash (%swar-gather ,m2) ,(+ base-shift 16)))
           (ldb (byte 64 0) (ash (%swar-gather ,m3) ,(+ base-shift 24)))))

(defmacro %format-chunk64-generic (vmode-p tabs-p nl-p cr-p)
  "Single-pass 64B SWAR classifier in two 32B halves (<= 4 live masks, zero
   reloads, zero multiplies on plain halves)."
  (if (not (or vmode-p tabs-p nl-p cr-p))
      `(let ((vn 64))
         (declare (type (integer 1 64) vn))
         (%format-plain-chunk (%copy64-generic) ,nl-p ,cr-p)
         (incf i 64))
      `(let ((m0 (%word-swar-mask 0 ,vmode-p ,tabs-p ,nl-p ,cr-p))
             (m1 (%word-swar-mask 8 ,vmode-p ,tabs-p ,nl-p ,cr-p))
             (m2 (%word-swar-mask 16 ,vmode-p ,tabs-p ,nl-p ,cr-p))
             (m3 (%word-swar-mask 24 ,vmode-p ,tabs-p ,nl-p ,cr-p)))
         (declare (type (unsigned-byte 64) m0 m1 m2 m3))
         (if (zerop (logior m0 m1 m2 m3))
             (let ((m4 (%word-swar-mask 32 ,vmode-p ,tabs-p ,nl-p ,cr-p))
                   (m5 (%word-swar-mask 40 ,vmode-p ,tabs-p ,nl-p ,cr-p))
                   (m6 (%word-swar-mask 48 ,vmode-p ,tabs-p ,nl-p ,cr-p))
                   (m7 (%word-swar-mask 56 ,vmode-p ,tabs-p ,nl-p ,cr-p)))
               (declare (type (unsigned-byte 64) m4 m5 m6 m7))
               (if (zerop (logior m4 m5 m6 m7))
                   (let ((vn 64))
                     (declare (type (integer 1 64) vn))
                     (%format-plain-chunk (%copy64-generic) ,nl-p ,cr-p))
                   (let ((vn 64)
                         (sp (%swar-gather-4 m4 m5 m6 m7 32)))
                     (declare (type (integer 1 64) vn)
                              (type (unsigned-byte 64) sp))
                     (%format-marked-chunk %copy-run-generic ,nl-p ,cr-p))))
             (let* ((lo (%swar-gather-4 m0 m1 m2 m3 0))
                    (m4 (%word-swar-mask 32 ,vmode-p ,tabs-p ,nl-p ,cr-p))
                    (m5 (%word-swar-mask 40 ,vmode-p ,tabs-p ,nl-p ,cr-p))
                    (m6 (%word-swar-mask 48 ,vmode-p ,tabs-p ,nl-p ,cr-p))
                    (m7 (%word-swar-mask 56 ,vmode-p ,tabs-p ,nl-p ,cr-p))
                    (vn 64)
                    (sp (if (zerop (logior m4 m5 m6 m7))
                            lo
                            (logior lo (%swar-gather-4 m4 m5 m6 m7 32)))))
               (declare (type (unsigned-byte 64) lo m4 m5 m6 m7 sp)
                        (type (integer 1 64) vn))
               (%format-marked-chunk %copy-run-generic ,nl-p ,cr-p)))
         (incf i 64))))

(defmacro %classify-generic (vmode-p tabs-p nl-p cr-p)
  "64-bit attention mask for IN[I..I+63], tree-reduced."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (not (or vmode-p tabs-p nl-p cr-p))
      0
      (%reduce-tree
       'logior
       (loop for k of-type fixnum from 0 below 64 by 8
             for g = `(%swar-gather (%word-swar-mask ,k ,vmode-p ,tabs-p ,nl-p
                                                     ,cr-p))
             collect (if (zerop k)
                         g
                         `(ldb (byte 64 0) (ash ,g ,k)))))))

(defmacro %copy-run-generic (run)
  "Copy RUN bytes (1..63) from IN+I+Q to OUT+O, 8 bytes at a time."
  `(let ((s (sb-sys:sap+ in (+ i q)))
         (d (sb-sys:sap+ out o))
         (n ,run))
     (declare (type (integer 1 63) n))
     (loop for off of-type (integer 0 64) from 0 below n by 8
           do (setf (sb-sys:sap-ref-64 d off) (sb-sys:sap-ref-64 s off)))))

(defmacro %copy64-generic ()
  "Copy 64 bytes from IN+I to OUT+O."
  `(let ((s (sb-sys:sap+ in i))
         (d (sb-sys:sap+ out o)))
     (setf (sb-sys:sap-ref-64 d 0)  (sb-sys:sap-ref-64 s 0)
           (sb-sys:sap-ref-64 d 8)  (sb-sys:sap-ref-64 s 8)
           (sb-sys:sap-ref-64 d 16) (sb-sys:sap-ref-64 s 16)
           (sb-sys:sap-ref-64 d 24) (sb-sys:sap-ref-64 s 24)
           (sb-sys:sap-ref-64 d 32) (sb-sys:sap-ref-64 s 32)
           (sb-sys:sap-ref-64 d 40) (sb-sys:sap-ref-64 s 40)
           (sb-sys:sap-ref-64 d 48) (sb-sys:sap-ref-64 s 48)
           (sb-sys:sap-ref-64 d 56) (sb-sys:sap-ref-64 s 56))))

#+cat-avx512
(progn
  (defmacro %classify-avx512 (vmode-p tabs-p nl-p cr-p)
    "Uses the block V that the kernel has loaded."
    `(macrolet ((bits (form)
                  `(the (unsigned-byte 64) (avx512bw:m8.64-value ,form))))
       ,(%combine-classify-mask
         vmode-p tabs-p nl-p cr-p
         '(bits (avx512bw:u8.64-mask>= (avx512bw:u8.64- v c32) c95))
         (lambda (b)
           `(bits (avx512bw:u8.64-mask= v ,(ecase b (9 'c9) (10 'c10)
                                             (13 'c13)))))
         (lambda (a b) `(logandc2 ,a ,b))
         (lambda (a b) `(logior ,a ,b)))))

  (defmacro %copy64-avx512 (run)
    `(let ((n ,run)
           (si (the fixnum (+ i q))))
       (declare (type (integer 1 63) n)
                (type fixnum si))
       (cond
         ((<= n 8)
          (setf (sb-sys:sap-ref-64 out o) (sb-sys:sap-ref-64 in si)))
         #+cat-avx2
         ((<= n 32)
          (setf (avx2:u8.32-sap-ref out o) (avx2:u8.32-sap-ref in si)))
         (t
          (setf (avx512bw:u8.64-sap-ref out o)
                (avx512bw:u8.64-sap-ref in si))))))

  ;; A plain chunk is V as it stands, with no second load.
  (defmacro %store64-avx512 ()
    `(setf (avx512bw:u8.64-sap-ref out o) v)))

#+cat-avx2
(progn
  (defmacro %classify-avx2 (vmode-p tabs-p nl-p cr-p)
    "Combine byte-class masks in YMM registers with one movemask per 32B half."
    (if (not (or vmode-p tabs-p nl-p cr-p))
        0
        `(macrolet ((half (v)
                      `(let ((v ,v))
                         (declare (type avx2:u8.32 v)
                                  (ignorable v))
                         (ldb (byte 32 0)
                              (avx2:u8.32-movemask
                               ,(%combine-classify-mask
                                 ,vmode-p ,tabs-p ,nl-p ,cr-p
                                 '(avx2:u8.32>= (avx2:u8.32- v c32) c95)
                                 (lambda (b)
                                   `(avx2:u8.32= v ,(ecase b (9 'c9) (10 'c10)
                                                      (13 'c13))))
                                 (lambda (a b) `(avx2:u8.32-andc1 ,b ,a))
                                 (lambda (a b) `(avx2:u8.32-or ,a ,b))))))))
           (logior (the (unsigned-byte 32) (half v0))
                   (the (unsigned-byte 64)
                        (ash (the (unsigned-byte 32) (half v1)) 32))))))

  (defmacro %copy64-avx2 (run)
    `(let ((n ,run)
           (si (the fixnum (+ i q))))
       (declare (type (integer 1 63) n)
                (type fixnum si))
       (cond
         ((<= n 8)
          (setf (sb-sys:sap-ref-64 out o) (sb-sys:sap-ref-64 in si)))
         ((<= n 32)
          (setf (avx2:u8.32-sap-ref out o) (avx2:u8.32-sap-ref in si)))
         (t
          (setf (avx2:u8.32-sap-ref out o) (avx2:u8.32-sap-ref in si)
                (avx2:u8.32-sap-ref out (the fixnum (+ o 32)))
                (avx2:u8.32-sap-ref in (the fixnum (+ si 32))))))))

  (defmacro %store64-avx2 ()
    `(setf (avx2:u8.32-sap-ref out o) v0
           (avx2:u8.32-sap-ref out (+ o 32)) v1)))

;;; The pieces of a format kernel.  They are macros that share the kernel's
;;; variables: OUT and O are the output buffer and the position in it, IN and
;;; I the input and the start of the chunk, VN the bytes in the chunk, Q the
;;; first of them not yet copied, SP the bit mask of those that need work.

(defmacro %emit (byte)
  `(progn (setf (sb-sys:sap-ref-8 out o) ,byte)
          (incf o)))

;; Work common to every output byte of a line's content: a deferred CR, then
;; the line number at line start.
(defmacro %prelude (nl-p cr-event-p)
  `(progn
     ,@(when cr-event-p
         `((when pcr
             (%emit 13)
             (setf pcr nil))))
     ,@(when nl-p
         `((when (>= nls 0)
             (when (logtest flags +flag-number+)
               (setf o (counter-emit cbuf out o)))
             (setf nls -1))))))

(defmacro %format-newline (cr-event-p)
  `(block newline
     (incf nls)
     (when (> nls 0)
       (when (>= nls 2)
         (setf nls 2)
         (when (logtest flags +flag-squeeze+)
           (return-from newline)))
       (when (logtest flags +flag-numbering-blanks+)
         (setf o (counter-emit cbuf out o))))
     ,(if cr-event-p
          `(progn
             (when pcr
               (%emit 94) (%emit 77)
               (setf pcr nil))
             (%emit 36))
          `(when (logtest flags +flag-ends+)
             (%emit 36)))
     (%emit 10)))

;; A CR at position P of the chunk, which is to be shown as ^M if a newline
;; follows it.
(defmacro %format-cr (nl-p)
  `(progn
     (%prelude ,nl-p t)
     (let ((next (if (< (+ i p 1) end)
                     (sb-sys:sap-ref-8 in (+ i p 1))
                     lookahead)))
       (declare (type fixnum next))
       (cond ((= next 10) (%emit 94) (%emit 77))
             ((< next 0) (setf pcr t))
             (t (%emit 13))))))

;; Any other byte B is replaced by what the table ETAB has for it.
(defmacro %format-escape (nl-p cr-event-p)
  `(progn
     (%prelude ,nl-p ,cr-event-p)
     (let* ((e (sb-sys:sap-ref-64 etab (* 8 b)))
            (len (ash e -32)))
       (declare (type (unsigned-byte 64) e)
                (type (integer 0 4) len))
       (setf (sb-sys:sap-ref-32 out o) (ldb (byte 32 0) e))
       (incf o len))))

(defmacro %format-marked-byte (nl-p cr-event-p)
  `(let ((b (sb-sys:sap-ref-8 in (+ i p))))
     (cond
       ,@(when nl-p
           `(((= b 10) (%format-newline ,cr-event-p))))
       ,@(when cr-event-p
           `(((= b 13) (%format-cr ,nl-p))))
       (t (%format-escape ,nl-p ,cr-event-p)))))

;; A chunk with nothing to replace is copied as it is.
(defmacro %format-plain-chunk (plain nl-p cr-event-p)
  `(progn
     ,(cond
        ((and nl-p cr-event-p)
         `(when (or pcr (>= nls 0))
            (%prelude t t)))
        (cr-event-p
         `(when pcr
            (%prelude nil t)))
        (nl-p
         `(when (>= nls 0)
            (%prelude t nil))))
     ,plain
     (incf o vn)))

;; Otherwise the runs between the bytes marked in SP are copied, and each
;; marked byte is dealt with on its own.
(defmacro %format-marked-chunk (copy-run nl-p cr-event-p)
  `(let ((q 0))
     (declare (type fixnum q))
     (loop
       (let ((p (ftzcnt sp)))
         (declare (type (integer 0 63) p))
         (setf sp (logand sp (1- sp)))
         (when (> p q)
           (let ((run (- p q)))
             (declare (type (integer 1 63) run))
             (%prelude ,nl-p ,cr-event-p)
             (,copy-run run)
             (incf o run)))
         (%format-marked-byte ,nl-p ,cr-event-p)
         (setf q (1+ p))
         (when (zerop sp)
           (return))))
     (when (< q vn)
       (let ((run (- vn q)))
         (declare (type (integer 1 63) run))
         (%prelude ,nl-p ,cr-event-p)
         (,copy-run run)
         (incf o run)))))

;; One chunk of VN bytes.  BLOCK is the bindings it needs, MARKS the bytes
;; that need work, and PLAIN copies the chunk when none does.
(defmacro %format-chunk (block marks vn copy-run plain nl-p cr-event-p)
  `(let* (,@block
          (vn ,vn)
          (sp ,marks))
     (declare (type (integer 1 64) vn)
              (type (unsigned-byte 64) sp))
     (if (zerop sp)
         (%format-plain-chunk ,plain ,nl-p ,cr-event-p)
         (%format-marked-chunk ,copy-run ,nl-p ,cr-event-p))
     (incf i vn)))

;; Binds the state carried in FMT, and the kernel's other variables.
(defmacro %with-format-state ((vector-constants nl-p cr-event-p) &body body)
  `(let* ((out (fmt-out fmt))
          (limit (- (fmt-out-cap fmt) +out-headroom+))
          (etab (fmt-etab fmt))
          ,@(when nl-p
              `((cbuf (let ((lc (fmt-counter fmt)))
                        (if lc (line-counter-sap lc) (sb-sys:int-sap 0))))
                (flags (logior (if (fmt-number fmt) +flag-number+ 0)
                               (if (and (fmt-number fmt)
                                        (not (fmt-nonblank fmt)))
                                   +flag-numbering-blanks+
                                   0)
                               (if (fmt-ends fmt) +flag-ends+ 0)
                               (if (fmt-squeeze fmt) +flag-squeeze+ 0)))
                (nls (fmt-newlines fmt))))
          ,@(when cr-event-p
              `((pcr (fmt-pending-cr fmt))))
          (o (fmt-out-len fmt))
          (i start)
          ,@vector-constants)
     (declare (type sb-sys:system-area-pointer out etab)
              (type fixnum limit o i)
              ,@(when nl-p
                  `((type sb-sys:system-area-pointer cbuf)
                    (type (unsigned-byte 4) flags)
                    (type fixnum nls)))
              ,@(when cr-event-p
                  `((type boolean pcr)))
              (ignorable etab ,@(when nl-p '(cbuf flags))
                         ,@(mapcar #'car vector-constants)))
     ,@body))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %variant-name (base vmode-k tabs-k nl-k cr-k)
    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
    (intern (format nil "%~A-~D~D~D~D"
                    base
                    (if vmode-k 1 0)
                    (if tabs-k 1 0)
                    (if nl-k 1 0)
                    (if cr-k 1 0))
            :cat.api)))

(defmacro %define-format-variant
    (fn-name classify copy-run vector-constants block plain chunk64
     vmode-k tabs-k nl-k cr-k)
  `(defun ,fn-name (fmt in start end lookahead)
     (declare (type fmt fmt)
              (type sb-sys:system-area-pointer in)
              (type fixnum start end lookahead)
              (ignorable lookahead)
              (optimize (speed 3) (safety 1))
              ,@(let ((sym (find-symbol "UNPIN-NIL" "SB-EXT")))
                  (when sym `((,sym))))
              (sb-ext:muffle-conditions sb-ext:compiler-note))
     (%with-format-state (,vector-constants ,nl-k ,cr-k)
       (locally (declare (optimize (speed 3) (safety 0)))
         (loop while (and (<= (+ i 64) end) (<= o limit))
               do ,(if chunk64
                       `(,chunk64 ,vmode-k ,tabs-k ,nl-k ,cr-k)
                       `(%format-chunk ,block
                                       (,classify ,vmode-k ,tabs-k ,nl-k ,cr-k)
                                       64 ,copy-run ,plain ,nl-k ,cr-k)))
         (when (and (<= o limit) (< i end))
           (let ((rest (- end i)))
             (declare (type (integer 1 63) rest))
             (%format-chunk ,block
                            (logand (ldb (byte 64 0) (1- (ash 1 rest)))
                                    (,classify ,vmode-k ,tabs-k ,nl-k ,cr-k))
                            rest ,copy-run ,plain ,nl-k ,cr-k))))
       ,@(when nl-k
           `((setf (fmt-newlines fmt) nls)))
       ,@(when cr-k
           `((setf (fmt-pending-cr fmt) pcr)))
       (setf (fmt-out-len fmt) o)
       i)))

(defmacro define-format-kernel
    (name classify copy-run &key vector-constants block plain chunk64)
  "Define NAME, (fmt in start end lookahead) => position reached.

   Formats the bytes IN[START, END) onto the output buffer of FMT,
   continuing the carried state in FMT.  Stops early, with the position
   reached, when the output buffer is nearly full; the caller flushes
   and calls again.  Up to 63 bytes past END must be readable and 64
   past the output position writable.

   LOOKAHEAD is the byte that follows END in the stream, or -1 if that
   is not known (end of input, or a block boundary of a stream read
   sequentially).  It decides whether a trailing CR is shown as ^M."
  (let ((combos '((t t t nil)
                  (t t nil nil)
                  (t nil t nil)
                  (t nil nil nil)
                  (nil t t t)
                  (nil t t nil)
                  (nil t nil nil)
                  (nil nil t t)
                  (nil nil t nil)
                  (nil nil nil nil))))
    (flet ((combo-key (vk tk nk ck)
             (logior (if vk 8 0) (if tk 4 0) (if nk 2 0) (if ck 1 0))))
      `(progn
         ,@(loop for (vk tk nk ck) in combos
                 for vname = (%variant-name name vk tk nk ck)
                 collect `(%define-format-variant
                           ,vname ,classify ,copy-run ,vector-constants ,block
                           ,plain ,chunk64 ,vk ,tk ,nk ,ck))
         (defun ,name (fmt in start end lookahead)
           (declare (type fmt fmt)
                    (type sb-sys:system-area-pointer in)
                    (type fixnum start end lookahead)
                    (optimize (speed 3) (safety 1))
                    (sb-ext:muffle-conditions sb-ext:compiler-note))
           (let ((key (logior (if (fmt-vmode fmt) 8 0)
                              (if (fmt-tabs fmt) 4 0)
                              (if (fmt-need-newlines-p fmt) 2 0)
                              (if (fmt-cr-event-p fmt) 1 0))))
             (declare (type (unsigned-byte 4) key))
             (ecase key
               ,@(loop for (vk tk nk ck) in combos
                       collect `(,(combo-key vk tk nk ck)
                                 (,(%variant-name name vk tk nk ck)
                                  fmt in start end lookahead))))))))))

(define-format-kernel format-block-generic
  %classify-generic
  %copy-run-generic
  :plain (%copy64-generic)
  :chunk64 %format-chunk64-generic)

#+cat-avx2
(define-format-kernel format-block-avx2
  %classify-avx2
  %copy64-avx2
  :vector-constants
  ((c9  (avx2:u8.32 9))
   (c10 (avx2:u8.32 10))
   (c13 (avx2:u8.32 13))
   (c32 (avx2:u8.32 32))
   (c95 (avx2:u8.32 95)))
  :block ((v0 (avx2:u8.32-sap-ref in i))
          (v1 (avx2:u8.32-sap-ref in (+ i 32))))
  :plain (%store64-avx2))

#+cat-avx512
(define-format-kernel format-block-avx512
  %classify-avx512
  %copy64-avx512
  :vector-constants
  ((c9  (avx512bw:u8.64 9))
   (c10 (avx512bw:u8.64 10))
   (c13 (avx512bw:u8.64 13))
   (c32 (avx512bw:u8.64 32))
   (c95 (avx512bw:u8.64 95)))
  :block ((v (avx512bw:u8.64-sap-ref in i)))
  :plain (%store64-avx512))

(declaim (inline format-block))
(defun format-block (fmt in start end lookahead)
  (declare (type fmt fmt)
           (type sb-sys:system-area-pointer in)
           (type fixnum start end lookahead))
  #+cat-avx512
  (when (eq (fmt-implementation fmt) :avx512)
    (return-from format-block
      (format-block-avx512 fmt in start end lookahead)))
  #+cat-avx2
  (when (eq (fmt-implementation fmt) :avx2)
    (return-from format-block
      (format-block-avx2 fmt in start end lookahead)))
  (format-block-generic fmt in start end lookahead))


;;; Counting numbered lines (first pass of the chunk-parallel driver)
;;;
;;; The number of line numbers a block consumes, given the two bytes
;;; before it.  A line number is printed
;;;   (a) for a newline that directly follows a newline, unless -s drops
;;;       it because the two before it were newlines too (only without
;;;       -b, which does not number empty lines), and
;;;   (b) for a non-newline byte that follows a newline.

(defun %count-nl-swar (in n)
  "Count newline bytes (10) in IN[0..N) with a 255-word SWAR byte-sum
   accumulator (zero multiplies, zero popcounts in the inner loop)."
  (declare (type sb-sys:system-area-pointer in)
           (type fixnum n)
           (optimize (speed 3) (safety 0))
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((total 0)
        (i 0)
        (limit8 (logand n -8)))
    (declare (type fixnum total i limit8))
    (loop while (< i limit8)
          do (let ((batch-end (min limit8 (the fixnum (+ i (* 255 8)))))
                   (acc 0))
               (declare (type fixnum batch-end)
                        (type (unsigned-byte 64) acc))
               (loop while (< i batch-end)
                     do (setf acc (ldb (byte 64 0)
                                       (+ acc (ash (%swar-eq (sb-sys:sap-ref-64
                                                              in i) 10)
                                                   -7)))
                              i (the fixnum (+ i 8))))
               (let* ((s1 (ldb (byte 64 0)
                               (+ (logand acc #x00ff00ff00ff00ff)
                                  (logand (ash acc -8) #x00ff00ff00ff00ff))))
                      (s2 (ldb (byte 64 0) (+ s1 (ash s1 -16)))))
                 (declare (type (unsigned-byte 64) s1 s2))
                 (incf total (ldb (byte 16 0) (+ s2 (ash s2 -32)))))))
    (loop while (< i n)
          do (when (= (sb-sys:sap-ref-8 in i) 10)
               (incf total))
             (incf i))
    total))

;; One full 64-byte chunk.  The variables are those of the kernel.
(defmacro %count-chunk64 (newline-bits mode)
  `(let* ((m ,newline-bits)
          (p1 (logior (ldb (byte 64 0) (ash m 1)) prev1))
          ,@(when (eq mode :squeeze)
              `((p2 (logior (ldb (byte 64 0) (ash m 2)) prev2
                            (ash prev1 1))))))
     (declare (type (unsigned-byte 64) m p1 ,@(when (eq mode :squeeze) '(p2))))
     (incf count
           (the fixnum
                ,(ecase mode
                   (:nonblank `(fpopcount (logandc2 p1 m)))
                   (:squeeze  `(fpopcount (logandc2 p1 (logand m p2)))))))
     ,@(when (eq mode :squeeze)
         `((setf prev2 (ldb (byte 1 62) m))))
     (setf prev1 (ldb (byte 1 63) m))
     (incf i 64)))

(defmacro define-count-kernel
    (name nl-mask-at &key vector-constants plain-nl-form)
  `(defun ,name (in n prev1 prev2 squeeze nonblank)
     (declare (type sb-sys:system-area-pointer in)
              (type fixnum n)
              (type (integer 0 1) prev1 prev2)
              (type boolean squeeze nonblank)
              (optimize (speed 3) (safety 1))
              (sb-ext:muffle-conditions sb-ext:compiler-note))
     (when (zerop n)
       (return-from ,name 0))
     (locally (declare (optimize (speed 3) (safety 0)))
       (let ((count 0)
             (i 0)
             ,@vector-constants)
         (declare (type fixnum count i)
                  (ignorable ,@(mapcar #'car vector-constants)))
         (cond
           ;; Plain -n: sum(p1[0..n-1]) =
           ;; prev1 + total_nl(0..n-1) - last_byte_is_nl.
           ((and (not nonblank) (not squeeze))
            (let ((nl-total
                    ,(or plain-nl-form
                         `(let ((acc 0))
                            (declare (type fixnum acc))
                            (loop while (<= (+ i 256) n)
                                  do (incf acc
                                           (the fixnum
                                                (+ (fpopcount (,nl-mask-at i))
                                                   (fpopcount
                                                    (,nl-mask-at (+ i 64)))
                                                   (fpopcount
                                                    (,nl-mask-at (+ i 128)))
                                                   (fpopcount
                                                    (,nl-mask-at (+ i 192))))))
                                     (incf i 256))
                            (loop while (<= (+ i 64) n)
                                  do (incf acc (fpopcount (,nl-mask-at i)))
                                     (incf i 64))
                            (loop while (< i n)
                                  do (when (= (sb-sys:sap-ref-8 in i) 10)
                                       (incf acc))
                                     (incf i))
                            acc))))
              (declare (type fixnum nl-total))
              (the fixnum
                   (+ prev1 nl-total
                      (if (= (sb-sys:sap-ref-8 in (the fixnum (1- n))) 10) -1
                          0)))))
           (t
            (if nonblank
                (loop while (<= (+ i 64) n)
                      do (%count-chunk64 (,nl-mask-at i) :nonblank))
                (loop while (<= (+ i 64) n)
                      do (%count-chunk64 (,nl-mask-at i) :squeeze)))
            (loop while (< i n)
                  do (let ((nl (if (= (sb-sys:sap-ref-8 in i) 10) 1 0)))
                       (declare (type (integer 0 1) nl))
                       (if (= nl 1)
                           (when (and (= prev1 1)
                                      (not nonblank)
                                      (not (and squeeze (= prev2 1))))
                             (incf count))
                           (when (= prev1 1)
                             (incf count)))
                       (setf prev2 prev1
                             prev1 nl))
                     (incf i))
            count))))))

(defmacro %nl-mask-generic-at (pos)
  `(let ((i ,pos))
     (declare (type fixnum i))
     (%classify-generic nil nil t nil)))

(define-count-kernel count-numbered-generic
  %nl-mask-generic-at
  :plain-nl-form (%count-nl-swar in n))

#+cat-avx2
(progn
  (defmacro %nl-mask-avx2-at (pos)
    (let ((p (gensym "P")))
      `(let* ((,p ,pos)
              (lo (ldb (byte 32 0)
                       (avx2:u8.32-movemask
                        (avx2:u8.32= (avx2:u8.32-sap-ref in ,p) c10))))
              (hi (ldb (byte 32 0)
                       (avx2:u8.32-movemask
                        (avx2:u8.32= (avx2:u8.32-sap-ref in (+ ,p 32)) c10)))))
         (declare (type fixnum ,p)
                  (type (unsigned-byte 32) lo hi))
         (logior lo (the (unsigned-byte 64) (ash hi 32))))))
  (define-count-kernel count-numbered-avx2
    %nl-mask-avx2-at
    :vector-constants ((c10 (avx2:u8.32 10)))))

#+cat-avx512
(progn
  (defmacro %nl-mask-avx512-at (pos)
    `(the (unsigned-byte 64)
          (avx512bw:m8.64-value
           (avx512bw:u8.64-mask= (avx512bw:u8.64-sap-ref in ,pos) c10))))
  (define-count-kernel count-numbered-avx512
    %nl-mask-avx512-at
    :vector-constants ((c10 (avx512bw:u8.64 10)))))

(declaim (ftype (function (t) (values keyword &optional))
                resolve-implementation))

(declaim (inline %count-numbered))
(defun %count-numbered (impl in n prev1 prev2 squeeze nonblank)
  (declare (type keyword impl)
           (type sb-sys:system-area-pointer in)
           (type fixnum n)
           (type (integer 0 1) prev1 prev2)
           (type boolean squeeze nonblank))
  (ecase impl
    #+cat-avx512
    (:avx512 (count-numbered-avx512 in n prev1 prev2 squeeze nonblank))
    #+cat-avx2
    (:avx2 (count-numbered-avx2 in n prev1 prev2 squeeze nonblank))
    (:generic (count-numbered-generic in n prev1 prev2 squeeze nonblank))))

(defun count-numbered
    (in n prev1 prev2 &key squeeze nonblank (implementation nil))
  "How many line numbers the N bytes at IN consume when numbering with
   -n (or -b if NONBLANK), given that the byte before them was a newline
   if PREV1 is 1 and the one before that if PREV2 is 1.  IMPLEMENTATION
   defaults to NIL (best available kernel).  Only bytes in [IN, IN + N)
   are read."
  (check-type n (integer 0 #.most-positive-fixnum))
  (%count-numbered (resolve-implementation implementation)
                   in n prev1 prev2 (and squeeze t) (and nonblank t)))

;;; kernels/format.cl ends here

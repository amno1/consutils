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
    ;; output buffer
    (out (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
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
  "Give FMT its own counter, table and output buffer.  If one cannot be had,
release what FMT holds."
  (declare (type fmt fmt))
  ;; Buffers are raw memory.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((done nil))
    (unwind-protect
         (progn
           (setf (fmt-counter fmt) (make-line-counter)
                 (fmt-etab fmt) (make-buffer (* 8 256))
                 (fmt-out fmt) (make-buffer (fmt-out-cap fmt)))
           (%fill-tables fmt)
           (setf done t)
           fmt)
      (unless done (free-fmt fmt)))))

(defun make-fmt (config &key (implementation :generic) (out-cap (* 256 1024)))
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
  (free-buffer (fmt-etab fmt))
  (free-buffer (fmt-out fmt))
  (when (fmt-counter fmt)
    (free-line-counter (fmt-counter fmt))))

(defun fmt-clone (fmt)
  "A new FMT with the same options and tables but its own state and
   buffers (one per worker thread)."
  ;; Buffers are raw memory.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((new (copy-fmt-struct fmt)))
    (setf (fmt-counter new) nil
          (fmt-etab new) (sb-sys:int-sap 0)
          (fmt-out new) (sb-sys:int-sap 0)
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

(declaim (inline %swar-eq %swar-printable %swar-gather))
(defun %swar-eq (w byte)
  "High bit of each byte of W that equals BYTE (exact, no carries
   between bytes)."
  (declare (type (unsigned-byte 64) w)
           (type (unsigned-byte 8) byte)
           (optimize (speed 3) (safety 1)))
  ;; The result is an unsigned word, boxed in the out-of-line copy.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((x (logxor w (* byte +ones+))))
    (declare (type (unsigned-byte 64) x))
    (logandc2 +highs+
              (logior (ldb (byte 64 0) (+ (logand x +lows7+) +lows7+))
                      x))))

(defun %swar-printable (w)
  "High bit of each byte of W in 32..126."
  (declare (type (unsigned-byte 64) w) (optimize (speed 3) (safety 1)))
  ;; The result is an unsigned word, boxed in the out-of-line copy.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((low (logand w +lows7+))
         (ge32 (logand (ldb (byte 64 0) (+ low (* #x60 +ones+))) +highs+))
         (is127 (logand (ldb (byte 64 0) (+ low +ones+)) +highs+)))
    (declare (type (unsigned-byte 64) low ge32 is127))
    (logandc2 (logandc2 ge32 is127) w)))

(defun %swar-gather (m)
  "Collect the high bit of each byte of M into the low 8 bits."
  (declare (type (unsigned-byte 64) m) (optimize (speed 3) (safety 1)))
  (ldb (byte 8 56)
       (ldb (byte 64 0)
            (* (ash m -7) #x0102040810204080))))

(defmacro %classify-generic ()
  "Mask of bytes of the block at IN+I that need attention, eight bytes
   at a time (SWAR)."
  `(let ((m 0))
     (declare (type (unsigned-byte 64) m))
     (loop for k of-type (integer 0 64) from 0 below 64 by 8
           do (let* ((w (sb-sys:sap-ref-64 in (+ i k)))
                     (s 0)
                     ;; Wanted only where one of NL and VMODE holds.
                     (nlbits (if (eq nl vmode) 0 (%swar-eq w 10))))
                (declare (type (unsigned-byte 64) w s nlbits))
                (when vmode
                  (setf s (logxor +highs+ (%swar-printable w))))
                (when (and vmode (not tabs))
                  (setf s (logandc2 s (%swar-eq w 9))))
                (when (and vmode (not nl))
                  (setf s (logandc2 s nlbits)))
                ;; With VMODE both are in S already.
                (when (and tabs (not vmode))
                  (setf s (logior s (%swar-eq w 9))))
                (when (and nl (not vmode))
                  (setf s (logior s nlbits)))
                (when cr-event
                  (setf s (logior s (%swar-eq w 13))))
                (setf m (logior m (ldb (byte 64 0) (ash (%swar-gather s) k))))))
     m))

(defmacro %copy64-generic ()
  "Copy 64 bytes from IN+I+Q to OUT+O."
  `(let ((s (sb-sys:sap+ in (+ i q)))
         (d (sb-sys:sap+ out o)))
     (setf (sb-sys:sap-ref-64 d 0)  (sb-sys:sap-ref-64 s 0)
           (sb-sys:sap-ref-64 d 8)  (sb-sys:sap-ref-64 s 8)
           (sb-sys:sap-ref-64 d 16) (sb-sys:sap-ref-64 s 16)
           (sb-sys:sap-ref-64 d 24) (sb-sys:sap-ref-64 s 24)
           (sb-sys:sap-ref-64 d 32) (sb-sys:sap-ref-64 s 32)
           (sb-sys:sap-ref-64 d 40) (sb-sys:sap-ref-64 s 40)
           (sb-sys:sap-ref-64 d 48) (sb-sys:sap-ref-64 s 48)
           (sb-sys:sap-ref-64 d 56) (sb-sys:sap-ref-64 s 56))))

#+avx512
(progn
  (defmacro %classify-avx512 ()
    "Uses the block V that the kernel has loaded."
    `(let ((sp 0))
       (declare (type (unsigned-byte 64) sp))
       (macrolet ((bits (form)
                    `(the (unsigned-byte 64) (avx512bw:m8.64-value ,form))))
         (when vmode
           ;; bytes below 32 and from 127 up: (b - 32) >= 95 as unsigned
           (setf sp (bits (avx512bw:u8.64-mask>= (avx512bw:u8.64- v c32) c95)))
           (unless tabs
             (setf sp (logandc2 sp (bits (avx512bw:u8.64-mask= v c9)))))
           (unless nl
             (setf sp (logandc2 sp (bits (avx512bw:u8.64-mask= v c10))))))
         ;; With VMODE both are in SP already.
         (when (and tabs (not vmode))
           (setf sp (logior sp (bits (avx512bw:u8.64-mask= v c9)))))
         (when (and nl (not vmode))
           (setf sp (logior sp (bits (avx512bw:u8.64-mask= v c10)))))
         (when cr-event
           (setf sp (logior sp (bits (avx512bw:u8.64-mask= v c13))))))
       sp))

  (defmacro %copy64-avx512 ()
    `(setf (avx512bw:u8.64-sap-ref out o)
           (avx512bw:u8.64-sap-ref in (+ i q))))

  ;; A plain chunk is V as it stands, with no second load.
  (defmacro %store64-avx512 ()
    `(setf (avx512bw:u8.64-sap-ref out o) v)))

#+avx2
(progn
  (defmacro %classify-avx2 ()
    "Two 32-byte halves, V0 and V1, which the kernel has loaded; each yields a
32-bit movemask."
    `(macrolet ((half (v)
                  `(let ((v ,v)
                         (sp 0))
                     (declare (type avx2:u8.32 v)
                              (type (unsigned-byte 32) sp))
                     (macrolet ((bits (form)
                                  `(ldb (byte 32 0)
                                        (avx2:u8.32-movemask ,form))))
                       (when vmode
                         ;; (b - 32) >= 95 unsigned, as max(t, 95) = t
                         (let ((tt (avx2:u8.32- v c32)))
                           (setf
                            sp (bits (avx2:u8.32= (avx2:u8.32-max tt c95) tt))))
                         (unless tabs
                           (setf sp (logandc2 sp (bits (avx2:u8.32= v c9)))))
                         (unless nl
                           (setf sp (logandc2 sp (bits (avx2:u8.32= v c10))))))
                       (when (and tabs (not vmode))
                         (setf sp (logior sp (bits (avx2:u8.32= v c9)))))
                       (when (and nl (not vmode))
                         (setf sp (logior sp (bits (avx2:u8.32= v c10)))))
                       (when cr-event
                         (setf sp (logior sp (bits (avx2:u8.32= v c13))))))
                     sp)))
       (logior (the (unsigned-byte 32) (half v0))
               (the (unsigned-byte 64)
                    (ash (the (unsigned-byte 32) (half v1)) 32)))))

  (defmacro %copy64-avx2 ()
    `(setf (avx2:u8.32-sap-ref out o) (avx2:u8.32-sap-ref in (+ i q))
           (avx2:u8.32-sap-ref out (+ o 32))
           (avx2:u8.32-sap-ref in (+ i q 32))))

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
(defmacro %prelude ()
  `(progn
     (when pcr
       (%emit 13)
       (setf pcr nil))
     (when (>= nls 0)
       (when number
         (setf o (counter-emit cbuf out o)))
       (setf nls -1))))

(defmacro %format-newline ()
  `(block newline
     (incf nls)
     (when (> nls 0)
       (when (>= nls 2)
         (setf nls 2)
         (when squeeze
           (return-from newline)))
       (when numbering-blanks
         (setf o (counter-emit cbuf out o))))
     (when ends
       (when pcr
         (%emit 94) (%emit 77)
         (setf pcr nil))
       (%emit 36))
     (%emit 10)))

;; A CR at position P of the chunk, which is to be shown as ^M if a newline
;; follows it.
(defmacro %format-cr ()
  `(progn
     (%prelude)
     (let ((next (if (< (+ i p 1) end)
                     (sb-sys:sap-ref-8 in (+ i p 1))
                     lookahead)))
       (declare (type fixnum next))
       (cond ((= next 10) (%emit 94) (%emit 77))
             ((< next 0) (setf pcr t))
             (t (%emit 13))))))

;; Any other byte B is replaced by what the table ETAB has for it.
(defmacro %format-escape ()
  `(progn
     (%prelude)
     (let* ((e (sb-sys:sap-ref-64 etab (* 8 b)))
            (len (ash e -32)))
       (declare (type (unsigned-byte 64) e)
                (type (integer 0 4) len))
       (setf (sb-sys:sap-ref-32 out o) (ldb (byte 32 0) e))
       (incf o len))))

(defmacro %format-marked-byte ()
  `(let ((b (sb-sys:sap-ref-8 in (+ i p))))
     (cond
       ((= b 10) (%format-newline))
       ((and cr-event (= b 13)) (%format-cr))
       (t (%format-escape)))))

;; A chunk with nothing to replace is copied as it is.
(defmacro %format-plain-chunk (copy64)
  `(let ((q 0))
     (declare (type fixnum q) (ignorable q))
     (when (or pcr (>= nls 0))
       (%prelude))
     ,copy64
     (incf o vn)))

;; Otherwise the runs between the bytes marked in SP are copied, and each
;; marked byte is dealt with on its own.
(defmacro %format-marked-chunk (copy64)
  `(let ((q 0))
     (declare (type fixnum q))
     (loop
       (let ((p (sb-kernel:count-trailing-zeros sp)))
         (declare (type (integer 0 63) p))
         (setf sp (logand sp (1- sp)))
         (when (> p q)
           (%prelude)
           ,copy64
           (incf o (- p q)))
         (%format-marked-byte)
         (setf q (1+ p))
         (when (zerop sp)
           (return))))
     (when (< q vn)
       (%prelude)
       ,copy64
       (incf o (- vn q)))))

;; One chunk of VN bytes.  BLOCK is the bindings it needs, MARKS the bytes
;; that need work, and PLAIN copies the chunk when none does.
(defmacro %format-chunk (block marks vn copy64 plain)
  `(let* (,@block
          (vn ,vn)
          (sp ,marks))
     (declare (type (integer 1 64) vn)
              (type (unsigned-byte 64) sp))
     (if (zerop sp)
         (%format-plain-chunk ,plain)
         (%format-marked-chunk ,copy64))
     (incf i vn)))

;; Binds the state carried in FMT, and the kernel's other variables.
(defmacro %with-format-state ((vector-constants) &body body)
  `(let* ((out (fmt-out fmt))
          (limit (- (fmt-out-cap fmt) +out-headroom+))
          (etab (fmt-etab fmt))
          (cbuf (line-counter-sap (fmt-counter fmt)))
          (number (fmt-number fmt))
          (numbering-blanks (and number (not (fmt-nonblank fmt))))
          (ends (fmt-ends fmt))
          (squeeze (fmt-squeeze fmt))
          (vmode (fmt-vmode fmt))
          (tabs (fmt-tabs fmt))
          (nl (fmt-need-newlines-p fmt))
          (cr-event (fmt-cr-event-p fmt))
          (nls (if nl (fmt-newlines fmt) -1))
          (pcr (fmt-pending-cr fmt))
          (o (fmt-out-len fmt))
          (i start)
          ,@vector-constants)
     (declare (type sb-sys:system-area-pointer out etab cbuf)
              (type fixnum limit nls o i)
              (type boolean number numbering-blanks ends squeeze vmode tabs
                    nl cr-event pcr)
              (ignorable etab cbuf tabs vmode cr-event))
     ,@body))

(defmacro define-format-kernel
    (name classify copy64 &key vector-constants block (plain copy64))
  "Define NAME, (fmt in start end lookahead) => position reached.

   Formats the bytes IN[START, END) onto the output buffer of FMT,
   continuing the carried state in FMT.  Stops early, with the position
   reached, when the output buffer is nearly full; the caller flushes
   and calls again.  Up to 63 bytes past END must be readable and 64
   past the output position writable.

   LOOKAHEAD is the byte that follows END in the stream, or -1 if that
   is not known (end of input, or a block boundary of a stream read
   sequentially).  It decides whether a trailing CR is shown as ^M."
  `(defun ,name (fmt in start end lookahead)
     (declare (type fmt fmt)
              (type sb-sys:system-area-pointer in)
              (type fixnum start end lookahead)
              (optimize (speed 3) (safety 1))
              (sb-ext:unpin-nil)
              (sb-ext:muffle-conditions sb-ext:compiler-note))
     (%with-format-state (,vector-constants)
       ;; Whole chunks first, where the sizes are constants.
       (loop while (and (<= (+ i 64) end) (<= o limit))
             do (%format-chunk ,block ,classify 64 ,copy64 ,plain))
       (when (and (< i end) (< (- end i) 64) (<= o limit))
         (let ((rest (- end i)))
           (declare (type (integer 1 63) rest))
           (%format-chunk ,block
                          (logand (ldb (byte 64 0) (1- (ash 1 rest)))
                                  ,classify)
                          rest ,copy64 ,plain)))
       ;; Without a need for the line state, NLS never held it.
       (when nl
         (setf (fmt-newlines fmt) nls))
       (setf (fmt-pending-cr fmt) pcr
             (fmt-out-len fmt) o)
       i)))

(define-format-kernel format-block-generic
  (%classify-generic)
  (%copy64-generic))

#+avx2
(define-format-kernel format-block-avx2
  (%classify-avx2)
  (%copy64-avx2)
  :vector-constants
  ((c9  (avx2:u8.32 9))
   (c10 (avx2:u8.32 10))
   (c13 (avx2:u8.32 13))
   (c32 (avx2:u8.32 32))
   (c95 (avx2:u8.32 95)))
  :block ((v0 (avx2:u8.32-sap-ref in i))
          (v1 (avx2:u8.32-sap-ref in (+ i 32))))
  :plain (%store64-avx2))

#+avx512
(define-format-kernel format-block-avx512
  (%classify-avx512)
  (%copy64-avx512)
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
  #+avx512
  (when (eq (fmt-implementation fmt) :avx512)
    (return-from format-block
      (format-block-avx512 fmt in start end lookahead)))
  #+avx2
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

;; One chunk of VN bytes, of which VALID has the bits.  The variables are
;; those of the kernel.
(defmacro %count-chunk (newline-bits vn valid)
  `(let* ((m (logand ,valid ,newline-bits))
          ;; bit k of P1 / P2: was byte k-1 / k-2 a newline?
          (p1 (logior (ldb (byte 64 0) (ash m 1)) prev1))
          (p2 (logior (ldb (byte 64 0) (ash m 2)) prev2 (ash prev1 1))))
     (declare (type (unsigned-byte 64) m p1 p2))
     (incf count
           (the fixnum
                (+ (if nonblank
                       0
                       (fpopcount (logandc2 (logand m p1)
                                             (if squeeze p2 0))))
                   (fpopcount (logandc2 (logand p1 ,valid) m)))))
     (setf prev2 (if (>= ,vn 2)
                     (ldb (byte 1 0) (ash m (- 2 ,vn)))
                     prev1)
           prev1 (ldb (byte 1 0) (ash m (- 1 ,vn))))
     (incf i ,vn)))

(defmacro define-count-kernel (name newline-bits &optional vector-constants)
  `(defun ,name (in n prev1 prev2 squeeze nonblank)
     (declare (type sb-sys:system-area-pointer in)
              (type fixnum n)
              (type (integer 0 1) prev1 prev2)
              (type boolean squeeze nonblank)
              (optimize (speed 3) (safety 1))
              (sb-ext:muffle-conditions sb-ext:compiler-note))
     (let ((count 0)
           (i 0)
           ,@vector-constants)
       (declare (type fixnum count i)
                (ignorable ,@(mapcar #'car vector-constants)))
       ;; Whole chunks first, where the sizes are constants.
       (loop while (<= (+ i 64) n)
             do (%count-chunk ,newline-bits 64 #xFFFFFFFFFFFFFFFF))
       (when (< i n)
         (let* ((vn (- n i))
                (valid (ldb (byte 64 0) (1- (ash 1 vn)))))
           (declare (type (integer 1 63) vn)
                    (type (unsigned-byte 64) valid))
           (%count-chunk ,newline-bits vn valid)))
       count)))

(define-count-kernel count-numbered-generic
  (let ((m 0))
    (declare (type (unsigned-byte 64) m))
    (loop for k of-type (integer 0 64) from 0 below 64 by 8
          do (setf m (logior m (ldb (byte 64 0)
                                    (ash (%swar-gather
                                          (%swar-eq
                                           (sb-sys:sap-ref-64 in (+ i k)) 10))
                                         k)))))
    m))

#+avx2
(define-count-kernel count-numbered-avx2
  (let ((lo (ldb (byte 32 0)
                 (avx2:u8.32-movemask
                  (avx2:u8.32= (avx2:u8.32-sap-ref in i) c10))))
        (hi (ldb (byte 32 0)
                 (avx2:u8.32-movemask
                  (avx2:u8.32= (avx2:u8.32-sap-ref in (+ i 32)) c10)))))
    (declare (type (unsigned-byte 32) lo hi))
    (logior lo (the (unsigned-byte 64) (ash hi 32))))
  ((c10 (avx2:u8.32 10))))

#+avx512
(define-count-kernel count-numbered-avx512
  (the (unsigned-byte 64)
       (avx512bw:m8.64-value
        (avx512bw:u8.64-mask= (avx512bw:u8.64-sap-ref in i) c10)))
  ((c10 (avx512bw:u8.64 10))))

(defun count-numbered
    (in n prev1 prev2 &key squeeze nonblank (implementation :generic))
  "How many line numbers the N bytes at IN consume when numbering with
   -n (or -b if NONBLANK), given that the byte before them was a newline
   if PREV1 is 1 and the one before that if PREV2 is 1."
  (declare (type fixnum n))
  #+avx512
  (when (eq implementation :avx512)
    (return-from count-numbered
      (count-numbered-avx512 in n prev1 prev2 squeeze nonblank)))
  #+avx2
  (when (eq implementation :avx2)
    (return-from count-numbered
      (count-numbered-avx2 in n prev1 prev2 squeeze nonblank)))
  (count-numbered-generic in n prev1 prev2 squeeze nonblank))

;;; kernels/format.cl ends here

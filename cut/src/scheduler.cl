;;; scheduler.cl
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

;;; Cutting one large regular file across persistent worker threads from
;;; conslib.pool.
;;;
;;; The region [START, END) is partitioned into fixed chunks. Chunk K owns
;;; every line whose first byte lies in its nominal slice [S_k, E_k):
;;;
;;;   * For K > 0, the worker reads 1 look-behind byte into SAP[-1] (using
;;;     conslib.pool's 64-byte pad-before slack). If SAP[-1] is not
;;;     LINE-DELIM, it skips forward to the first LINE-DELIM in its nominal
;;;     slice; if none lies before E_k - 1, chunk K owns zero lines.
;;;
;;;   * Each worker also reads up to +PARALLEL-TAIL-SIZE+ bytes past E_k in
;;;     the same pread(2) so a line crossing E_k finishes with no second read.
;;;     Only a line extending past that tail falls back to streaming pread(2).
;;;
;;;   * Each worker cuts into the output half of its pooled scratch buffer
;;;     (spilling directly through OUT's WRITE-FN under TURN if output overflows)
;;;     and writes to OUT-FD in chunk order under TURN.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +parallel-chunk-size+ (* 512 1024)
  "Nominal input bytes per parallel chunk.")

(defconstant +parallel-tail-size+ 4096
  "Extra bytes read past each chunk to finish a trailing line in one pread.")

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (pjob (:copier nil))
    (plan nil :type cut-plan)
    (fd 0 :type fixnum)
    (out-fd 1 :type fixnum)
    (start 0 :type fixnum)
    (end 0 :type fixnum)
    (chunk +parallel-chunk-size+ :type fixnum)
    (in-cap 0 :type fixnum)
    (out-cap 0 :type fixnum)
    (nchunks 0 :type fixnum)
    (mutex (sb-thread:make-mutex :name "cut-job"))
    (turn-queue (sb-thread:make-waitqueue))
    (next-chunk 0 :type sb-ext:word)
    (turn 0 :type fixnum)
    (aborted nil :type boolean)
    (failure nil)))

(defun pjob-fail (job kind errno)
  (declare (type pjob job))
  (sb-thread:with-mutex ((pjob-mutex job))
    (unless (pjob-aborted job)
      (setf (pjob-failure job) (cons kind errno)
            (pjob-aborted job) t))
    (sb-thread:condition-broadcast (pjob-turn-queue job))))

(defun %pjob-wait-turn (job k)
  "Wait until TURN equals K or JOB is aborted. Returns true if TURN == K."
  (declare (type pjob job)
           (type fixnum k))
  (sb-thread:with-mutex ((pjob-mutex job))
    (loop
      (cond ((pjob-aborted job) (return nil))
            ((= (pjob-turn job) k) (return t))
            (t (sb-thread:condition-wait (pjob-turn-queue job)
                                         (pjob-mutex job)))))))

(defun %pjob-advance-turn (job k have-turn)
  "Advance TURN past K, waiting for TURN == K first unless HAVE-TURN is true."
  (declare (type pjob job)
           (type fixnum k))
  (sb-thread:with-mutex ((pjob-mutex job))
    (unless have-turn
      (loop until (or (= (pjob-turn job) k) (pjob-aborted job))
            do (sb-thread:condition-wait (pjob-turn-queue job)
                                         (pjob-mutex job))))
    (unless (pjob-aborted job)
      (setf (pjob-turn job) (1+ k))
      (sb-thread:condition-broadcast (pjob-turn-queue job))
      t)))

;;; Cutting a contiguous region SAP[0..LEN) into OUT

(declaim (inline %cut-lines-from %cut-region-scanned))

(defun %cut-lines-from (plan out sap start from len)
  "Cut the lines of SAP[START..LEN) one at a time, ending with a line that has no
delimiter.  FROM is where to look for the first delimiter."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start from len))
  (loop with line-delim = (cut-plan-line-delim plan)
        for nl of-type fixnum = (find-byte sap from len line-delim)
        while (and (>= nl 0) (null (outbuf-error out)))
        do (%put-line plan out sap start nl)
           (setf start (1+ nl)
                 from start)
        finally (when (and (< start len) (null (outbuf-error out)))
                  (%put-line plan out sap start len))))

(defun %cut-region-scanned (plan out walk sap len)
  "Cut SAP[0..LEN) with the field or character walker that fits PLAN."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index len))
  (cond
    ((cut-plan-chars-p plan)
     (%reset-walk walk)
     (let ((pos (walk-chars-chunk plan out walk sap 0 len)))
       (declare (type buffer-index pos))
       (walk-chars-tail plan out walk sap pos len len)
       (walk-chars-finish-eof plan out walk sap len)))
    ((cut-plan-whitespace plan)
     (%reset-walk walk 0 (if (eq (cut-plan-whitespace plan) :trimmed) 0 1))
     (let ((pos (walk-ws-chunk plan out walk sap 0 len)))
       (declare (type buffer-index pos))
       (walk-ws-tail plan out walk sap pos len len)
       (walk-ws-finish-eof plan out walk sap len)))
    (t
     (%reset-walk walk)
     (let ((pos (walk-chunk plan out walk sap 0 len)))
       (declare (type buffer-index pos))
       (walk-tail plan out walk sap pos len)
       (walk-finish-eof plan out walk sap len)))))

(defun %cut-region (plan out walk sap len)
  "Cut all lines in SAP[0..LEN) to OUT, reusing WALK. Any trailing bytes without
a line delimiter are cut as a final line (as at EOF)."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index len))
  (when (or (zerop len) (outbuf-error out))
    (return-from %cut-region nil))
  (cond
    ((not (cut-plan-scanner plan))
     (%cut-lines-from plan out sap 0 0 len))
    ((or (cut-plan-fields-p plan) (cut-plan-chars-p plan))
     (%cut-region-scanned plan out walk sap len))
    (t
     (multiple-value-bind (start scanned)
         (walk-bytes-chunk plan out sap 0 0 len)
       (declare (type buffer-index start scanned))
       (%cut-lines-from plan out sap start (max start scanned) len)))))

;;; Streaming a single line that extends past +PARALLEL-TAIL-SIZE+

(defun %compact-long-walk (plan out walk src len dst)
  "Compact WALK after scanning SRC[0..LEN), moving any retained bytes to DST.
Returns the number of retained bytes in DST."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer src dst)
           (type fixnum len))
  (cond
    ((walk-open walk)
     (%flush-open-prefix plan out walk src len)
     (setf (walk-line-start walk) 0
           (walk-field-start walk) 0
           (walk-pending-start walk) 0
           (walk-pending-end walk) 0)
     0)
    ((walk-done walk)
     (walk-flush-pending plan out walk src)
     (setf (walk-line-start walk) 0
           (walk-field-start walk) 0)
     0)
    (t
     (let* ((keep-from (%walk-keep-from plan out walk src len))
            (kept (the fixnum (- len keep-from)))
            (from-sap (sb-sys:sap+ src keep-from)))
       (declare (type fixnum keep-from kept))
       (when (and (plusp kept) (not (sb-sys:sap= dst from-sap)))
         (%memmove dst from-sap kept))
       (setf (walk-line-start walk) 0
             (walk-field-start walk) 0)
       kept))))

(defun %compact-long-ws-walk (plan walk src start tail-end len dst)
  "Compact whitespace WALK after scanning SRC[0..TAIL-END) (with LEN >= TAIL-END),
retaining [KEEP-FROM..LEN) in DST and shifting active offsets."
  (declare (type cut-plan plan)
           (type walk walk)
           (type sb-sys:system-area-pointer src dst)
           (type fixnum start tail-end len))
  (let* ((trimmed-p (eq (cut-plan-whitespace plan) :trimmed))
         (keep-from (min start tail-end (%walk-ws-keep-from plan walk tail-end)))
         (kept (the fixnum (- len keep-from)))
         (from-sap (sb-sys:sap+ src keep-from)))
    (declare (type fixnum keep-from kept))
    (when (and (plusp kept) (not (sb-sys:sap= dst from-sap)))
      (%memmove dst from-sap kept))
    (%shift-ws-walk-offsets walk trimmed-p keep-from)
    (values kept (the fixnum (- tail-end keep-from)))))

(declaim (inline %scan-long-part %end-long-line %finish-long-line-eof))

(defun %scan-long-part (plan out walk src resume fill dst)
  "Scan SRC[RESUME..FILL) of an unfinished long line and keep what is still
needed at the start of DST. Returns the number of bytes kept, and the offset in
DST where scanning goes on after the next read."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer src dst)
           (type buffer-index resume fill))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((cut-plan-chars-p plan)
     (let* ((safe-end (max resume (%chars-holdback-end src resume fill)))
            (pos (walk-chars-chunk plan out walk src resume safe-end))
            (consumed (walk-chars-tail plan out walk src pos safe-end fill))
            (kept (the fixnum (- fill consumed)))
            (from (sb-sys:sap+ src consumed)))
       (declare (type buffer-index safe-end pos consumed)
                (type fixnum kept))
       (when (and (plusp kept) (not (sb-sys:sap= dst from)))
         (%memmove dst from kept))
       (values kept 0)))
    ((cut-plan-whitespace plan)
     (let* ((tail-end (max resume (%ws-holdback-end plan src resume fill)))
            (pos (walk-ws-chunk plan out walk src resume tail-end)))
       (declare (type buffer-index tail-end pos))
       (walk-ws-tail plan out walk src pos tail-end fill)
       (%compact-long-ws-walk plan walk src tail-end tail-end fill dst)))
    (t
     (let ((pos (walk-chunk plan out walk src resume fill)))
       (walk-tail plan out walk src pos fill))
     (let ((kept (%compact-long-walk plan out walk src fill dst)))
       (values kept kept)))))

(defun %end-long-line (plan out walk sap resume end)
  "Cut SAP[RESUME..END), the last part of a long line, which ends at its line
delimiter."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index resume end))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((cut-plan-chars-p plan)
     (let ((pos (walk-chars-chunk plan out walk sap resume end)))
       (walk-chars-tail plan out walk sap pos end end)))
    ((cut-plan-whitespace plan)
     (let ((pos (walk-ws-chunk plan out walk sap resume end)))
       (walk-ws-tail plan out walk sap pos end end)))
    (t
     (let ((pos (walk-chunk plan out walk sap resume end)))
       (walk-tail plan out walk sap pos end)))))

(defun %finish-long-line-eof (plan out walk sap resume kept)
  "Cut what is left of a long line that the input ends without a delimiter."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type fixnum resume kept))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((cut-plan-chars-p plan)
     (when (< resume kept)
       (walk-chars-tail plan out walk sap resume kept kept))
     (walk-chars-finish-eof plan out walk sap kept))
    ((cut-plan-whitespace plan)
     (when (< resume kept)
       (walk-ws-tail plan out walk sap resume kept kept))
     (walk-ws-finish-eof plan out walk sap kept))
    (t
     (walk-finish-eof plan out walk sap kept))))

(declaim (inline %start-long-line %grow-long-buffer %long-line-step))

(defun %start-long-line (plan out walk line len dst)
  "Cut the first LEN bytes of a long line, at LINE, and keep what is still
needed at DST.  Return the number of bytes kept and where to go on scanning."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer line dst)
           (type buffer-index len))
  ;; The pointer is boxed when it is passed to a function that is not inline.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%reset-walk walk 0 (if (eq (cut-plan-whitespace plan) :trimmed) 0 1))
  (%scan-long-part plan out walk line 0 len dst))

(defun %grow-long-buffer (sap cap kept owned-p)
  "Move the KEPT bytes at SAP to a buffer larger than CAP.  Return the buffer,
its size, and whether the caller has to free it.  OWNED-P says whether SAP is
such a buffer."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum cap kept))
  (multiple-value-bind (new-sap new-cap grew-p)
      (%realloc-pages sap cap 0 kept :owned-p owned-p)
    (declare (type fixnum new-cap))
    (values new-sap new-cap (or owned-p grew-p))))

(defun %long-line-step (plan out walk sap resume fill)
  "Cut SAP[RESUME..FILL) of a long line.  Return true if the line ends there,
and otherwise NIL, the number of bytes kept, and where to go on scanning."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer sap)
           (type buffer-index resume fill))
  ;; The pointer is boxed when it is passed to a function that is not inline.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((nl (find-byte sap resume fill (cut-plan-line-delim plan))))
    (declare (type fixnum nl))
    (cond
      ((>= nl 0)
       (%end-long-line plan out walk sap resume (1+ nl))
       (values t 0 0))
      (t
       (multiple-value-bind (kept next)
           (%scan-long-part plan out walk sap resume fill sap)
         (values nil kept next))))))

(defun %stream-long-scanned-line (job plan out walk in long-start have file-pos)
  "Stream one trailing line (starting at IN[LONG-START..HAVE), continuing from
FILE-POS) in scanned-fields, whitespace, or UTF-8 -c mode. Returns T if JOB
aborted."
  (declare (type pjob job)
           (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer in)
           (type fixnum long-start have file-pos))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sap in)
        (cap (pjob-in-cap job))
        (owned-p nil)
        (kept 0)
        (resume 0))
    (declare (type fixnum cap kept resume))
    (multiple-value-setq (kept resume)
      (%start-long-line plan out walk (sb-sys:sap+ in long-start)
                        (the buffer-index (- have long-start)) sap))
    (unwind-protect
         (loop with file-end of-type fixnum = (pjob-end job)
               with ended = nil
               while (and (< file-pos file-end)
                          (null (outbuf-error out))
                          (not (pjob-aborted job)))
               do (when (= kept cap)
                    (multiple-value-setq (sap cap owned-p)
                      (%grow-long-buffer sap cap kept owned-p)))
                  (multiple-value-bind (got err)
                      (full-pread (pjob-fd job) (sb-sys:sap+ sap kept)
                                  (min (- cap kept) (- file-end file-pos))
                                  file-pos)
                    (declare (type fixnum got))
                    (when err
                      (pjob-fail job :read err)
                      (return-from %stream-long-scanned-line t))
                    (when (zerop got)
                      (loop-finish))
                    (incf file-pos got)
                    (multiple-value-setq (ended kept resume)
                      (%long-line-step plan out walk sap resume
                                       (the buffer-index (+ kept got))))
                    (when ended
                      (return-from %stream-long-scanned-line nil)))
               finally (when (and (null (outbuf-error out))
                                  (not (pjob-aborted job)))
                         (%finish-long-line-eof plan out walk sap resume kept))
                       (return (pjob-aborted job)))
      (when owned-p
        (%free sap)))))

(defun %stream-long-plain-line (job plan out in long-start have file-pos)
  "Buffer and cut one trailing line (starting at IN[LONG-START..HAVE),
continuing from FILE-POS) for plain or bytes plans. Returns T if JOB aborted."
  (declare (type pjob job)
           (type cut-plan plan)
           (type outbuf out)
           (type sb-sys:system-area-pointer in)
           (type fixnum long-start have file-pos))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((line-delim (cut-plan-line-delim plan))
         (file-end (pjob-end job))
         (fill (- have long-start))
         (cap (max (* 2 fill) (* 256 1024)))
         (buf (alloc-pages cap)))
    (declare (type fixnum file-end fill cap))
    (unwind-protect
         (progn
           (%memcpy buf (sb-sys:sap+ in long-start) fill)
           (loop while (and (< file-pos file-end)
                            (null (outbuf-error out))
                            (not (pjob-aborted job)))
                 do (when (= fill cap)
                      (multiple-value-bind (new-buf new-cap)
                          (%realloc-pages buf cap 0 fill)
                        (declare (type fixnum new-cap))
                        (setf buf new-buf
                              cap new-cap)))
                    (let ((want (min (- cap fill) (- file-end file-pos))))
                      (declare (type fixnum want))
                      (multiple-value-bind (got err)
                          (full-pread (pjob-fd job) (sb-sys:sap+ buf fill)
                                       want file-pos)
                        (declare (type fixnum got))
                        (when err
                          (pjob-fail job :read err)
                          (return-from %stream-long-plain-line t))
                        (when (zerop got)
                          (return))
                        (incf file-pos got)
                        (let ((nl (find-byte buf fill (+ fill got) line-delim)))
                          (declare (type fixnum nl))
                          (when (>= nl 0)
                            (%put-line plan out buf 0 nl)
                            (return-from %stream-long-plain-line nil))
                          (incf fill got)))))
           (when (and (null (outbuf-error out)) (not (pjob-aborted job)))
             (%put-line plan out buf 0 fill))
           (pjob-aborted job))
      (%free buf))))

(defun %cut-long-trailing-line (job plan out walk in off rel-start in-chunk have)
  "Cut complete lines in IN[REL-START..IN-CHUNK), then stream the single
trailing line that extends past IN[0..HAVE). Returns T if JOB aborted."
  (declare (type pjob job)
           (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer in)
           (type fixnum off rel-start in-chunk have))
  ;; The pointer is boxed when it is passed to a function that is not inline.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((line-delim (cut-plan-line-delim plan))
         (last-nl (find-last-byte in rel-start in-chunk line-delim))
         (long-start rel-start))
    (declare (type fixnum last-nl long-start))
    (when (>= last-nl 0)
      (let ((prefix-end (1+ last-nl)))
        (declare (type fixnum prefix-end))
        (%cut-region plan out walk (sb-sys:sap+ in rel-start)
                     (the buffer-index (- prefix-end rel-start)))
        (when (or (outbuf-error out) (pjob-aborted job))
          (return-from %cut-long-trailing-line t))
        (setf long-start prefix-end)))
    (if (and (cut-plan-scanner plan)
             (or (cut-plan-fields-p plan) (cut-plan-chars-p plan)))
        (%stream-long-scanned-line job plan out walk in long-start have
                                  (the fixnum (+ off have)))
        (%stream-long-plain-line job plan out in long-start have
                                 (the fixnum (+ off have))))))

;;; Chunk execution & turn-ordered flushing

(declaim (inline %first-owned-line %cut-owned-lines))

(defun %first-owned-line (job in k in-chunk)
  "Return the offset in IN of the first line that chunk K owns, or NIL if it
owns none.  IN-CHUNK is the number of bytes of the chunk in IN."
  (declare (type pjob job)
           (type sb-sys:system-area-pointer in)
           (type fixnum k in-chunk))
  (let ((line-delim (cut-plan-line-delim (pjob-plan job))))
    (cond
      ((zerop in-chunk) nil)
      ((or (zerop k) (= (sb-sys:sap-ref-8 in -1) line-delim)) 0)
      (t
       (let ((nl (find-byte in 0 in-chunk line-delim)))
         (declare (type fixnum nl))
         (unless (or (< nl 0) (= (1+ nl) in-chunk))
           (1+ nl)))))))

(defun %cut-owned-lines (job out walk in off rel-start in-chunk have eof-p)
  "Cut the lines of the chunk in IN that start at REL-START or later, the last
one up to its end even past IN-CHUNK.  EOF-P is true when IN holds the end of
the region.  Return true if JOB aborted."
  (declare (type pjob job)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer in)
           (type fixnum off rel-start in-chunk have))
  ;; The pointer is boxed when it is passed to a function that is not inline.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((plan (pjob-plan job))
         (line-delim (cut-plan-line-delim plan))
         (end (cond
                ((or (= (sb-sys:sap-ref-8 in (1- in-chunk)) line-delim)
                     (= (+ off in-chunk) (pjob-end job)))
                 in-chunk)
                (t
                 (let ((tail-nl (find-byte in in-chunk have line-delim)))
                   (declare (type fixnum tail-nl))
                   (cond ((>= tail-nl 0) (1+ tail-nl))
                         (eof-p have)))))))
    (if end
        (progn
          (%cut-region plan out walk (sb-sys:sap+ in rel-start)
                       (the buffer-index (- (the fixnum end) rel-start)))
          nil)
        (%cut-long-trailing-line job plan out walk in off rel-start in-chunk
                                 have))))

(defun %pjob-cut-chunk (job out walk in k)
  "Cut chunk K from JOB into OUT, reusing WALK. Direct overflow writes go
through OUT's WRITE-FN (which acquires TURN and writes straight from SRC with
no heap spill). Returns T on abort."
  (declare (type pjob job)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer in)
           (type fixnum k))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((file-start (pjob-start job))
         (file-end (pjob-end job))
         (chunk (pjob-chunk job))
         (off (+ file-start (* k chunk)))
         (nominal (min chunk (- file-end off)))
         (nback (if (> k 0) 1 0))
         (tail-want (min +parallel-tail-size+ (- file-end (+ off nominal))))
         (want (+ nback nominal tail-want)))
    (declare (type fixnum file-start file-end chunk off nominal nback
                   tail-want want))
    (multiple-value-bind (got err)
        (full-pread (pjob-fd job) (sb-sys:sap+ in (- nback)) want (- off nback))
      (declare (type fixnum got))
      (when err
        (pjob-fail job :read err)
        (return-from %pjob-cut-chunk t))
      (let* ((have (max 0 (- got nback)))
             (in-chunk (min nominal have))
             (eof-p (or (= (+ off have) file-end) (< got want)))
             (rel-start (%first-owned-line job in k in-chunk)))
        (declare (type fixnum have in-chunk))
        (when rel-start
          (or (%cut-owned-lines job out walk in off rel-start in-chunk have
                                eof-p)
              (not (null (outbuf-error out)))
              (pjob-aborted job)))))))

(defstruct (pturn (:copier nil))
  "The chunk a worker is cutting, and whether it holds the turn to write."
  (k 0 :type fixnum)
  (held nil :type boolean))

(declaim (inline %pjob-acquire-turn))

(defun %pjob-acquire-turn (job turn)
  "Return true once TURN holds the turn to write, or NIL if JOB is aborted."
  (declare (type pjob job)
           (type pturn turn))
  (or (pturn-held turn)
      (when (%pjob-wait-turn job (pturn-k turn))
        (setf (pturn-held turn) t))))

(defun %pjob-write (job turn src n)
  "Write N bytes at SRC when it is TURN's turn.  Return a write errno, NIL on
success, or 0 if JOB is aborted."
  (declare (type pjob job)
           (type pturn turn)
           (type sb-sys:system-area-pointer src)
           (type fixnum n))
  ;; The pointer is boxed when this is called through the write function.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((pjob-aborted job) 0)
    ((not (%pjob-acquire-turn job turn)) 0)
    (t
     (let ((werr (full-write (pjob-out-fd job) src n)))
       (when werr
         (pjob-fail job :write werr))
       werr))))

(defun %pjob-run-chunk (job turn out walk buf-sap k)
  "Cut chunk K and write its output in turn.  Return true if the worker must
stop."
  (declare (type pjob job)
           (type pturn turn)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer buf-sap)
           (type fixnum k))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (setf (pturn-k turn) k
        (pturn-held turn) nil
        (outbuf-fill out) 0
        (outbuf-error out) nil)
  (when (%pjob-cut-chunk job out walk buf-sap k)
    (return-from %pjob-run-chunk t))
  (when (plusp (outbuf-fill out))
    (unless (%pjob-acquire-turn job turn)
      (return-from %pjob-run-chunk t))
    (let ((werr (full-write (pjob-out-fd job) (outbuf-sap out)
                            (outbuf-fill out))))
      (setf (outbuf-fill out) 0)
      (when werr
        (pjob-fail job :write werr)
        (return-from %pjob-run-chunk t))))
  (not (%pjob-advance-turn job k (pturn-held turn))))

(defun %pjob-worker (job buf-sap)
  "Cut chunks of JOB until none is left, with BUF-SAP as this worker's input
and output buffer."
  (declare (type pjob job)
           (type sb-sys:system-area-pointer buf-sap))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((out (%make-borrowed-outbuf (pjob-out-fd job)
                                     (sb-sys:sap+ buf-sap (pjob-in-cap job))
                                     (pjob-out-cap job)))
         (walk (make-walk))
         (turn (make-pturn))
         (done nil))
    (setf (outbuf-write-fn out)
          (lambda (src n) (%pjob-write job turn src n)))
    (unwind-protect
         (handler-case
             (loop for k of-type fixnum
                     = (sb-ext:atomic-incf (pjob-next-chunk job))
                   until (or (>= k (pjob-nchunks job))
                             (pjob-aborted job)
                             (%pjob-run-chunk job turn out walk buf-sap k))
                   finally (setf done t))
           ((or error storage-condition) (e)
             (declare (ignore e))
             (pjob-fail job :read sb-posix:eio)
             (setf done t)))
      (unless done
        (pjob-fail job :read sb-posix:eio))
      (setf (outbuf-write-fn out) nil)
      (free-outbuf out))))

;;; Public entry point & thread-count heuristic

(defun %estimated-mb/s (plan)
  "Approximate single-thread throughput (MB/s) for PLAN shape."
  (declare (type cut-plan plan))
  (cond
    ((cut-plan-whitespace plan)
     (if (cut-plan-scanner plan) 3500 1500))
    ((cut-plan-chars-p plan) 3000)
    ((not (cut-plan-fields-p plan)) 10000)
    ((let ((r (cut-plan-ranges plan)))
       (and (= (length r) 2)
            (or (= (aref r 1) 1)
                (and (cut-plan-merge plan)
                     (= (aref r 1) +open-end+)))))
     6500)
    (t 2500)))

(defun %env-threads ()
  "Parse CUT_THREADS if set to a positive integer, else NIL."
  (let ((v (sb-ext:posix-getenv "CUT_THREADS")))
    (when (and v (plusp (length v)))
      (let ((n (ignore-errors (parse-integer v))))
        (when (and (typep n 'fixnum) (plusp n))
          n)))))

(defun %parallel-threads (plan size requested)
  "How many threads to use for a regular file of SIZE bytes."
  (declare (type cut-plan plan)
           (type fixnum size)
           (type (or null fixnum) requested))
  (let* ((explicit (or requested (%env-threads)))
         (cap (or explicit (min 8 (the fixnum (conslib.pool:ncpus)))))
         ;; A run that takes less than 1 ms is not worth threads.
         (small (* 1000 (the fixnum (%estimated-mb/s plan)))))
    (declare (type fixnum cap small))
    (cond
      ((or (<= cap 1) (<= size 0)) 1)
      (explicit (max 1 (min cap (max 1 (floor size +parallel-chunk-size+)))))
      ((< size small) 1)
      (t (max 1 (min cap (floor size (* 2 +parallel-chunk-size+))))))))

(defun cut-fd-parallel (plan fd out-fd start end threads
                        &key (chunk +parallel-chunk-size+))
  "Cut bytes [START, END) of regular file FD to OUT-FD across up to THREADS
pool workers. Returns NIL, or (VALUES :READ/:WRITE ERRNO)."
  (declare (type cut-plan plan)
           (type fixnum fd out-fd start end threads chunk))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (>= start end)
    (return-from cut-fd-parallel nil))
  (let* ((nchunks (ceiling (- end start) chunk))
         (nthreads (max 1 (min threads nchunks)))
         (in-cap (logand (+ chunk +parallel-tail-size+ 63) (lognot 63)))
         (out-cap in-cap)
         (job (make-pjob :plan plan
                         :fd fd
                         :out-fd out-fd
                         :start start
                         :end end
                         :chunk chunk
                         :in-cap in-cap
                         :out-cap out-cap
                         :nchunks nchunks)))
    (multiple-value-bind (actual worker-err)
        (conslib.pool:run-parallel
         nthreads
         (lambda (tid actual-n buf-sap)
           (declare (type fixnum tid actual-n)
                    (type sb-sys:system-area-pointer buf-sap)
                    (ignore tid actual-n))
           (%pjob-worker job buf-sap))
         :buffer-size (+ in-cap out-cap)
         :pad-before 64
         :pad-after 64)
      (declare (ignore actual))
      (when (and worker-err (null (pjob-failure job)))
        (pjob-fail job :read sb-posix:eio)))
    (when (pjob-failure job)
      (values (car (pjob-failure job)) (cdr (pjob-failure job))))))

;;; scheduler.cl ends here

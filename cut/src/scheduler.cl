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
;;;     (spilling locally up to +WORKER-SPILL-LIMIT+ if output overflows) and
;;;     writes to OUT-FD in chunk order under TURN.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +parallel-chunk-size+ (* 512 1024)
  "Nominal input bytes per parallel chunk.")

(defconstant +parallel-tail-size+ 4096
  "Extra bytes read past each chunk to finish a trailing line in one pread.")

(defconstant +posix-fadv-sequential+ 2)

(declaim (inline %pread %posix-fadvise))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("pread" %pread) sb-alien:long
    (fd sb-alien:int)
    (buf sb-sys:system-area-pointer)
    (count sb-alien:unsigned-long)
    (offset sb-alien:long))
  (sb-alien:define-alien-routine ("posix_fadvise" %posix-fadvise) sb-alien:int
    (fd sb-alien:int)
    (offset sb-alien:long)
    (len sb-alien:long)
    (advice sb-alien:int)))

(defun %full-pread (fd sap n offset)
  "Read up to N bytes at OFFSET from FD into SAP, looping over short reads.
Returns (VALUES COUNT ERRNO-OR-NIL)."
  (declare (type fixnum fd n offset)
           (type sb-sys:system-area-pointer sap))
  (let ((done 0))
    (declare (type fixnum done))
    (loop while (< done n)
          do (let ((r (the fixnum (%pread fd (sb-sys:sap+ sap done)
                                          (- n done) (+ offset done)))))
               (cond ((> r 0) (incf done r))
                     ((= r 0) (return))
                     (t (let ((e (errno)))
                          (unless (= e sb-posix:eintr)
                            (return-from %full-pread (values done e))))))))
    (values done nil)))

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

(declaim (inline %reset-walk))
(defun %reset-walk (walk)
  "Reset WALK to the start of a new line at offset 0."
  (declare (type walk walk))
  (setf (walk-line-start walk) 0
        (walk-field-start walk) 0
        (walk-index walk) 1
        (walk-range walk) 0
        (walk-printed walk) nil
        (walk-delimited walk) nil
        (walk-done walk) nil
        (walk-open walk) nil
        (walk-pending-start walk) 0
        (walk-pending-end walk) 0
        (walk-pending-index walk) 0)
  walk)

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
     (loop with line-delim = (cut-plan-line-delim plan)
           with start of-type fixnum = 0
           for nl of-type fixnum = (find-byte sap start len line-delim)
           while (and (>= nl 0) (null (outbuf-error out)))
           do (%put-line plan out sap start nl)
              (setf start (1+ nl))
           finally (when (and (< start len) (null (outbuf-error out)))
                     (%put-line plan out sap start len))))
    ((cut-plan-fields-p plan)
     (%reset-walk walk)
     (let ((pos (walk-chunk plan out walk sap 0 len)))
       (declare (type buffer-index pos))
       (walk-tail plan out walk sap pos len)
       (walk-finish-eof plan out walk sap len)))
    (t
     (multiple-value-bind (start scanned)
         (walk-bytes-chunk plan out sap 0 0 len)
       (declare (type buffer-index start scanned))
       (loop with line-delim = (cut-plan-line-delim plan)
             with from of-type fixnum = (max start scanned)
             for nl of-type fixnum = (find-byte sap from len line-delim)
             while (and (>= nl 0) (null (outbuf-error out)))
             do (%put-line plan out sap start nl)
                (setf start (1+ nl)
                      from start)
             finally (when (and (< start len) (null (outbuf-error out)))
                       (%put-line plan out sap start len)))))))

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
     (when (walk-delimited walk)
       (walk-flush-pending plan out walk src))
     (let* ((keep-from (if (walk-delimited walk)
                           (walk-field-start walk)
                           (walk-line-start walk)))
            (kept (the fixnum (- len keep-from)))
            (from-sap (sb-sys:sap+ src keep-from)))
       (declare (type fixnum keep-from kept))
       (when (and (plusp kept) (not (sb-sys:sap= dst from-sap)))
         (%memmove dst from-sap kept))
       (setf (walk-line-start walk) 0
             (walk-field-start walk) 0)
       kept))))

(defun %stream-long-scanned-line (job plan out walk in long-start have file-pos)
  "Stream one trailing line (starting at IN[LONG-START..HAVE), continuing from
FILE-POS) in scanned-fields mode. Returns T if JOB aborted."
  (declare (type pjob job)
           (type cut-plan plan)
           (type outbuf out)
           (type walk walk)
           (type sb-sys:system-area-pointer in)
           (type fixnum long-start have file-pos))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%reset-walk walk)
  (let* ((line-delim (cut-plan-line-delim plan))
         (file-end (pjob-end job))
         (sap in)
         (cap (pjob-in-cap job))
         (owned-p nil)
         (region (sb-sys:sap+ in long-start))
         (len (the buffer-index (- have long-start)))
         (pos (walk-chunk plan out walk region 0 len)))
    (declare (type fixnum file-end cap)
             (type buffer-index len pos))
    (walk-tail plan out walk region pos len)
    (let ((kept (%compact-long-walk plan out walk region len sap)))
      (declare (type fixnum kept))
      (unwind-protect
           (loop while (and (< file-pos file-end)
                            (null (outbuf-error out))
                            (not (pjob-aborted job)))
                 do (when (= kept cap)
                      (let* ((new-cap (* 2 cap))
                             (new-sap (alloc-pages new-cap)))
                        (declare (type fixnum new-cap))
                        (%memmove new-sap sap kept)
                        (when owned-p (%free sap))
                        (setf sap new-sap
                              cap new-cap
                              owned-p t)))
                    (let ((want (min (- cap kept) (- file-end file-pos))))
                      (declare (type fixnum want))
                      (multiple-value-bind (got err)
                          (%full-pread (pjob-fd job) (sb-sys:sap+ sap kept)
                                       want file-pos)
                        (declare (type fixnum got))
                        (when err
                          (pjob-fail job :read err)
                          (return-from %stream-long-scanned-line t))
                        (when (zerop got)
                          (setf file-pos file-end)
                          (return))
                        (incf file-pos got)
                        (let* ((fill (the buffer-index (+ kept got)))
                               (nl (find-byte sap kept fill line-delim)))
                          (declare (type buffer-index fill)
                                   (type fixnum nl))
                          (cond
                            ((>= nl 0)
                             (let* ((end (the buffer-index (1+ nl)))
                                    (p (walk-chunk plan out walk sap kept end)))
                               (walk-tail plan out walk sap p end))
                             (return-from %stream-long-scanned-line nil))
                            (t
                             (let ((p (walk-chunk plan out walk sap kept fill)))
                               (walk-tail plan out walk sap p fill))
                             (setf kept (%compact-long-walk plan out walk
                                                            sap fill sap)))))))
                 finally (when (and (null (outbuf-error out))
                                    (not (pjob-aborted job)))
                           (walk-finish-eof plan out walk sap kept))
                         (return (pjob-aborted job)))
        (when owned-p
          (%free sap))))))

(defun %stream-long-plain-line (job plan out in long-start have file-pos)
  "Buffer and cut one trailing line (starting at IN[LONG-START..HAVE),
continuing from FILE-POS) for plain/bytes/whitespace plans. Returns T if JOB
aborted."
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
                      (let* ((new-cap (* 2 cap))
                             (new-buf (alloc-pages new-cap)))
                        (declare (type fixnum new-cap))
                        (%memcpy new-buf buf fill)
                        (%free buf)
                        (setf buf new-buf
                              cap new-cap)))
                    (let ((want (min (- cap fill) (- file-end file-pos))))
                      (declare (type fixnum want))
                      (multiple-value-bind (got err)
                          (%full-pread (pjob-fd job) (sb-sys:sap+ buf fill)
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
    (if (and (cut-plan-scanner plan) (cut-plan-fields-p plan))
        (%stream-long-scanned-line job plan out walk in long-start have
                                  (the fixnum (+ off have)))
        (%stream-long-plain-line job plan out in long-start have
                                 (the fixnum (+ off have))))))

;;; Chunk execution & turn-ordered flushing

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
  (let* ((plan (pjob-plan job))
         (line-delim (cut-plan-line-delim plan))
         (file-start (pjob-start job))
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
        (%full-pread (pjob-fd job) (sb-sys:sap+ in (- nback)) want (- off nback))
      (declare (type fixnum got))
      (when err
        (pjob-fail job :read err)
        (return-from %pjob-cut-chunk t))
      (let* ((have (max 0 (- got nback)))
             (in-chunk (min nominal have))
             (eof-in-buf (or (= (+ off have) file-end) (< got want))))
        (declare (type fixnum have in-chunk))
        (when (zerop in-chunk)
          (return-from %pjob-cut-chunk nil))
        ;; Determine start of first owned line in IN[0..IN-CHUNK).
        (let ((rel-start 0))
          (declare (type fixnum rel-start))
          (when (and (> k 0) (/= (sb-sys:sap-ref-8 in -1) line-delim))
            (let ((nl (find-byte in 0 in-chunk line-delim)))
              (declare (type fixnum nl))
              (when (or (< nl 0) (= (1+ nl) in-chunk))
                (return-from %pjob-cut-chunk nil))
              (setf rel-start (1+ nl))))
          ;; Cut owned lines.
          (let ((aborted nil))
            (cond
              ((or (= (sb-sys:sap-ref-8 in (1- in-chunk)) line-delim)
                   (= (+ off in-chunk) file-end))
               (%cut-region plan out walk (sb-sys:sap+ in rel-start)
                            (the buffer-index (- in-chunk rel-start))))
              (t
               (let ((tail-nl (find-byte in in-chunk have line-delim)))
                 (declare (type fixnum tail-nl))
                 (cond
                   ((>= tail-nl 0)
                    (%cut-region plan out walk (sb-sys:sap+ in rel-start)
                                 (the buffer-index (- (1+ tail-nl) rel-start))))
                   (eof-in-buf
                    (%cut-region plan out walk (sb-sys:sap+ in rel-start)
                                 (the buffer-index (- have rel-start))))
                   (t
                    (setf aborted
                          (%cut-long-trailing-line job plan out walk in off
                                                   rel-start in-chunk have)))))))
            (or aborted (not (null (outbuf-error out))) (pjob-aborted job))))))))

(defun %pjob-worker (job buf-sap)
  (declare (type pjob job)
           (type sb-sys:system-area-pointer buf-sap))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((out-fd (pjob-out-fd job))
         (out-sap (sb-sys:sap+ buf-sap (pjob-in-cap job)))
         (out (%make-borrowed-outbuf out-fd out-sap (pjob-out-cap job)))
         (walk (make-walk))
         (cur-k 0)
         (have-turn nil)
         (done nil))
    (declare (type fixnum out-fd cur-k))
    (labels ((acquire-turn ()
               (or have-turn
                   (when (%pjob-wait-turn job cur-k)
                     (setf have-turn t))))
             (write-slice (src n)
               (declare (type sb-sys:system-area-pointer src)
                        (type fixnum n))
               (cond
                 ((pjob-aborted job) 0)
                 ((not (acquire-turn)) 0)
                 (t
                  (let ((werr (full-write out-fd src n)))
                    (when werr
                      (pjob-fail job :write werr))
                    werr)))))
      (setf (outbuf-write-fn out) #'write-slice)
      (unwind-protect
           (handler-case
               (progn
                 (loop
                   (let ((k (sb-ext:atomic-incf (pjob-next-chunk job))))
                     (when (or (>= k (pjob-nchunks job)) (pjob-aborted job))
                       (return))
                     (setf cur-k k
                           have-turn nil
                           (outbuf-fill out) 0
                           (outbuf-error out) nil)
                     (when (%pjob-cut-chunk job out walk buf-sap k)
                       (return))
                     (when (plusp (outbuf-fill out))
                       (unless (acquire-turn)
                         (return))
                       (let ((werr (full-write out-fd (outbuf-sap out)
                                               (outbuf-fill out))))
                         (setf (outbuf-fill out) 0)
                         (when werr
                           (pjob-fail job :write werr)
                           (return))))
                     (unless (%pjob-advance-turn job k have-turn)
                       (return))))
                 (setf done t))
             ((or error storage-condition) (e)
               (declare (ignore e))
               (pjob-fail job :read sb-posix:eio)
               (setf done t)))
        (unless done
          (pjob-fail job :read sb-posix:eio))
        (setf (outbuf-write-fn out) nil)
        (free-outbuf out)))))

;;; Public entry point & thread-count heuristic

(defun %estimated-mb/s (plan)
  "Approximate single-thread throughput (MB/s) for PLAN shape."
  (declare (type cut-plan plan))
  (cond
    ((cut-plan-whitespace plan) 1500)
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

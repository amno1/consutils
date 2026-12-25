;;; api.cl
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

;;; Cutting the lines of an input read from a descriptor.

;;; Code:

(in-package :cut.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Inputs

(defconstant +input-size+ (* 256 1024)
  "How many bytes the first buffer for an input holds.")

(defstruct (reader (:copier nil)
                   (:constructor make-reader (fd)))
  "An input descriptor FD with the buffer it is read into. SAP points at the
buffer, which holds SIZE bytes. The first FILL bytes are data that was read, and
those from START on are not cut yet. PROBE is the offset up to which we know
there is no line delimiter after START (plain mode). WALK holds the field
scanner state across reads in scanned mode."
  (fd 0 :type fixnum)
  (size +input-size+ :type fixnum)
  (sap (alloc-pages +input-size+) :type sb-sys:system-area-pointer)
  (fill 0 :type fixnum)
  (start 0 :type fixnum)
  (probe 0 :type fixnum)
  (walk (make-walk) :type walk))

(defun %cut-plain-lines (plan out reader)
  "Cut every complete line in READER one line at a time, and move START past
them."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  (loop with sap = (reader-sap reader)
        with fill of-type fixnum = (reader-fill reader)
        with line-delim = (cut-plan-line-delim plan)
        with start of-type fixnum = (reader-start reader)
        with from of-type fixnum = (max start (reader-probe reader))
        for nl of-type fixnum = (find-byte sap from fill line-delim)
        while (and (>= nl 0) (null (outbuf-error out)))
        do (%put-line plan out sap start nl)
           (setf start (1+ nl)
                 from start)
        finally (setf (reader-start reader) start
                      (reader-probe reader) (if (< nl 0) fill start))))

(defun %cut-scanned-lines (plan out reader)
  "Walk all full 64-byte blocks in READER using the fused SIMD/SWAR loop and
advance START to the start of the remaining tail."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  (setf (reader-start reader)
        (if (cut-plan-whitespace plan)
            (walk-ws-chunk plan out (reader-walk reader) (reader-sap reader)
                           (reader-start reader) (reader-fill reader))
            (walk-chunk plan out (reader-walk reader) (reader-sap reader)
                        (reader-start reader) (reader-fill reader)))))

(defun %cut-scanned-bytes (plan out reader)
  "Cut complete lines in bytes mode using SIMD newline masks, then finish the
< 64-byte tail with %CUT-PLAIN-LINES."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  (let ((sap (reader-sap reader))
        (fill (reader-fill reader)))
    (declare (type buffer-index fill))
    (multiple-value-bind (start scanned)
        (walk-bytes-chunk plan out sap
                          (reader-start reader) (reader-probe reader) fill)
      (declare (type buffer-index start scanned))
      (setf (reader-start reader) start
            (reader-probe reader) (max start scanned))
      (unless (outbuf-error out)
        (%cut-plain-lines plan out reader)))))

(defun %cut-scanned-chars (plan out reader)
  "Walk all full 64-byte blocks before any trailing incomplete UTF-8 lead in
READER and advance START to the remaining tail."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  (let* ((sap (reader-sap reader))
         (start (reader-start reader))
         (safe-end (max start
                        (%chars-holdback-end sap start (reader-fill reader)))))
    (declare (type buffer-index start safe-end))
    (setf (reader-start reader)
          (walk-chars-chunk plan out (reader-walk reader) sap start
                            safe-end))))

(defun %cut-complete-lines (plan out reader)
  "Cut every complete line in READER and move START past them."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  (cond
    ((not (cut-plan-scanner plan)) (%cut-plain-lines plan out reader))
    ((cut-plan-fields-p plan)      (%cut-scanned-lines plan out reader))
    ((cut-plan-chars-p plan)       (%cut-scanned-chars plan out reader))
    (t                             (%cut-scanned-bytes plan out reader))))

(defun %make-room-plain (reader)
  "Make room in READER for a read in plain mode."
  (declare (type reader reader))
  (let ((kept (- (reader-fill reader) (reader-start reader))))
    (declare (type fixnum kept))
    (multiple-value-bind (sap size)
        (%realloc-pages (reader-sap reader) (reader-size reader)
                        (reader-start reader) kept)
      (setf (reader-sap reader) sap
            (reader-size reader) size
            (reader-fill reader) kept
            (reader-start reader) 0
            (reader-probe reader) kept))))

(declaim (inline %move-reader-tail %make-room-chars %make-room-ws
                 %make-room-bytes))

(defun %move-reader-tail (reader from new-start)
  "Move what READER holds from offset FROM on to the front of its buffer, which
grows if that leaves no room. NEW-START is where cutting continues."
  (declare (type reader reader)
           (type fixnum from new-start))
  (let ((kept (- (reader-fill reader) from)))
    (declare (type fixnum kept))
    (multiple-value-bind (sap size)
        (%realloc-pages (reader-sap reader) (reader-size reader) from kept)
      (setf (reader-sap reader) sap
            (reader-size reader) size
            (reader-fill reader) kept
            (reader-start reader) new-start))))

(defun %make-room-chars (plan out reader)
  "Make room in READER in UTF-8 -c mode."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  ;; The pointer is boxed when it is passed to a function that is not inline.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((sap (reader-sap reader))
         (fill (reader-fill reader))
         (walk (reader-walk reader))
         (start (reader-start reader))
         (safe-end (max start (%chars-holdback-end sap start fill)))
         (consumed (walk-chars-tail plan out walk sap start safe-end fill)))
    (declare (type fixnum fill start safe-end consumed))
    (setf (walk-line-start walk) 0
          (walk-field-start walk) 0)
    (%move-reader-tail reader consumed 0)))

(defun %make-room-ws (plan out reader)
  "Make room in READER in whitespace mode."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  ;; The pointer is boxed when it is passed to a function that is not inline.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((sap (reader-sap reader))
         (fill (reader-fill reader))
         (walk (reader-walk reader))
         (start (reader-start reader))
         (tail-end (max start (%ws-holdback-end plan sap start fill))))
    (declare (type fixnum fill start tail-end))
    (walk-ws-tail plan out walk sap start tail-end fill)
    (let ((keep-from (min tail-end (%walk-ws-keep-from plan walk tail-end))))
      (declare (type fixnum keep-from))
      (%shift-ws-walk-offsets walk (eq (cut-plan-whitespace plan) :trimmed)
                              keep-from)
      (%move-reader-tail reader keep-from (- tail-end keep-from)))))

(defun %make-room-bytes (plan out reader)
  "Make room in READER when cutting bytes or delimited fields."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  (let ((sap (reader-sap reader))
        (fill (reader-fill reader))
        (walk (reader-walk reader)))
    (declare (type fixnum fill))
    (walk-tail plan out walk sap (reader-start reader) fill)
    (setf (reader-start reader) fill)
    (cond
      ((walk-open walk)
       (%flush-open-prefix plan out walk sap fill)
       (setf (walk-line-start walk) 0
             (walk-field-start walk) 0
             (walk-pending-start walk) 0
             (walk-pending-end walk) 0
             (reader-fill reader) 0
             (reader-start reader) 0))
      ((walk-done walk)
       (walk-flush-pending plan out walk sap)
       (setf (walk-line-start walk) 0
             (walk-field-start walk) 0
             (reader-fill reader) 0
             (reader-start reader) 0))
      (t
       (let ((keep-from (%walk-keep-from plan out walk sap fill)))
         (declare (type fixnum keep-from))
         (setf (walk-line-start walk) 0
               (walk-field-start walk) 0)
         (%move-reader-tail reader keep-from (- fill keep-from)))))))

(defun %make-room-scanned (plan out reader)
  "Flush the tail in READER and make room for the next read without growing
the buffer while skipping (DONE) or streaming (OPEN) long lines."
  (declare (type cut-plan plan)
           (type outbuf out)
           (type reader reader))
  (cond
    ((cut-plan-chars-p plan)     (%make-room-chars plan out reader))
    ((cut-plan-whitespace plan)  (%make-room-ws plan out reader))
    (t                           (%make-room-bytes plan out reader))))

(defun %read-more (reader)
  "Read more into READER. Returns the number of bytes read, 0 at the end of the
input, or minus the errno if the read failed."
  (declare (type reader reader))
  (loop
    for n of-type fixnum
      = (%read (reader-fd reader)
               (sb-sys:sap+ (reader-sap reader) (reader-fill reader))
               (- (reader-size reader) (reader-fill reader)))
    do
    (cond ((>= n 0)
           (incf (reader-fill reader) n)
           (return n))
          ((/= (errno) sb-posix:eintr)
           (return (- (errno)))))))

(defun %lseek (fd offset whence)
  "lseek(2), or NIL if FD is not seekable."
  (declare (type fixnum fd offset whence)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case (sb-posix:lseek fd offset whence)
    (sb-posix:syscall-error () nil)))

(defun %same-regular-file-p (in-st out-st)
  "True if IN-ST and OUT-ST refer to the same regular file."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (and in-st out-st
       (sb-posix:s-isreg (file-status-mode in-st))
       (sb-posix:s-isreg (file-status-mode out-st))
       (= (file-status-dev in-st) (file-status-dev out-st))
       (= (file-status-ino in-st) (file-status-ino out-st))))

(defun %cut-fd-sequential (plan fd out)
  "Sequential read/cut loop over FD into OUT."
  (declare (type cut-plan plan)
           (type fixnum fd)
           (type outbuf out))
  (let* ((reader (make-reader fd))
         (ws-p (not (null (cut-plan-whitespace plan))))
         (scanned-chars-p (and (cut-plan-scanner plan)
                               (cut-plan-chars-p plan)))
         (scanned-fields-p (and (cut-plan-scanner plan)
                                (cut-plan-fields-p plan)))
         (scanned-walk-p (or scanned-fields-p scanned-chars-p)))
    (when scanned-walk-p
      (%reset-walk (reader-walk reader) 0
                   (if (eq (cut-plan-whitespace plan) :trimmed) 0 1)))
    (unwind-protect
         (loop
           until (outbuf-error out)
           for n of-type fixnum = (%read-more reader) do
           (cond
             ((< n 0) (return (- n)))
             ((= n 0)
              (if scanned-walk-p
                  (let ((walk (reader-walk reader))
                        (sap (reader-sap reader))
                        (fill (reader-fill reader)))
                    (cond
                      (scanned-chars-p
                       (walk-chars-tail plan out walk sap (reader-start reader)
                                        fill fill)
                       (walk-chars-finish-eof plan out walk sap fill))
                      (ws-p
                       (walk-ws-tail plan out walk sap (reader-start reader)
                                     fill fill)
                       (walk-ws-finish-eof plan out walk sap fill))
                      (t
                       (walk-tail plan out walk sap (reader-start reader) fill)
                       (walk-finish-eof plan out walk sap fill))))
                  (when (< (reader-start reader) (reader-fill reader))
                    (%put-line plan out (reader-sap reader)
                               (reader-start reader) (reader-fill reader))))
              (return nil))
             (t (%cut-complete-lines plan out reader)
                (when (and (null (outbuf-error out))
                           (= (reader-fill reader) (reader-size reader)))
                  (if scanned-walk-p
                      (%make-room-scanned plan out reader)
                      (%make-room-plain reader))))))
      (%free (reader-sap reader)))))

(defun cut-fd (plan fd out &key threads)
  "Cut the lines of descriptor FD to OUT as PLAN says. Uses conslib.pool
workers on large regular files when beneficial (or when THREADS / CUT_THREADS
requests > 1). Returns NIL on success or write failure, or a read errno."
  (declare (type cut-plan plan)
           (type fixnum fd)
           (type outbuf out)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (outbuf-error out)
    (return-from cut-fd nil))
  (let ((in-st (fd-status fd)))
    (when (and in-st (sb-posix:s-isreg (file-status-mode in-st)))
      (%posix-fadvise fd 0 0 +posix-fadv-sequential+)
      (let* ((pos (%lseek fd 0 sb-posix:seek-cur))
             (size (file-status-size in-st))
             (remaining (and pos (- size pos))))
        (when (and remaining (> remaining 0)
                   (null (outbuf-write-fn out))
                   (not (%same-regular-file-p in-st
                                              (fd-status (outbuf-fd out)))))
          (let ((nthreads (%parallel-threads plan remaining threads)))
            (when (> nthreads 1)
              (when (outbuf-flush out)
                (return-from cut-fd nil))
              (multiple-value-bind (kind err)
                  (cut-fd-parallel plan fd (outbuf-fd out) pos size nthreads)
                (cond
                  ((eq kind :write)
                   (setf (outbuf-error out) err)
                   (return-from cut-fd nil))
                  ((eq kind :read)
                   (return-from cut-fd err))
                  (t
                   (%lseek fd size sb-posix:seek-set)
                   (let ((cur-st (fd-status fd)))
                     (when (and cur-st (<= (file-status-size cur-st) size))
                       (return-from cut-fd nil))))))))))))
  (%cut-fd-sequential plan fd out))

(defun cut-octets (plan octets)
  "Cut the lines of octet vector OCTETS in memory according to PLAN, returning
a fresh (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)). Uses no temporary files or FDs."
  (declare (type cut-plan plan)
           (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((len (length octets))
        (chunks '())
        (total 0))
    (declare (type fixnum len total))
    (when (zerop len)
      (return-from cut-octets
        (make-array 0 :element-type '(unsigned-byte 8))))
    (with-outbuf (out -1)
      (setf (outbuf-write-fn out)
            (lambda (sap n)
              (declare (type sb-sys:system-area-pointer sap)
                       (type fixnum n))
              (when (plusp n)
                (let ((copy (make-array n :element-type '(unsigned-byte 8))))
                  (sb-kernel:copy-ub8-from-system-area sap 0 copy 0 n)
                  (push copy chunks)
                  (incf total n)))
              nil))
      (sb-sys:with-pinned-objects (octets)
        (%cut-region plan out (make-walk) (sb-sys:vector-sap octets) len))
      (outbuf-flush out))
    (cond
      ((null chunks)
       (make-array 0 :element-type '(unsigned-byte 8)))
      ((null (rest chunks))
       (first chunks))
      (t
       (let ((result (make-array total :element-type '(unsigned-byte 8)))
             (offset total))
         (declare (type fixnum offset))
         (dolist (chunk chunks result)
           (declare (type (simple-array (unsigned-byte 8) (*)) chunk))
           (let ((n (length chunk)))
             (decf offset n)
             (replace result chunk :start1 offset))))))))

;;; api.cl ends here

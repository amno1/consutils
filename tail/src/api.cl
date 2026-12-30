;;; api.cl -- print the last part of a descriptor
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

;;; tail prints the last N lines or bytes of an input, or all of it from line
;;; or byte N on.  TAIL-FD does that for one descriptor and DUMP copies what is
;;; added to it afterwards.  Both return :READ or :WRITE and the errno when a
;;; call fails.

;;; Code:

(in-package #:tail.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +buffer-size+ (* 64 1024))

;; A count this large stands for every count that GNU tail cannot hold either.
(defconstant +largest-count+ most-positive-fixnum)

;;; Reading and writing

(defun %copy (in out limit)
  "Copy at most LIMIT bytes from IN to OUT."
  (declare (type fixnum in out limit))
  (if (zerop limit)
      nil
      (multiple-value-bind (kind errno) (copy-descriptor in out limit)
        ;; An empty non-blocking pipe is no error.
        (if (and (eq kind :read) (eql errno sb-posix:eagain))
            nil
            (values kind errno)))))

(defun %dump-loop (in out limit sap before)
  "Do the work of DUMP, reading into SAP."
  (declare (type fixnum in out)
           (type index limit)
           (type sb-sys:system-area-pointer sap)
           (type (or null function) before))
  (loop with total of-type index = 0
        while (< total limit)
        for n of-type fixnum = (%read in sap (min +buffer-size+
                                                  (- limit total)))
        do (cond ((> n 0)
                  (when (and before (zerop total))
                    (funcall before))
                  (let ((failed (full-write out sap n)))
                    (when failed
                      (return (values total :write failed))))
                  (setf total (the index (+ total n))))
                 ((= n 0) (return (values total nil nil)))
                 ((= (errno) sb-posix:eintr))
                 ((= (errno) sb-posix:eagain)
                  (return (values total nil nil)))
                 (t (return (values total :read (errno)))))
        finally (return (values total nil nil))))

(defun dump (in out limit &optional before)
  "Copy what can be read from IN to OUT, at most LIMIT bytes.
BEFORE, if given, is called before the first byte is written.
Returns the number of bytes copied, then NIL, or :READ or :WRITE with
the errno."
  (declare (type fixnum in out)
           (type index limit)
           (type (or null function) before))
  ;; The buffer address and the errno are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sap (alloc-pages +buffer-size+)))
    (unwind-protect (%dump-loop in out limit sap before)
      (%free sap))))


;;; The last part of an input that cannot be read backwards

(defun %hold-last (in out count delim)
  "Copy the last COUNT lines or bytes of IN to OUT, holding them in memory."
  (declare (type fixnum in out)
           (type index count))
  (multiple-value-bind (written kind errno)
      (holdback-copy in out count delim t)
    (declare (ignore written))
    (values kind errno)))


;;; The last lines or bytes

(defun %last-lines-of-file (in out count delim start end)
  "Copy the last COUNT lines between START and END of the file IN to OUT."
  (declare (type fixnum in out)
           (type index count start end)
           (type (unsigned-byte 8) delim))
  (multiple-value-bind (cut errno)
      (last-lines-offset in start end count delim)
    (if errno
        (values :read errno)
        (progn
          (seek in (the index cut) sb-posix:seek-set)
          (%copy in out (- end (the index cut)))))))

(defun %last-lines (in out info count delim)
  "Copy the last COUNT lines of IN to OUT.  INFO is the status of IN."
  (declare (type fixnum in out)
           (type file-status info)
           (type index count)
           (type (unsigned-byte 8) delim))
  (let* ((start (and (not *presume-input-pipe*)
                     (mode-type-p (file-status-mode info) +s-ifreg+)
                     (seek in 0 sb-posix:seek-cur)))
         (end (and start (seek in 0 sb-posix:seek-end))))
    (cond ((null end) (%hold-last in out count delim))
          ;; Some files, as in /sys, hold less than their size says.
          ((and (< start end) (> end +page-size+))
           (%last-lines-of-file in out count delim start end))
          (t
           (seek in start sb-posix:seek-set)
           (if (< start end)
               (%hold-last in out count delim)
               (values nil nil))))))

(defun %end-of-bytes (in info count position)
  "Return the position of IN, now at POSITION, and where its bytes end.
The end is NIL if it cannot be told.  INFO is the status of IN and COUNT is
the number of bytes that are wanted."
  (declare (type fixnum in)
           (type file-status info)
           (type index count position))
  ;; The sum of an offset and a count may be a bignum.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((mode (file-status-mode info)))
    (cond ((mode-type-p mode +s-ifreg+)
           ;; A file as in /proc does not tell its size.
           (values position
                   (and (> (file-status-size info) (file-status-blksize info))
                        (file-status-size info))))
          ((or (mode-type-p mode +s-ifchr+) (mode-type-p mode +s-ifblk+))
           (let ((there (seek in (- count) sb-posix:seek-end)))
             (if there
                 (values there (+ there count))
                 (let ((end (seek in 0 sb-posix:seek-end)))
                   (values (or end position) end)))))
          (t (values position nil)))))

(defun %last-bytes (in out info count)
  "Copy the last COUNT bytes of IN to OUT.  INFO is the status of IN."
  (declare (type fixnum in out)
           (type file-status info)
           (type index count))
  ;; The sum of an offset and a count may be a bignum.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((initial (and (not *presume-input-pipe*)
                      (seek in 0 sb-posix:seek-cur))))
    (if (null initial)
        (%hold-last in out count nil)
        (multiple-value-bind (position end)
            (%end-of-bytes in info count initial)
          (let ((wanted (if (and end
                                 (< initial end)
                                 (< count (- end initial)))
                            (- end count)
                            initial)))
            (unless (eql wanted position)
              (seek in wanted sb-posix:seek-set))
            (if end
                (%copy in out count)
                (%hold-last in out count nil)))))))


;;; From line or byte N on

(defun %input-left (in info out)
  "Return how many bytes of IN may be copied to OUT.
A file being copied to itself is only read up to the size it had."
  (declare (type fixnum in out)
           (type file-status info))
  (let ((target (and (mode-type-p (file-status-mode info) +s-ifreg+)
                     (fd-status out))))
    (if (and target
             (= (file-status-dev target) (file-status-dev info))
             (= (file-status-ino target) (file-status-ino info)))
        (let ((position (seek in 0 sb-posix:seek-cur)))
          (if position
              (max 0 (- (the index (file-status-size info)) position))
              +largest-count+))
        +largest-count+)))

(defun %skip-loop (in out count delim sap)
  "Do the work of %SKIP, reading into SAP."
  (declare (type fixnum in out)
           (type index count)
           (type (or null (unsigned-byte 8)) delim)
           (type sb-sys:system-area-pointer sap))
  ;; The pointer given to FULL-WRITE is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with left of-type index = count
        while (plusp left)
        for n of-type fixnum = (%read in sap +buffer-size+)
        do (cond ((> n 0)
                  (multiple-value-bind (end missing)
                      (if delim
                          (simd-find-nth-u8-sap-forward sap 0 n delim left)
                          (values (min n left) (max 0 (- left n))))
                    (declare (type index end missing))
                    (setf left missing)
                    (when (and (zerop missing) (< end n))
                      (let ((failed (full-write out (sb-sys:sap+ sap end)
                                                (- n end))))
                        (when failed
                          (return (values :write failed)))))))
                 ((= n 0) (return (values :end nil)))
                 ((/= (errno) sb-posix:eintr)
                  (return (values :read (errno)))))
        finally (return (values nil nil))))

(defun %skip (in out count delim)
  "Read past the first COUNT lines or bytes of IN.
What is read beyond them is written to OUT.  Returns NIL, or :END if IN ended
first, or :READ or :WRITE and the errno."
  (declare (type fixnum in out)
           (type index count))
  ;; The buffer address and the errno are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sap (alloc-pages +buffer-size+)))
    (unwind-protect (%skip-loop in out count delim sap)
      (%free sap))))

(defun %skip-then-copy (in out info count delim)
  "Skip the first COUNT lines or bytes of IN and copy the rest to OUT."
  (declare (type fixnum in out)
           (type file-status info)
           (type index count))
  (multiple-value-bind (kind errno) (%skip in out count delim)
    (case kind
      (:end (values nil nil))
      ((nil) (%copy in out (%input-left in info out)))
      (t (values kind errno)))))

(defun %from-start (in out info count delim)
  "Copy IN to OUT from after its first COUNT lines or bytes."
  (declare (type fixnum in out)
           (type file-status info)
           (type index count))
  (cond ((and delim (= count +largest-count+)
              (seek in 0 sb-posix:seek-end))
         (values nil nil))
        ((and (not delim) (not *presume-input-pipe*)
              (seek in count sb-posix:seek-cur))
         (%copy in out (%input-left in info out)))
        (t (%skip-then-copy in out info count delim))))

(defun tail-fd (in out info count delim from-start)
  "Write the last part of the descriptor IN to the descriptor OUT.

INFO       is the status of IN.
COUNT      is a number of lines or bytes.
DELIM      is the byte that ends a line, or NIL to count bytes.
FROM-START means to skip the first COUNT and write the rest.

Returns NIL, or :READ or :WRITE and the errno of the call that failed."
  (declare (type fixnum in out)
           (type file-status info)
           (type index count)
           (type (or null (unsigned-byte 8)) delim))
  (cond (from-start (%from-start in out info count delim))
        (delim (%last-lines in out info count delim))
        (t (%last-bytes in out info count))))

;;; api.cl ends here

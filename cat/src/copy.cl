;;; copy.cl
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

;;; The plain path: no options, so the bytes only have to get from one
;;; descriptor to the other.  Four mechanisms:
;;;
;;;   1. copy_file_range(2) when both ends are regular files: the kernel
;;;      copies (or on some file systems just links) the data and it is
;;;      never visible to the process.
;;;
;;;   2. splice(2) through a pipe of our own when copy_file_range failed
;;;      between two regular files (e.g. EXDEV across file systems) or
;;;      from a regular file into a pipe, as GNU cat does; directly when
;;;      the input is a pipe.
;;;
;;;   3. sendfile(2) when the input is a regular file and the output is
;;;      neither a regular file nor a pipe (/dev/null, a socket), with
;;;      our own pipe after it.
;;;
;;;   4. read(2)/write(2) through a buffer.
;;;
;;; Each faster path hands over to the next one when it fails, whatever
;;; the reason: copy_file_range, sendfile and splice update the
;;; descriptors' offsets just as read and write do, so the read/write
;;; loop can simply continue where they stopped, and it reports the real
;;; error (and tells a read error from a write error) if there is one.

;;; Code:

(in-package :cat.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +copy-buffer-size+ (* 256 1024))
(defconstant +transfer-size+ (ash 1 30)
  "Bytes per direct splice call; the kernel caps each call to what the
   pipe and input can accept.")
(defconstant +pipe-size+ (* 1024 1024)
  "Target pipe capacity (matches Linux's default pipe-max-size).")
(defconstant +default-pipe-size+ 65536
  "Conservative fallback chunk size when F_GETPIPE_SZ is unavailable.")
(defconstant +f-getpipe-sz+ 1032)
(defconstant +copy-range-max+ (ash 1 30)
  "Bytes per copy_file_range/sendfile call; a large one lets the file
   system do the work in one piece (cat.c passes nearly SSIZE_MAX).")
(defconstant +splice-min-size+ 32768
  "cat.c: below this size splice has no advantage (and a pipe costs).")

(declaim (inline %sendfile))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("sendfile" %sendfile) sb-alien:long
    (out-fd sb-alien:int)
    (in-fd sb-alien:int)
    (offset sb-sys:system-area-pointer)
    (count sb-alien:unsigned-long)))

(defun %pipe-size (fd)
  "Current capacity of pipe FD in bytes, or NIL if unavailable."
  (declare (type fixnum fd))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  #+linux
  (handler-case
      (let ((n (sb-posix:fcntl fd +f-getpipe-sz+)))
        (and (> n 0) n))
    (sb-posix:syscall-error () nil))
  #-linux
  nil)

(defun %grow-pipe (fd target)
  "Try to enlarge pipe FD up to TARGET bytes without shrinking it.
   Returns the resulting capacity (or +DEFAULT-PIPE-SIZE+ if unknown)."
  (declare (type fixnum fd target))
  (let ((cur (%pipe-size fd)))
    (when (null cur)
      (set-pipe-size fd target)
      (return-from %grow-pipe +default-pipe-size+))
    (loop for want of-type fixnum = target then (ash want -1)
          while (> want cur)
          do (set-pipe-size fd want)
             (let ((now (%pipe-size fd)))
               (when (and now (> now cur))
                 (return now)))
          finally (return cur))))

(defun copy-read-write (in out buf size)
  "Plain read/write loop.  Returns NIL at end of input, or the values
   :READ / :WRITE and the errno of the failing call."
  (declare (type fixnum in out size)
           (type sb-sys:system-area-pointer buf)
           (optimize (speed 3) (safety 1)))
  (loop for n of-type fixnum = (%read in buf size) do
    (cond ((> n 0)
           (let ((e (full-write out buf n)))
             (when e (return (values :write e)))))
          ((= n 0) (return nil))
          (t (let ((e (errno)))
               (unless (= e sb-posix:eintr)
                 (return (values :read e))))))))

(defun copy-with-copy-file-range (in out)
  "Returns :DONE when the whole input was copied, :FALLBACK otherwise."
  (declare (type fixnum in out))
  (let ((null (null-sap)))
    (loop with progress = nil
          for r of-type fixnum =
          (%copy-file-range in null out null +copy-range-max+ 0) do
            (cond ((> r 0) (setf progress t))
                  ;; An empty answer on the first call may just be a file that
                  ;; does not know its own size (procfs); let read(2) decide.
                  ((= r 0) (return (if progress :done :fallback)))
                  ((= (errno) sb-posix:eintr))
                  (t (return :fallback))))))

(defun copy-with-sendfile (in out)
  "Copy regular input IN to OUT with sendfile(2).  Returns :DONE when
   the whole input was copied, :FALLBACK otherwise."
  (declare (type fixnum in out))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((null (null-sap)))
    (loop with progress = nil
          for r of-type fixnum =
          (%sendfile out in null +copy-range-max+) do
            (cond ((> r 0) (setf progress t))
                  ((= r 0) (return (if progress :done :fallback)))
                  ((= (errno) sb-posix:eintr))
                  (t (return :fallback))))))

(defun splice-direct (in out)
  "Splice IN to OUT, one of which is a pipe.  Returns :DONE or :FALLBACK."
  (declare (type fixnum in out))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((null (null-sap)))
    (loop with progress = nil
          for r of-type fixnum =
          (%splice in null out null +transfer-size+ 0) do
            (cond ((> r 0) (setf progress t))
                  ((= r 0) (return (if progress :done :fallback)))
                  ((= (errno) sb-posix:eintr))
                  (t (return :fallback))))))

(defun drain-pipe (rd out n)
  "Copy N bytes from the pipe RD to OUT with read/write.  Returns NIL, or
   the errno of a failed write."
  (declare (type fixnum rd out n))
  ;; Descriptors, buffers and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buf (make-buffer +copy-buffer-size+)))
    (unwind-protect
         (loop while (> n 0)
               do (let ((got (%read rd buf (min n +copy-buffer-size+))))
                    (declare (type fixnum got))
                    (cond ((> got 0)
                           (let ((e (full-write out buf got)))
                             (when e (return e)))
                           (decf n got))
                          ((and (< got 0) (= (errno) sb-posix:eintr)))
                          (t (return nil)))))
      (free-buffer buf))))

(defun empty-pipe (rd out n)
  "Move the N bytes in the pipe RD to OUT with splice, or with read/write
   once splice fails.  Returns :OK, :FALLBACK (splice failed, the bytes
   went across anyway), or the values :ERROR, :WRITE and an errno."
  (declare (type fixnum rd out n))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((null (null-sap)))
    (loop while (> n 0)
          do (let ((m (%splice rd null out null n 0)))
               (declare (type fixnum m))
               (cond ((> m 0) (decf n m))
                     ((and (< m 0) (= (errno) sb-posix:eintr)))
                     (t (let ((e (drain-pipe rd out n)))
                          (return (if e
                                      (values :error :write e)
                                      :fallback))))))
          finally (return :ok))))

;;; The pipe of our own is kept from one input to the next, as cat.c does.

(defstruct (spare-pipe (:copier nil))
  (rd -1 :type fixnum)
  (wr -1 :type fixnum)
  (chunk 0 :type fixnum))

(defvar *spare-pipe* nil
  "The pipe the inputs of one run share, or NIL outside a run.")

(defun %open-spare-pipe (p)
  "Open and enlarge the pipe P unless it is open; false if there is none."
  (declare (type spare-pipe p))
  ;; The descriptors come back boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (>= (spare-pipe-rd p) 0)
      (handler-case
          (multiple-value-bind (rd wr) (sb-posix:pipe)
            (setf (spare-pipe-rd p) rd
                  (spare-pipe-wr p) wr
                  (spare-pipe-chunk p) (%grow-pipe wr +pipe-size+))
            t)
        (sb-posix:syscall-error () nil))))

(defun %close-spare-pipe (p)
  "Close the pipe P if it is open."
  (declare (type spare-pipe p))
  (when (>= (spare-pipe-rd p) 0)
    (sb-posix:close (spare-pipe-rd p))
    (sb-posix:close (spare-pipe-wr p))
    (setf (spare-pipe-rd p) -1
          (spare-pipe-wr p) -1)))

(defmacro with-spare-pipe (&body body)
  "Run BODY with one pipe for all its splicing, closed afterwards."
  `(let ((*spare-pipe* (make-spare-pipe)))
     (unwind-protect (progn ,@body)
       (%close-spare-pipe *spare-pipe*))))

(defun %splice-rounds (in p out)
  "Move IN to OUT through the open pipe P, for SPLICE-THROUGH-PIPE."
  (declare (type fixnum in out)
           (type spare-pipe p))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((null (null-sap))
        (rd (spare-pipe-rd p))
        (wr (spare-pipe-wr p))
        (chunk (spare-pipe-chunk p)))
    (loop with progress = nil
          for r of-type fixnum = (%splice in null wr null chunk 0)
          do (cond ((> r 0)
                    (setf progress t)
                    (multiple-value-bind (state kind errno)
                        (empty-pipe rd out r)
                      (unless (eq state :ok)
                        (return (values state kind errno)))))
                   ((= r 0) (return (if progress :done :fallback)))
                   ((= (errno) sb-posix:eintr))
                   (t (return :fallback))))))

(defun splice-through-pipe (in out)
  "Splice IN to OUT through a pipe of our own.
   Returns :DONE, :FALLBACK, or the values :ERROR, :WRITE and an errno."
  (declare (type fixnum in out))
  ;; Descriptors and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((p (or *spare-pipe* (make-spare-pipe)))
        (clean nil))
    (unwind-protect
         (if (%open-spare-pipe p)
             (multiple-value-bind (state kind errno) (%splice-rounds in p out)
               (setf clean (eq state :done))
               (values state kind errno))
             :fallback)
      ;; After anything but success, bytes may be left in the pipe.
      (unless (and clean (eq p *spare-pipe*))
        (%close-spare-pipe p)))))

(defun copy-with-splice (in out via-pipe)
  "Move the input to OUT with splice(2).  With VIA-PIPE the data goes
   through a temporary pipe; without it one end must be a pipe.  Returns :DONE,
   :FALLBACK, or the values :ERROR, :WRITE and an errno (for a failure
   that happened while draining the temporary pipe)."
  (if via-pipe
      (splice-through-pipe in out)
      (splice-direct in out)))

(defun copy-plain (in out in-mode out-mode buf size &optional (in-size nil))
  "Copy everything from descriptor IN to OUT using the best mechanism
   available.  IN-MODE and OUT-MODE are the st_mode values.  Returns NIL
   on success or :READ / :WRITE and an errno."
  (declare (type fixnum in out size))
  ;; Descriptors, buffers and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((in-reg (sb-posix:s-isreg in-mode))
        (out-reg (sb-posix:s-isreg out-mode))
        (in-fifo (sb-posix:s-isfifo in-mode))
        (out-fifo (sb-posix:s-isfifo out-mode))
        ;; A pipe of our own costs more than it saves on a small input.
        (big (or (null in-size) (> in-size +splice-min-size+))))
    (macrolet ((try-splice (via-pipe)
                 `(multiple-value-bind (state kind errno)
                      (copy-with-splice in out ,via-pipe)
                    (case state
                      (:done (return-from copy-plain nil))
                      (:error (return-from copy-plain
                                (values kind errno)))))))
      (when (and in-reg out-reg)
        (when (eq (copy-with-copy-file-range in out) :done)
          (return-from copy-plain nil))
        (when big
          (try-splice t))
        (return-from copy-plain (copy-read-write in out buf size)))
      (when (or in-fifo out-fifo)
        (try-splice (and in-reg out-fifo big)))
      (when (and in-reg (not out-fifo) big)
        (when (eq (copy-with-sendfile in out) :done)
          (return-from copy-plain nil))
        (try-splice t))
      (copy-read-write in out buf size))))

;;; copy.cl ends here

;;; common.cl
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

;;; System calls, aligned buffers, file-name quoting and diagnostics.
;;; Nothing here knows about the tee algorithm.

;;; Code:

(in-package :tee.api)

(declaim (optimize (speed 3) (safety 1)))

(defvar *invocation-name* "tee"
  "argv[0] as typed, which getopt-style diagnostics and the usage line use.")

(declaim (inline %tee))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("tee" %tee) sb-alien:long
    (fd-in sb-alien:int)
    (fd-out sb-alien:int)
    (len sb-alien:unsigned-long)
    (flags sb-alien:unsigned-int)))

(declaim (inline %poll))
(sb-alien:define-alien-routine ("poll" %poll) sb-alien:int
  (fds sb-sys:system-area-pointer)
  (nfds sb-alien:unsigned-long)
  (timeout sb-alien:int))

(defun make-buffer (size)
  (alloc-pages size))

(defun free-buffer (sap)
  (%free sap))

(defun isapipe (fd)
  ;; Buffers and poll structures are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((st (handler-case (sb-posix:fstat fd) (error () nil))))
    (and st (sb-posix:s-isfifo (sb-posix:stat-mode st)))))


;;; poll(2): iopoll.c

(defconstant +pollin+ 1)
(defconstant +pollerr+ 8)
(defconstant +pollhup+ #x10)
(defconstant +pollnval+ #x20)
(defconstant +pollrdband+ #x80)
(defconstant +pollout+ 4)

(defun %poll-two (fdin fdout events-in events-out block)
  "poll(2) on two descriptors (-1 for none).  Returns the revents of
   each as two values, or NIL on timeout (non-blocking), or :error."
  ;; Buffers and poll structures are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fds (make-buffer 64)))
    (unwind-protect
         (loop
           (setf (sb-sys:sap-ref-32 fds 0) (ldb (byte 32 0) fdin)
                 (sb-sys:sap-ref-16 fds 4) events-in
                 (sb-sys:sap-ref-16 fds 6) 0
                 (sb-sys:sap-ref-32 fds 8) (ldb (byte 32 0) fdout)
                 (sb-sys:sap-ref-16 fds 12) events-out
                 (sb-sys:sap-ref-16 fds 14) 0)
           (let ((r (%poll fds 2 (if block -1 0))))
             (cond ((> r 0)
                    (return
                      (values (sb-sys:sap-ref-16 fds 6)
                              (sb-sys:sap-ref-16 fds 14))))
                   ((and (= r 0) (not block))
                    (return nil))
                   ((and (< r 0) (/= (errno) sb-posix:eintr))
                    (return :error)))))
      (free-buffer fds))))

(defun iopoll (fdin fdout)
  "Wait for FDIN to become readable or FDOUT to become a broken pipe.
   Returns :READY, :BROKEN-OUTPUT or :ERROR."
  ;; Buffers and poll structures are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (rin rout)
      (%poll-two fdin fdout (logior +pollin+ +pollrdband+) +pollrdband+ t)
    (cond ((eq rin :error)
           :error)
          ((and rin (/= rin 0))
           :ready)
          ((and rout (logtest rout (logior +pollerr+ +pollhup+ +pollnval+)))
           :broken-output)
          (t
           :ready))))

(defun iopoll-input-ok (fd)
  "False for a regular file or block device, which are always ready."
  ;; Buffers and poll structures are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((st (handler-case (sb-posix:fstat fd) (error () nil))))
    (not (and st (or (sb-posix:s-isreg (sb-posix:stat-mode st))
                     (sb-posix:s-isblk (sb-posix:stat-mode st)))))))

(defun wait-writable (fd)
  "After EAGAIN: wait until FD can be written.  True if it can."
  ;; Buffers and poll structures are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((r (%poll-two -1 fd 0 +pollout+ t)))
    (and r (not (eq r :error)))))

(defun write-wait (fd sap n)
  "write_wait of iopoll.c: write all N bytes, waiting out EAGAIN on a
   non-blocking descriptor.  Returns NIL or an errno."
  ;; Buffers and poll structures are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop
    with done = 0
    while (< done n)
    do (let ((w (%write fd (sb-sys:sap+ sap done) (- n done))))
         (cond ((> w 0) (incf done (the fixnum w)))
               ((= w 0) (return-from write-wait sb-posix:enospc))
               (t (let ((e (errno)))
                    (if (= e sb-posix:eintr)
                        (and (= e sb-posix:eagain)
                             (wait-writable fd))
                        (return-from write-wait e)))))))
  nil)

;;; common.cl ends here

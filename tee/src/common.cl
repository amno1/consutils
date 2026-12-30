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

(defun isapipe (fd)
  ;; Buffers and poll structures are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mode-type-p (fd-mode fd) +s-ififo+))

;;; poll(2): iopoll.c

(defun iopoll (fdin fdout)
  "Wait for FDIN to become readable or FDOUT to become a broken pipe.
   Returns :READY, :BROKEN-OUTPUT or :ERROR."
  ;; Buffers and poll structures are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (rin rout)
      (poll-two fdin fdout (logior +pollin+ +pollrdband+) +pollrdband+ -1)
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
  (let ((mode (fd-mode fd)))
    (not (or (mode-type-p mode +s-ifreg+)
             (mode-type-p mode +s-ifblk+)))))

(defun wait-writable (fd)
  "After EAGAIN: wait until FD can be written.  True if it can."
  ;; Buffers and poll structures are raw pointers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((r (poll-two -1 fd 0 +pollout+ -1)))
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
                    (cond ((= e sb-posix:eintr))
                          ((/= e sb-posix:eagain) (return-from write-wait e))
                          ;; A failed wait must not be retried for ever.
                          ((not (wait-writable fd))
                           (return-from write-wait (errno)))))))))
  nil)

;;; common.cl ends here

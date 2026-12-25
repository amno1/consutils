;;; dirs.cl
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

;;; The directories being walked, opened one name at a time so that paths of
;;; any length work, and with only the innermost ones kept open.

;;; Code:

(in-package :du.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +open-directories+ 32)

(defconstant +o-cloexec+ #o2000000)

(defconstant +f-dupfd-cloexec+ 1030)

;; The layout of struct dirent in 64-bit Linux glibc is d_ino(8) + d_off(8) +
;; d_reclen(2) + d_type(1).
(defconstant +dirent-name-offset+ 19)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (dirlink (:copier nil))
    (fd -1 :type (signed-byte 32))        ; -1 while closed
    (name "" :type string)                ; as opened in the parent
    (parent nil :type (or null dirlink))
    (follow-p nil :type boolean)
    (dev 0 :type u64)
    (ino 0 :type u64)))

(defun %open-directory (dirfd name follow-p)
  "Return a descriptor of the directory NAME in DIRFD, or -1 with the errno
left set.  FOLLOW-P allows NAME to be a symbolic link."
  (declare (type (signed-byte 32) dirfd)
           (type string name))
  ;; The name is encoded by the foreign call.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%openat dirfd name
           (logior sb-posix:o-rdonly sb-posix:o-directory
                   sb-posix:o-nonblock sb-posix:o-noctty +o-cloexec+
                   (if follow-p 0 sb-posix:o-nofollow))))

(defun %close-directory (link)
  "Close the descriptor of LINK, if it is open."
  (declare (type dirlink link))
  (when (>= (dirlink-fd link) 0)
    (%close (dirlink-fd link))
    (setf (dirlink-fd link) -1)))

(defun %close-far-ancestor (link)
  "Close the ancestor of LINK that is too far up to be kept open."
  (declare (type dirlink link))
  (let ((far link))
    (declare (type (or null dirlink) far))
    (loop repeat +open-directories+
          while far
          do (setf far (dirlink-parent far)))
    (when far
      (%close-directory far))))

(defun %same-directory-p (fd link)
  "Return true if the descriptor FD is of the directory that LINK was."
  (declare (type (signed-byte 32) fd)
           (type dirlink link))
  ;; Device and inode numbers are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((status (%status-at fd "." t)))
    (and status
         (= (stat-info-dev status) (dirlink-dev link))
         (= (stat-info-ino status) (dirlink-ino link)))))

(defun %open-from-top (link)
  "Open LINK by way of every directory above it; return the descriptor or -1."
  (declare (type dirlink link))
  ;; The chain is of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((chain (loop for l = link then (dirlink-parent l)
                     while l
                     collect l))
        (fd +at-fdcwd+))
    (declare (type (signed-byte 32) fd))
    (dolist (l (nreverse chain) fd)
      (let ((next (%open-directory fd (dirlink-name l) (dirlink-follow-p l))))
        (when (>= fd 0)
          (%close fd))
        (setf fd next)
        (when (< fd 0)
          (return -1))))))

(defun %reopen-parent (link)
  "Open again the parent of LINK if it was closed; return false if it cannot
be found."
  (declare (type dirlink link))
  (let ((parent (dirlink-parent link)))
    (or (null parent)
        (>= (dirlink-fd parent) 0)
        ;; After following a link, \"..\" does not lead back to where we
        ;; came from.
        (let ((fd (%open-directory (dirlink-fd link) ".." nil)))
          (unless (and (>= fd 0) (%same-directory-p fd parent))
            (when (>= fd 0)
              (%close fd))
            (setf fd (%open-from-top parent)))
          (cond ((< fd 0) nil)
                ((%same-directory-p fd parent)
                 (setf (dirlink-fd parent) fd)
                 t)
                (t (%close fd)
                   nil))))))

(defun %entry-names (dir)
  "Return (VALUES NAMES ERRNO) for open directory stream DIR, skipping . and .."
  (declare (type sb-sys:system-area-pointer dir))
  ;; Pointers, names, and errnos are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((names nil)
        (byte-names-p (eq (name-external-format) :latin-1)))
    (loop
      (clear-errno)
      (let ((entry (%readdir dir)))
        (when (zerop (sb-sys:sap-int entry))
          (let ((err (errno)))
            (return (values (nreverse names) (and (plusp err) err)))))
        (let* ((ptr (sb-sys:sap+ entry +dirent-name-offset+))
               (name (if byte-names-p
                         (sap-byte-string ptr)
                         (handler-case
                             (sb-alien:cast
                              (sb-alien:sap-alien ptr (* sb-alien:char))
                              (sb-alien:c-string :external-format :utf-8))
                           (error ()
                             (sap-byte-string ptr))))))
          (unless (or (string= name ".") (string= name ".."))
            (push name names)))))))

(defun %directory-entries (link)
  "Return the names in the directory LINK and NIL, or partial names/NIL and
errno."
  (declare (type dirlink link))
  ;; Descriptors, pointers and errnos are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; A stream closes its descriptor, so it gets one of its own.  Opening "."
  ;; again would need leave to search the directory, not only to read it.
  (let ((fd (handler-case (sb-posix:fcntl (dirlink-fd link)
                                          +f-dupfd-cloexec+ 0)
              (sb-posix:syscall-error (e)
                (return-from %directory-entries
                  (values nil (sb-posix:syscall-errno e)))))))
    (let ((dir (%fdopendir fd)))
      (if (zerop (sb-sys:sap-int dir))
          (let ((err (errno)))
            (%close fd)
            (values nil err))
          (unwind-protect (%entry-names dir)
            (%closedir dir))))))

;;; dirs.cl ends here

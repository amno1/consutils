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

;;; fd-reopen, nohup.out / $HOME/nohup.out opening, and SIGHUP-ignored execvp.

;;; Code:

(in-package :nohup.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (ftype (function (errno string (signed-byte 32) (signed-byte 32))
                          (values (signed-byte 32) (or null errno) &optional))
                fd-reopen)
         (ftype (function (list) (values errno &optional)) exec-command)
         (ftype (function (t (or null string))
                          (values (signed-byte 32) cstring (or null errno)
                                  (or null errno)
                                  (or null cstring) &optional))
                open-nohup-out))

(defun fd-reopen (desired-fd path flags mode)
  "Open PATH with FLAGS/MODE and dup2 onto DESIRED-FD if different.
Returns (values fd nil) or (values -1 errno)."
  (let ((fd (%open path flags mode)))
    (cond
      ((< fd 0) (values -1 (errno)))
      ((= fd desired-fd) (values fd nil))
      (t
       (let ((r (%dup2 fd desired-fd))
             (dup-err (errno)))
         (%close fd)
         (if (< r 0)
             (values -1 dup-err)
             (values desired-fd nil)))))))

(defun %concat-path (dir file)
  (with-cstrings (dir file)
    (let ((n (length dir)))
      (cond
        ((zerop n) file)
        ((char= (char dir (1- n)) #\/) (concatenate 'string dir file))
        (t (concatenate 'string dir "/" file))))))

(defun open-nohup-out (redirecting-stdout home-dir)
  "Open or fd-reopen nohup.out (or $HOME/nohup.out) with mode 0600 (umask 0).
Returns (values fd chosen-path err1 err2 in-home-path)."
  (let* ((file "nohup.out")
         (flags (logior sb-posix:o-creat sb-posix:o-wronly sb-posix:o-append))
         (mode #o600)
         (old-umask (sb-posix:umask 0)))
    (unwind-protect
         (flet ((try-open (path)
                  (if redirecting-stdout
                      (fd-reopen 1 path flags mode)
                      (let ((fd (%open path flags mode)))
                        (if (< fd 0)
                            (values -1 (errno))
                            (values fd nil))))))
           (multiple-value-bind (fd1 err1) (try-open file)
             (when (>= fd1 0)
               (return-from open-nohup-out (values fd1 file nil nil nil)))
             (if home-dir
                 (let ((in-home (%concat-path home-dir file)))
                   (multiple-value-bind (fd2 err2) (try-open in-home)
                     (if (>= fd2 0)
                         (values fd2 in-home nil nil nil)
                         (values -1 file err1 err2 in-home))))
                 (values -1 file err1 nil nil))))
      (sb-posix:umask old-umask))))

(defun exec-command (argv-list)
  "Ignore SIGHUP and execvp COMMAND with ARGV-LIST. Only returns on failure
(errno)."
  ;; The handler is a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%signal sb-posix:sighup (sb-sys:int-sap 1))  ; SIG_IGN
  (consutils.common:exec-command argv-list))

;;; api.cl ends here

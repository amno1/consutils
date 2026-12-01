;;; driver.cl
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

;;; Driver for groups: prints group memberships for the current process or for
;;; each specified USERNAME.

;;; Code:

(in-package :groups)

(declaim (optimize (speed 3) (safety 1)))

(defvar *ok* t)

(declaim (inline %flush-or-fail %primary-gid-for-uid))

(defun %flush-or-fail ()
  (let ((e (flush-output-buffer)))
    (if e
        (progn (diag-errno e "write error") nil)
        t)))

(defun %primary-gid-for-uid (ruid)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (pw err) (lookup-pwuid ruid)
    (when err
      (diag-errno err "cannot get user entry for UID ~d" ruid))
    (if pw
        (values (the (unsigned-byte 32) (sb-posix:passwd-gid pw)) t)
        (values nil nil))))

(defun print-group (gid)
  (declare (type (unsigned-byte 32) gid))
  (multiple-value-bind (name err) (group-name gid)
    (unless name
      (diag-errno err "cannot find name for group ID ~d" gid)
      (setf *ok* nil))
    (out (or name (princ-to-string gid)))
    (and name t)))

(defun %groups-error (username &optional err)
  (if username
      (diag-errno err "failed to get groups for user ~a" (quote-arg username))
      (diag-errno err "failed to get groups for the current process"))
  (setf *ok* nil))

(defun %emit-extra-groups (groups rgid egid)
  (let ((ok t))
    (dolist (g groups ok)
      (declare (type (unsigned-byte 32) g))
      (when (and (/= g rgid) (/= g egid))
        (out-byte 32)
        (unless (print-group g) (setf ok nil))))))

(defun print-group-list (username ruid rgid egid)
  (declare (type (or null cstring) username)
           (type (unsigned-byte 32) ruid rgid egid))
  (let ((ok t)
        (pw-gid nil))
    (when username
      (multiple-value-bind (gid found-p) (%primary-gid-for-uid ruid)
        (setf pw-gid gid)
        (unless found-p (setf ok nil))))
    (unless (print-group rgid) (setf ok nil))
    (when (/= egid rgid)
      (out-byte 32)
      (unless (print-group egid) (setf ok nil)))
    (multiple-value-bind (groups err)
        (if username
            (user-groups username (or pw-gid egid))
            (process-groups egid))
      (when (eq groups :error)
        (%groups-error username err)
        (return-from print-group-list nil))
      (unless (%emit-extra-groups groups rgid egid)
        (setf ok nil)))
    ok))

(defun %run-user (username)
  (multiple-value-bind (uid gid err) (lookup-user username)
    (unless uid
      (if err
          (diag-errno err "~a" (quote-arg username))
          (diag "~a: no such user" (quote-arg username)))
      (setf *ok* nil)
      (return-from %run-user t))
    (out username)
    (out " : ")
    (unless (print-group-list (cstr username) uid gid gid)
      (setf *ok* nil))
    (out-byte 10)
    (%flush-or-fail)))

(defun %run-current ()
  (let ((ruid (the (unsigned-byte 32) (sb-posix:getuid)))
        (egid (the (unsigned-byte 32) (sb-posix:getegid)))
        (rgid (the (unsigned-byte 32) (sb-posix:getgid))))
    (unless (print-group-list nil ruid rgid egid)
      (setf *ok* nil))
    (out-byte 10)
    (%flush-or-fail)))

(defun run (config)
  "Execute groups on CONFIG; returns the exit status (0 on success, 1 on
failure)."
  (setf *ok* t (fill-pointer *out*) 0)
  (let ((operands (groups-config-operands config)))
    (if operands
        (dolist (username operands)
          (unless (%run-user username) (return-from run 1)))
        (unless (%run-current) (return-from run 1))))
  (if *ok* 0 1))

;;; driver.cl ends here

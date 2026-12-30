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

(in-package #:groups.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun print-group (gid)
  "Print the name of the group GID; return true if it has one."
  (declare (type (unsigned-byte 32) gid))
  ;; The name is a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (name err) (group-name gid)
    (cond
      (name (out-name name))
      (t
       (flush-output-buffer)
       (diag-errno err "cannot find name for group ID ~d" gid)
       (out (write-to-string gid :base 10 :radix nil))))
    (and name t)))

(defun %print-groups (gids spaced-p)
  "Print the groups GIDS, blanks between them and before the first if
SPACED-P; return true if all have names."
  (declare (type list gids))
  (let ((ok t))
    (dolist (gid gids ok)
      (when spaced-p
        (out-byte 32))
      (setf spaced-p t)
      (unless (print-group gid)
        (setf ok nil)))))

(defun %groups-error (username err)
  (flush-output-buffer)
  (if username
      (diag-errno err "failed to get groups for user ~a" (quote-arg username))
      (diag-errno err "failed to get groups for the current process")))

(defun %lookup-primary (username ruid egid)
  "Return the group to use when looking up the groups of USERNAME, and whether
all went well.

Like group-list.c, we take it from the passwd entry of RUID, which may belong
to another user with the same ID.  Without a USERNAME it is EGID."
  ;; sb-posix returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (null username)
      (values egid t)
      (multiple-value-bind (pw err) (lookup-pwuid ruid)
        (when err
          (flush-output-buffer)
          (diag-errno err "cannot get user entry for UID ~d" ruid))
        (if pw
            (values (user-entry-gid pw) t)
            (values egid nil)))))

(defun print-group-list (username ruid rgid egid)
  "Print the groups of USERNAME, or of this process; return true if all went
well."
  (declare (type (or null simple-string) username)
           (type (unsigned-byte 32) ruid rgid egid))
  ;; Group ids are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (primary found) (%lookup-primary username ruid egid)
    ;; We print the real and effective groups before asking for the others,
    ;; so that they show even if asking fails.
    (let* ((first-two (order-group-ids rgid egid nil))
           (named (%print-groups first-two nil)))
      (multiple-value-bind (gids err) (group-ids username rgid egid primary)
        (if (eq gids :error)
            (progn (%groups-error username err)
                   nil)
            (let ((rest-named
                    (%print-groups (nthcdr (length first-two) gids) t)))
              (and found named rest-named)))))))

(defun %end-line ()
  "End the line and write it; return false if that fails."
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (out-byte 10)
  (let ((err (flush-output-buffer)))
    (when err
      (diag-errno err "write error"))
    (not err)))

(defun %run-user (username)
  "Print the line of USERNAME.

Returns true if all went well, and false if the output cannot be written."
  ;; The user name is a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (uid gid err) (lookup-user username)
    (cond
      ((null uid)
       (if err
           (diag-errno err "~a" (quote-arg username))
           (diag "~a: no such user" (quote-arg username)))
       (values nil t))
      (t (out-name username)
         (out " : ")
         (let ((ok (print-group-list (cstr username) uid gid gid)))
           (values ok (%end-line)))))))

(defun %run-current ()
  "Print the line of this process; the values are as for %RUN-USER."
  ;; sb-posix returns boxed objects.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((ok (print-group-list nil (sb-posix:getuid) (sb-posix:getgid)
                              (sb-posix:getegid))))
    (values ok (%end-line))))

(defun run (operands)
  "Print the groups of the users OPERANDS name, or of this process; returns
the exit status."
  (declare (type list operands))
  ;; The operands are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((*out* (make-array 256 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0))
        (status 0))
    (dolist (username (or operands (list nil)) status)
      (multiple-value-bind (ok written)
          (if username (%run-user username) (%run-current))
        (unless ok
          (setf status 1))
        (unless written
          (return 1))))))

;;; driver.cl ends here

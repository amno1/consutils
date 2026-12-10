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

;;; What id knows about users and groups: names for numbers, the user
;;; operand rules of parse_user_spec, and the two ways to get a group
;;; list (mgetgroups): getgrouplist for a named user, getgroups plus the
;;; effective group for the current process.

;;; Code:

(in-package :id.api)

(declaim (optimize (speed 3) (safety 1)))

(deftype gid () '(unsigned-byte 32))

(declaim
 (ftype (function (gid) (values (or null simple-string) (or null errno)))
        user-name)
 (ftype (function (string) (values (or null gid))) %decimal-uid)
 (ftype (function (string)
                  (values (or null gid) (or null gid) (or null simple-string)
                          boolean (or null errno)))
        lookup-user-spec))

(declaim (inline user-name %pwnam-spec %pwuid-spec))

(defun user-name (uid)
  "Return (VALUES NAME ERRNO) for UID."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (pw err) (lookup-pwuid uid)
    (values (and pw (sb-posix:passwd-name pw)) err)))

(defun %decimal-uid (string)
  "STRING as a decimal user number (xstrtoul base 10), or NIL."
  (with-cstrings (string)
    (let* ((len (length string))
           (i (or (position-if-not (lambda (c) (whitespace-char-p c :ascii))
                                   string)
                  len)))
      (when (and (< i len) (char= (char string i) #\+))
        (incf i))
      (when (and (< i len)
                 (loop for j fixnum from i below len
                       always (decimal-digit-char-p (char string j) :ascii)))
        (loop while (and (< i len) (char= (char string i) #\0))
              do (incf i))
        (when (<= (- len i) 10)
          (let ((n (if (= i len) 0 (parse-integer string :start i))))
            (declare (type integer n))
            (and (typep n '(integer 0 4294967294)) n)))))))

(defun %pwnam-spec (u)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (char/= (char u 0) #\+)
    (lookup-pwnam u)))

(defun %pwuid-spec (u)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (%decimal-uid u)))
    (when n
      (lookup-pwuid n))))

(defun lookup-user-spec (spec)
  "Return (VALUES UID GID NAME GIVEN-NAME-P ERRNO) for SPEC, or NILs when
absent."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (spec)
    (when (or (zerop (length spec)) (find #\: spec))
      ;; id gives parse_user_spec no gid to fill in, so a `user:group' spec is
      ;; refused
      (return-from lookup-user-spec (values nil nil nil nil nil)))
    (multiple-value-bind (pw err) (%pwnam-spec spec)
      (when pw
        (return-from lookup-user-spec
          (values (the gid (sb-posix:passwd-uid pw))
                  (the gid (sb-posix:passwd-gid pw))
                  spec t nil)))
      (when err
        (return-from lookup-user-spec (values nil nil nil nil err))))
    (multiple-value-bind (pw err) (%pwuid-spec spec)
      (if pw
          (values (the gid (sb-posix:passwd-uid pw))
                  (the gid (sb-posix:passwd-gid pw))
                  (sb-posix:passwd-name pw) nil nil)
          (values nil nil nil nil err)))))

;;; api.cl ends here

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

;;; Group and user database lookups for groups: group-name via getgrgid,
;;; lookup-user via getpwnam, and mgetgroups-style group lists via
;;; getgrouplist (for a named user) and getgroups (for the current process).

;;; Code:

(in-package :groups.api)

(declaim (optimize (speed 3) (safety 1)))

(deftype gid () '(unsigned-byte 32))

(declaim
 (ftype (function (string)
                  (values (or null gid) (or null gid) (or null errno)))
        lookup-user))

(defun lookup-user (username)
  "Look up USERNAME via getpwnam(3). Returns (VALUES UID GID ERRNO)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (pw err) (lookup-pwnam username)
    (if pw
        (values (sb-posix:passwd-uid pw) (sb-posix:passwd-gid pw) nil)
        (values nil nil err))))

(defun group-label (gid)
  "Return the name of the group GID, or GID as a string if it has none."
  ;; The name is a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (group-name gid) (write-to-string gid :base 10 :radix nil)))

(defun group-ids (username rgid egid &optional (primary egid))
  "Return the group ids of USERNAME, or of this process when it is NIL, with
RGID and EGID first.

PRIMARY is the group the supplementary groups of USERNAME are looked up with.
Returns :ERROR and the errno if they cannot be had."
  ;; Group ids are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (others err)
      (if username
          (user-groups username primary)
          (process-groups egid))
    (if (eq others :error)
        (values :error err)
        (values (order-group-ids rgid egid others) nil))))

;;; api.cl ends here

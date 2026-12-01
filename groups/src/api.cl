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
 (ftype (function (gid) (values (or null simple-string) (or null errno)))
        group-name)
 (ftype (function (string)
                  (values (or null gid) (or null gid) (or null errno)))
        lookup-user))

(declaim (inline group-name lookup-user))
(defun group-name (gid)
  "Return (VALUES NAME ERRNO) for group GID."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (gr err) (lookup-grgid gid)
    (values (and gr (sb-posix:group-name gr)) err)))

(defun lookup-user (username)
  "Look up USERNAME via getpwnam(3). Returns (VALUES UID GID ERRNO)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (pw err) (lookup-pwnam username)
    (if pw
        (values (sb-posix:passwd-uid pw) (sb-posix:passwd-gid pw) nil)
        (values nil nil err))))

;;; api.cl ends here

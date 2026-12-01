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

;;; Pure whoami logic: effective-uid lookup and getpwuid wrapper. No stream I/O; library users call CURRENT-USER-NAME.

;;; Code:

(in-package :whoami.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Foreign declarations

(declaim (inline %getpwuid))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine
      ("getpwuid" %getpwuid) (sb-alien:* sb-alien:c-string)
    (uid sb-alien:unsigned-int)))

;;; Public API

(defun effective-uid ()
  "Return the current effective user id as an unsigned integer."
  (%geteuid))

(defun user-name-by-uid (uid)
  "Return (VALUES NAME ERRNO). NAME is NIL when the uid has no passwd entry;
   ERRNO is the errno value at failure time (0 on success or \"not found\")."
  (declare (type (unsigned-byte 32) uid))
  ;; pw_name is the first member of struct passwd.
  (clear-errno)
  (let ((passwd (%getpwuid uid)))
    (if (sb-alien:null-alien passwd)
        ;; No entry (errno 0) or an error.
        (values nil (errno))
        (values (sb-alien:deref passwd) 0))))

(defun current-user-name ()
  "Return (VALUES NAME ERRNO UID) for the current effective user.

   Mirrors whoami.c's sequence:
      errno = 0; uid = geteuid(); pw = (uid == NO_UID && errno) ? NULL :
      getpwuid(uid); if (!pw) error(EXIT_FAILURE, errno, \"cannot find name for
      user ID %ju\", uid);

   NAME is NIL on failure; ERRNO is the errno at failure time; UID is the
   effective uid (useful in the diagnostic)."
  (clear-errno)
  (let ((uid (%geteuid))
        (errno1 (errno)))
    (if (and (= uid #xFFFFFFFF) (plusp errno1))
        ;; uid == NO_UID and geteuid() failed → skip getpwuid.
        (values nil errno1 uid)
        (multiple-value-bind (name errno) (user-name-by-uid uid)
          (values name errno uid)))))

;;; api.cl ends here

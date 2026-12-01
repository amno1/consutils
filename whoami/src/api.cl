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

;;; Pure whoami logic: effective-uid lookup, getpwuid wrapper, errno
;;; access. No stream I/O; library users call CURRENT-USER-NAME.

;;; Code:

(in-package :whoami.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Foreign declarations

(declaim (inline %getpwuid))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine
      ("getpwuid" %getpwuid) (sb-alien:* sb-alien:c-string)
    (uid sb-alien:unsigned-int)))

;; errno is thread-local on glibc and most modern libcs. __errno_location
;; is the glibc name; BSD and Darwin expose __error. Fall back to a
;; no-op accessor elsewhere — in that case we report errno as 0, which
;; matches the common "user not in passwd database" case.
(declaim (inline %errno-location))
#+linux
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("__errno_location" %errno-location)
      sb-sys:system-area-pointer))

(declaim (inline %errno-location))
#+(or darwin freebsd netbsd openbsd dragonfly)
(sb-alien:define-alien-routine ("__error" %errno-location)
    sb-sys:system-area-pointer)

#-(or linux darwin freebsd netbsd openbsd dragonfly)
(progn
  (defun %errno-location () (sb-sys:int-sap 0))
  (warn "whoami: unknown platform; errno-based diagnostics disabled"))

(defun get-errno ()
  "Return the current value of errno, or 0 when unsupported."
  (let ((sap (%errno-location)))
    (if (sb-sys:sap= sap (sb-sys:int-sap 0))
        0
        (sb-alien:deref
         (sb-alien:sap-alien sap (sb-alien:* sb-alien:int))))))

(defun set-errno (val)
  "Set errno to VAL. No-op when unsupported."
  (declare (type fixnum val))
  (let ((sap (%errno-location)))
    (unless (sb-sys:sap= sap (sb-sys:int-sap 0))
      (setf (sb-alien:deref
             (sb-alien:sap-alien sap (sb-alien:* sb-alien:int)))
            val)))
  val)

(declaim (inline %set-errno))
(defun %set-errno (val)
  (set-errno val))


;;; Public API

(defun effective-uid ()
  "Return the current effective user id as an unsigned integer."
  (%geteuid))

(defun user-name-by-uid (uid)
  "Return (VALUES NAME ERRNO). NAME is NIL when the uid has no passwd entry;
   ERRNO is the errno value at failure time (0 on success or \"not found\")."
  (declare (type (unsigned-byte 32) uid))
  ;; pw_name is the first member of struct passwd.
  (let ((passwd (%getpwuid uid))
        (errno (get-errno)))
    (if (sb-alien:null-alien passwd)
        ;; No entry (errno 0) or an error.
        (values nil errno)
        (let ((name (sb-alien:deref passwd)))
          (values name (if name 0 errno))))))

(defun current-user-name ()
  "Return (VALUES NAME ERRNO UID) for the current effective user.

   Mirrors whoami.c's sequence:
      errno = 0; uid = geteuid(); pw = (uid == NO_UID && errno) ? NULL :
      getpwuid(uid); if (!pw) error(EXIT_FAILURE, errno, \"cannot find name for
      user ID %ju\", uid);

   NAME is NIL on failure; ERRNO is the errno at failure time; UID is the
   effective uid (useful in the diagnostic)."
  (%set-errno 0)
  (let ((uid (%geteuid))
        (errno1 (get-errno)))
    (if (and (= uid #xFFFFFFFF) (plusp errno1))
        ;; uid == NO_UID and geteuid() failed → skip getpwuid.
        (values nil errno1 uid)
        (multiple-value-bind (name errno) (user-name-by-uid uid)
          (values name errno uid)))))

;;; api.cl ends here

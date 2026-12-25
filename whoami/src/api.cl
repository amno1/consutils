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

;;; Pure whoami logic: effective-uid lookup and getpwuid wrapper.
;;; There is no stream I/O.  Library users call CURRENT-USER-NAME.

;;; Code:

(in-package :whoami.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline %getpwuid-r))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("getpwuid_r" %getpwuid-r) sb-alien:int
    (uid sb-alien:unsigned-int)
    (pwd sb-sys:system-area-pointer)
    (buf sb-sys:system-area-pointer)
    (buflen sb-alien:unsigned-long)
    (result sb-sys:system-area-pointer)))

;;; Public API

(defun effective-uid ()
  "Return the current effective user id as an unsigned integer."
  (%geteuid))

(defun %call-getpwuid-r (uid pwd-sap buf-sap buflen result-sap)
  "Invoke getpwuid_r and return (VALUES NAME ERRNO DONE)."
  (declare (type (unsigned-byte 32) uid)
           (type sb-sys:system-area-pointer pwd-sap buf-sap result-sap)
           (type fixnum buflen))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((rc (%getpwuid-r uid pwd-sap buf-sap buflen result-sap)))
    (cond ((/= rc 0) (values nil rc nil))
          ((zerop (sb-sys:sap-int (sb-sys:sap-ref-sap result-sap 0)))
           (values nil 0 t))
          (t
           ;; pw_name is the first member of struct passwd.
           (let ((name-sap (sb-sys:sap-ref-sap pwd-sap 0)))
             (if (zerop (sb-sys:sap-int name-sap))
                 (values nil 0 t)
                 (values (sb-alien:cast
                          (sb-alien:sap-alien name-sap (* sb-alien:char))
                          sb-alien:c-string)
                         0 t)))))))

(defun user-name-by-uid (uid)
  "Return (VALUES NAME ERRNO). NAME is NIL when the uid has no passwd entry;
   ERRNO is the errno value at failure time (0 on success or \"not found\")."
  (declare (type (unsigned-byte 32) uid))
  ;; Alien struct passwd/buffer pointers and boxed errno integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((pwd (array (sb-alien:unsigned 64) 8))
                        (buf (array (sb-alien:unsigned 8) 1024))
                        (result (array (sb-alien:unsigned 64) 1)))
    (let ((pwd-sap (sb-alien:alien-sap pwd))
          (result-sap (sb-alien:alien-sap result)))
      (multiple-value-bind (name err done)
          (%call-getpwuid-r uid pwd-sap (sb-alien:alien-sap buf) 1024
                            result-sap)
        (when (or done (/= err sb-posix:erange))
          (return-from user-name-by-uid (values name err))))
      (loop for size of-type fixnum = 2048 then (* size 2)
            while (<= size (* 1024 1024))
            do (let ((heap (make-array size :element-type '(unsigned-byte 8))))
                 (multiple-value-bind (name err done)
                     (sb-sys:with-pinned-objects (heap)
                       (%call-getpwuid-r uid pwd-sap (sb-sys:vector-sap heap)
                                         size result-sap))
                   (when (or done (/= err sb-posix:erange))
                     (return-from user-name-by-uid (values name err)))))
            finally (return (values nil sb-posix:erange))))))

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

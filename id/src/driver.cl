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

;;; print_stuff and its helpers.  Output is collected and written at the
;;; end (stdio buffers it too), diagnostics go out at once.

;;; Code:

(in-package #:id.driver)

(declaim (optimize (speed 3) (safety 1)))

(defvar *ok* t)

(declaim (inline %primary-gid-for-uid %emit-id-tag %out-uint %out-paren-name))

(defun %out-uint (n)
  "Write unsigned integer N in base 10 regardless of printer specials."
  (out-octets (integer-octets n)))

(defun %out-paren-name (name)
  "Write (NAME) using raw name bytes."
  (out-byte 40)
  (out-name name)
  (out-byte 41))

(defun %diag-after-flush (err control &rest args)
  "Flush *OUT* before writing a diagnostic to stderr."
  (flush-output-buffer)
  (apply #'diag-errno err control args))

(defun %primary-gid-for-uid (uid)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (pw err) (lookup-pwuid uid)
    (when err
      (%diag-after-flush err "cannot get user entry for UID ~d" uid))
    (if pw
        (values (the (unsigned-byte 32) (user-entry-gid pw)) t)
        (values nil nil))))

(defun %emit-id-tag (label id name &optional err)
  (when err
    (%diag-after-flush err "cannot find name for ID ~d" id))
  (out label)
  (out-byte 61)
  (%out-uint id)
  (when name
    (%out-paren-name name)))

(defun print-group (gid use-name)
  (multiple-value-bind (name err) (when use-name (group-name gid))
    (when (and use-name (null name))
      (%diag-after-flush err "cannot find name for group ID ~d" gid)
      (setf *ok* nil))
    (if name
        (out-name name)
        (%out-uint gid))
    (and (or (not use-name) name) t)))

(defun print-user (uid use-name)
  (multiple-value-bind (name err) (when use-name (user-name uid))
    (when (and use-name (null name))
      (%diag-after-flush err "cannot find name for user ID ~d" uid)
      (setf *ok* nil))
    (if name
        (out-name name)
        (%out-uint uid))))

(defun %groups-error (username &optional err)
  (if username
      (%diag-after-flush err "failed to get groups for user ~a"
                         (quote-arg username))
      (%diag-after-flush err "failed to get groups for the current process"))
  (setf *ok* nil))

(defun %emit-extra-groups (groups rgid egid use-names delim)
  (declare (type list groups)
           (type (unsigned-byte 32) rgid egid)
           (type (unsigned-byte 8) delim))
  (let ((ok t))
    (dolist (g groups ok)
      (declare (type (unsigned-byte 32) g))
      (when (and (/= g rgid) (/= g egid))
        (out-byte delim)
        (unless (print-group g use-names) (setf ok nil))))))

(defun print-group-list (username ruid rgid egid use-names delim)
  (declare (type (or null simple-string) username)
           (type (unsigned-byte 32) ruid rgid egid)
           (type (unsigned-byte 8) delim))
  (let ((ok t)
        (pw-gid nil))
    (when username
      (multiple-value-bind (gid found-p) (%primary-gid-for-uid ruid)
        (setf pw-gid gid)
        (unless found-p (setf ok nil))))
    (unless (print-group rgid use-names) (setf ok nil))
    (when (/= egid rgid)
      (out-byte delim)
      (unless (print-group egid use-names) (setf ok nil)))
    (multiple-value-bind (groups err)
        (if username
            (user-groups username (or pw-gid egid))
            (process-groups egid))
      (when (eq groups :error)
        (%groups-error username err)
        (return-from print-group-list nil))
      (unless (%emit-extra-groups groups rgid egid use-names delim)
        (setf ok nil)))
    ok))

(defun %fetch-full-groups (username ruid euid egid)
  (declare (type (unsigned-byte 32) ruid euid egid))
  (unless username
    (return-from %fetch-full-groups (process-groups egid)))
  (let ((pw-gid (%primary-gid-for-uid (if (/= euid ruid) euid ruid))))
    (user-groups username (or pw-gid egid))))

(defun %getcon ()
  "Return (VALUES CONTEXT 0) via libselinux getcon(3), or (VALUES NIL ERRNO)."
  ;; Raw foreign function pointer and context string pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fn (selinux-function "getcon")))
    (if (null fn)
        (values nil sb-posix:eopnotsupp)
        (sb-alien:with-alien ((ctx sb-sys:system-area-pointer
                                   (sb-sys:int-sap 0)))
          (clear-errno)
          (let ((rc (sb-alien:alien-funcall
                     (sb-alien:sap-alien
                      fn (function sb-alien:int
                                   (* sb-sys:system-area-pointer)))
                     (sb-alien:addr ctx)))
                (err (errno)))
            (if (< rc 0)
                (values nil (if (zerop err) sb-posix:eopnotsupp err))
                (unwind-protect (values (sap-byte-string ctx) 0)
                  (free-context ctx))))))))

(defun print-full-info (username ruid euid rgid egid)
  (declare (type (or null simple-string) username)
           (type (unsigned-byte 32) ruid euid rgid egid))
  (multiple-value-bind (rn rerr) (user-name ruid)
    (%emit-id-tag "uid" ruid rn rerr))
  (multiple-value-bind (gn gerr) (group-name rgid)
    (%emit-id-tag " gid" rgid gn gerr))
  (when (/= euid ruid)
    (multiple-value-bind (en eerr) (user-name euid)
      (%emit-id-tag " euid" euid en eerr)))
  (when (/= egid rgid)
    (multiple-value-bind (egn egerr) (group-name egid)
      (%emit-id-tag " egid" egid egn egerr)))
  (multiple-value-bind (groups err)
      (%fetch-full-groups username ruid euid egid)
    (if (eq groups :error)
        (%groups-error username err)
        (progn
          (when groups (out " groups="))
          (loop for g of-type (unsigned-byte 32) in groups
                for first = t then nil
                do (unless first (out-byte 44))
                   (%out-uint g)
                   (let ((n (group-name g)))
                     (when n (%out-paren-name n)))))))
  (when (and (null username) (selinux-enabled-p))
    (let ((ctx (%getcon)))
      (when ctx
        (out " context=")
        (out-name ctx)))))

(defun print-stuff (config username ruid euid rgid egid multiple-users)
  (let ((zero (id-config-zero config)))
    (cond ((id-config-just-user config)
           (print-user (if (id-config-use-real config) ruid euid)
                       (id-config-use-name config)))
          ((id-config-just-group config)
           (unless (print-group (if (id-config-use-real config) rgid egid)
                                (id-config-use-name config))
             (setf *ok* nil)))
          ((id-config-just-group-list config)
           (unless (print-group-list username ruid rgid egid
                                     (id-config-use-name config)
                                     (if zero 0 32))
             (setf *ok* nil)))
          (t (print-full-info username ruid euid rgid egid)))
    (if (and zero (id-config-just-group-list config) multiple-users)
        (progn (out-byte 0) (out-byte 0))
        (out-byte (if zero 0 10)))))

(defun %print-context (zero)
  "Print the current process security context for -Z."
  (multiple-value-bind (ctx err) (%getcon)
    (cond (ctx
           (out-name ctx)
           (out-byte (if zero 0 10)))
          (t
           (%diag-after-flush err "cannot get security context")
           (setf *ok* nil)))))

(defun %run-spec (config spec multiple)
  (multiple-value-bind (uid gid name given-p err) (lookup-user-spec spec)
    (declare (ignore given-p))
    (if uid
        (print-stuff config name uid uid gid gid multiple)
        (progn
          (flush-output-buffer)
          (if err
              (diag-errno err "~a" (quote-arg spec))
              (diag "~a: no such user" (quote-arg spec)))
          (setf *ok* nil)))))

(defun %flush-step ()
  "Flush *OUT*; return NIL and diagnose on write error, or T."
  (let ((e (flush-output-buffer)))
    (when e
      (diag-errno e "write error")
      (return-from %flush-step nil))
    t))

(defun run (config)
  "Returns the exit status."
  (let ((*ok* t)
        (*out* (make-array 256 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0))
        (operands (id-config-operands config)))
    (if operands
        (let ((multiple (cdr operands)))
          (dolist (spec operands)
            (%run-spec config spec multiple)
            (unless (%flush-step)
              (return-from run 1))))
        (progn
          (if (id-config-just-context config)
              (%print-context (id-config-zero config))
              (print-stuff config nil (sb-posix:getuid) (sb-posix:geteuid)
                           (sb-posix:getgid) (sb-posix:getegid) nil))
          (unless (%flush-step)
            (return-from run 1))))
    (if *ok* 0 1)))

;;; driver.cl ends here

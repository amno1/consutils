;;; repl.cl -- id as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:id.driver)

(declaim (optimize (speed 3) (safety 1)))

;; Public Lisp API: ids, names and streams are whatever callers and the system
;; give, so the notes about generic arguments are muffled.
(defun %id-numbers (username)
  "Return the real and effective user and group IDs of USERNAME or of us.  Also
return the name whose groups should be looked up."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if username
      (multiple-value-bind (uid gid name) (id.api:lookup-user-spec username)
        (unless name
          (error "id: ~s: no such user" username))
        (values uid uid gid gid name))
      (values (sb-posix:getuid) (sb-posix:geteuid)
              (sb-posix:getgid) (sb-posix:getegid) nil)))

(defun %id-gids (name egid rgid)
  "Return the group IDs of the user NAME, or of us when NAME is NIL.  The real
and effective group IDs come first."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((extra (if name
                   (id.api:user-groups name rgid)
                   (id.api:process-groups egid))))
    (when (eq extra :error)
      (error "id: failed to get groups"))
    (conslib.common:order-group-ids rgid egid extra)))

(defun %id-group-or-number (gid)
  "Return the name of the group GID, or GID as a string if it has none."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (id.api:group-name gid) (princ-to-string gid)))

(defun %id-user-or-number (uid)
  "Return the name of the user UID, or UID as a string if it has none."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (id.api:user-name uid) (princ-to-string uid)))

(defun %id-emit-one (value stream end-byte)
  "Print VALUE and END-BYTE if there is a STREAM; return VALUE."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when stream
    (id.api:out (princ-to-string value))
    (id.api:out-byte end-byte)
    (id.api:flush-output-buffer))
  value)

(defun %id-emit-list (values stream delim-byte end-byte)
  "Print VALUES if there is a STREAM; return VALUES."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when stream
    (loop for (value . more) on values
          do (id.api:out (princ-to-string value))
             (id.api:out-byte (if more delim-byte end-byte)))
    (id.api:flush-output-buffer))
  values)

(defun %id-print-record (ruid euid rgid egid gids names end-byte)
  "Print the line id shows by default.

NAMES is a list of the names of the real user and group."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (id.api:out (format nil "uid=~d~@[(~a)~] gid=~d~@[(~a)~]"
                      ruid (first names) rgid (second names)))
  (when (/= euid ruid)
    (id.api:out (format nil " euid=~d~@[(~a)~]"
                        euid (id.api:user-name euid))))
  (when (/= egid rgid)
    (id.api:out (format nil " egid=~d~@[(~a)~]"
                        egid (id.api:group-name egid))))
  (id.api:out " groups=")
  (loop for (g . more) on gids
        do (id.api:out (format nil "~d~@[(~a)~]" g (id.api:group-name g)))
           (when more
             (id.api:out ",")))
  (id.api:out-byte end-byte)
  (id.api:flush-output-buffer))

(defun %id-record (username stream end-byte)
  "Return, and print to STREAM, everything id tells about USERNAME or us."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (ruid euid rgid egid name) (%id-numbers username)
    (let* ((user (id.api:user-name ruid))
           (group (id.api:group-name rgid))
           (gids (%id-gids name egid rgid)))
      (when stream
        (%id-print-record ruid euid rgid egid gids (list user group)
                          end-byte))
      (list :uid ruid :user user :gid rgid :group group
            :euid euid :egid egid
            :groups (mapcar (lambda (g) (cons g (id.api:group-name g)))
                            gids)))))

(defun %id-one (username choice name real stream zero)
  "Do for USERNAME, or for us, what CHOICE asks.

CHOICE is :USER, :GROUP, :GROUPS or NIL for everything.  NAME, REAL, STREAM
and ZERO are as for ID."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((end-byte (if zero 0 10)))
    (if (null choice)
        (%id-record username stream end-byte)
        (multiple-value-bind (ruid euid rgid egid login) (%id-numbers username)
          (case choice
            (:user
             (let ((uid (if real ruid euid)))
               (%id-emit-one (if name (%id-user-or-number uid) uid)
                             stream end-byte)))
            (:group
             (let ((gid (if real rgid egid)))
               (%id-emit-one (if name (%id-group-or-number gid) gid)
                             stream end-byte)))
            (t
             (let ((gids (%id-gids login egid rgid)))
               (%id-emit-list (if name
                                  (mapcar #'%id-group-or-number gids)
                                  gids)
                              stream (if zero 0 32) end-byte))))))))

(defun id:id (&key target context group groups name real user zero
                   (stream *standard-output*))
  "Return and/or print real and effective user and group IDs.
Supports TARGET (user string or list), -Z CONTEXT, -g GROUP, -G GROUPS,
-n NAME, -r REAL, -u USER, and -z ZERO."
  (declare (ignore context))
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (> (count-if #'identity (list group groups user)) 1)
    (error "id: cannot print \"only\" of more than one choice"))
  (when (and (or name real) (not (or group groups user)))
    (error "id: cannot print only names or real IDs in default format"))
  (let ((id.api:*out-stream* stream)
        (choice (cond (user :user) (group :group) (groups :groups))))
    (flet ((run-one (username)
             (%id-one username choice name real stream zero)))
      (cond ((null target) (run-one nil))
            ((stringp target) (run-one target))
            (t (mapcar #'run-one target))))))

(defun id:id-string (&rest options)
  "Return what ID writes, as a string.

OPTIONS are the keyword arguments of ID other than STREAM."
  (with-output-to-string (out)
    (apply #'id:id :stream out options)))

;;; repl.cl ends here

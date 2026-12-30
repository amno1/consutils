;;; repl.cl -- groups as Lisp functions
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

(in-package #:groups.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun groups:groups (&key users (stream *standard-output*))
  "Return and optionally print group memberships for the current process or
specified USERS (string or list of strings)."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (flet ((for-user (username)
           (multiple-value-bind (rgid egid)
               (if username
                   (multiple-value-bind (uid gid)
                       (groups.api:lookup-user username)
                     (unless uid
                       (error "groups: ~s: no such user" username))
                     (values gid gid))
                   (values (sb-posix:getgid) (sb-posix:getegid)))
             (let ((gids (groups.api:group-ids username rgid egid)))
               (when (eq gids :error)
                 (error "groups: failed to get groups"))
               (mapcar #'groups.api:group-label gids)))))
    (cond
      ((null users)
       (let ((gs (for-user nil)))
         (when stream
           (format stream "~{~a~^ ~}~%" gs))
         gs))
      ((stringp users)
       (let ((gs (for-user users)))
         (when stream
           (format stream "~a : ~{~a~^ ~}~%" users gs))
         gs))
      (t
       (loop for u in users
             for gs = (for-user u)
             do (when stream (format stream "~a : ~{~a~^ ~}~%" u gs))
             collect (cons u gs))))))

(defun groups:groups-string (&rest options)
  "Return what GROUPS writes, as a string.

OPTIONS are the keyword arguments of GROUPS other than STREAM."
  (with-output-to-string (out)
    (apply #'groups:groups :stream out options)))

;;; repl.cl ends here

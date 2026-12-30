;;; repl.cl -- users as Lisp functions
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

(in-package #:users.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun users:users (&key (utmp-file users.api:+utmp-file+) check-pids
                         (stream *standard-output*))
  "Return a sorted list of login names of currently logged-in users and
optionally print them to STREAM."
  (multiple-value-bind (entries err)
      (users.api:read-utmp utmp-file :check-pids check-pids
                           :user-process-only t)
    (when err
      (error "users: cannot read ~a: ~a" utmp-file
             (conslib.common:strerror err)))
    ;; Both return the sorted names.
    (if stream
        (users.api:list-entries-users entries :stream stream)
        (users.api:collect-user-names entries))))

(defun users:users-string (&rest options)
  "Return what USERS writes, as a string.

OPTIONS are the keyword arguments of USERS other than STREAM."
  (with-output-to-string (out)
    (apply #'users:users :stream out options)))

;;; repl.cl ends here

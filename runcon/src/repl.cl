;;; repl.cl -- runcon as Lisp functions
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

(in-package #:runcon.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun runcon:runcon (&key context command role type user range compute)
  "Print current SELinux context (when called with no arguments), or run
COMMAND with a modified or explicit SELinux security context in a
child process."
  (let ((runcon.api:*exit-on-error* nil))
    (when (and (null context) (null command)
               (null role) (null type) (null user) (null range) (not compute))
      (multiple-value-bind (ctx err) (runcon.api:get-current-context)
        (when err
          (error "runcon: failed to get current context: ~a"
                 (conslib.common:strerror err)))
        (return-from runcon:runcon ctx)))
    (let ((cmd-list (conslib.lisp:ensure-list command)))
      (unless cmd-list
        (error "runcon: no command specified"))
      (let ((conslib.common:*program-name* "runcon"))
        (multiple-value-bind (status code)
            (runcon.api:spawn-runcon cmd-list
                                     :role role
                                     :type type
                                     :user user
                                     :range range
                                     :compute compute
                                     :context context
                                     :wait t)
          (or status code))))))

(defun runcon:runcon-string ()
  "Return what RUNCON writes, the current security context, as a string."
  (format nil "~a~%" (runcon:runcon)))

;;; repl.cl ends here

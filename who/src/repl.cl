;;; repl.cl -- who as Lisp functions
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

(in-package #:who.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %who-config (options)
  "Return the who configuration that the option keys OPTIONS ask for."
  ;; Public Lisp API: the keys are characters or keywords.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((config (who.api:make-who-config))
        (assumptions t))
    (dolist (key options)
      (when (eq (who.api:apply-who-option config key) :assumptions-off)
        (setf assumptions nil)))
    (who.api:finish-who-config config assumptions)
    config))

(defun who:who (&key (utmp-file who.api:+utmp-file+)
                     all boot dead heading idle login lookup mesg process
                     runlevel short time users writable count am-i
                     (stream *standard-output*))
  "Report information about currently logged-in users to STREAM, supporting GNU
who options (-a -b -d -H -u -l --lookup -T -p -r -q -s -t -w -m).  USERS and
IDLE
both stand for -u, COUNT for -q. Returns 0."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((config (%who-config
                 (loop for (given key)
                         in (list (list all #\a) (list boot #\b)
                                  (list dead #\d) (list heading #\H)
                                  (list (or users idle) #\u)
                                  (list login #\l) (list lookup :lookup)
                                  (list (or mesg writable) #\T)
                                  (list process #\p) (list runlevel #\r)
                                  (list count #\q) (list short #\s)
                                  (list time #\t) (list am-i #\m))
                       when given collect key)))
        (*standard-output* (or stream (make-broadcast-stream))))
    ;; As GNU, only the records of the system's own file are checked.
    (who.api:who config utmp-file
                 (equal (princ-to-string utmp-file) who.api:+utmp-file+))
    0))

(defun who:who-string (&rest options)
  "Return what WHO writes, as a string.

OPTIONS are the keyword arguments of WHO other than STREAM."
  (with-output-to-string (out)
    (apply #'who:who :stream out options)))

;;; repl.cl ends here

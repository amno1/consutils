;;; repl.cl -- pinky as Lisp functions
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

(in-package #:pinky.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun pinky:pinky (&key users long omit-heading omit-fullname omit-where
                         omit-idle omit-home-shell omit-project omit-plan
                         lookup
                         (utmp-file pinky.api:+utmp-file+)
                         (stream *standard-output*))
  "Lightweight finger utility. Runs pinky with the specified options writing to
STREAM and returns the exit status."
  (let* ((cfg (pinky.api:make-pinky-config
               :short-format-p (not long)
               :include-heading-p (not omit-heading)
               :include-fullname-p (not omit-fullname)
               :include-where-p (not omit-where)
               :include-idle-p (not omit-idle)
               :include-home-shell-p (not omit-home-shell)
               :include-project-p (not omit-project)
               :include-plan-p (not omit-plan)
               :do-lookup-p (not (null lookup))
               :users (conslib.lisp:ensure-list users)))
         (*standard-output* (or stream (make-broadcast-stream))))
    (pinky.api:run cfg utmp-file)))

(defun pinky:pinky-string (&rest options)
  "Return what PINKY writes, as a string.

OPTIONS are the keyword arguments of PINKY other than STREAM."
  (with-output-to-string (out)
    (apply #'pinky:pinky :stream out options)))

;;; repl.cl ends here

;;; repl.cl -- timeout as Lisp functions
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

(in-package #:timeout.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun timeout:timeout (duration command &key foreground kill-after
                                              preserve-status
                                              signal verbose)
  "Start COMMAND and send SIGNAL (default SIGTERM) if still running after
DURATION (seconds or duration string).

Returns the child or timeout exit status."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((dur (if (numberp duration)
                  (coerce duration 'double-float)
                  (or (timeout.api:parse-duration (princ-to-string duration))
                      (error "timeout: invalid time interval ~s" duration))))
         (ka (cond ((null kill-after) 0.0d0)
                   ((numberp kill-after) (coerce kill-after 'double-float))
                   (t (or (timeout.api:parse-duration
                           (princ-to-string kill-after))
                           (error "timeout: invalid kill-after ~s"
                                  kill-after)))))
         (sig (cond ((null signal) 15)
                    ((integerp signal) signal)
                    (t (or (timeout.api:operand-to-sig
                            (princ-to-string signal))
                           (error "timeout: invalid signal ~s" signal)))))
         (cmd-list (conslib.lisp:ensure-list command)))
    (unless (>= dur 0)
      (error "timeout: invalid time interval ~s" duration))
    (unless (>= ka 0)
      (error "timeout: invalid kill-after ~s" kill-after))
    (unless cmd-list
      (error "timeout: missing command"))
    (let ((conslib.common:*program-name* "timeout"))
      (values
       (timeout.api:spawn-timeout dur cmd-list
                                  :kill-after ka
                                  :signal sig
                                  :foreground foreground
                                  :preserve-status preserve-status
                                  :verbose verbose)))))

;;; repl.cl ends here

;;; repl.cl -- nice as Lisp functions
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

(in-package #:nice.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun nice:nice (&key command adjustment)
  "Get current scheduling niceness (when COMMAND is NIL), or spawn COMMAND in
a child process with niceness adjusted by ADJUSTMENT (default 10)."
  (let ((cmd-list (conslib.lisp:ensure-list command)))
    (when (null cmd-list)
      (multiple-value-bind (prio err) (nice.api:get-niceness)
        (when err
          (error "nice: cannot get niceness: ~a"
                 (conslib.common:strerror err)))
        (return-from nice:nice prio)))
    (let ((adj (cond ((null adjustment) 10)
                     ((integerp adjustment) adjustment)
                     (t (or (nice.api:parse-adjustment
                             (princ-to-string adjustment))
                            (error "nice: invalid adjustment ~s"
                                   adjustment))))))
      (let ((conslib.common:*program-name* "nice"))
        (multiple-value-bind (status code)
            (nice.api:spawn-nice cmd-list :adjustment adj :wait t)
          (or status code))))))

(defun nice:nice-string ()
  "Return what NICE writes, the current niceness, as a string."
  (format nil "~d~%" (nice:nice)))

;;; repl.cl ends here

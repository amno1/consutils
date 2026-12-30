;;; repl.cl -- nohup as Lisp functions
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

(in-package #:nohup.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun nohup:nohup (command &optional home-dir)
  "Spawn COMMAND in a child immune to SIGHUP, redirecting TTY stdout/stderr
to nohup.out (or HOME-DIR/nohup.out) and TTY stdin from /dev/null. Returns the
child exit status."
  (let ((cmd-list (conslib.lisp:ensure-list command)))
    (unless cmd-list
      (error "nohup: missing operand"))
    (let ((conslib.common:*program-name* "nohup"))
      (multiple-value-bind (status code)
          (nohup.api:spawn-nohup cmd-list :home-dir home-dir :wait t)
        (or status code)))))

;;; repl.cl ends here

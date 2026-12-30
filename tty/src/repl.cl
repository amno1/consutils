;;; repl.cl -- tty as Lisp functions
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

(in-package #:tty.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun tty:tty (&key silent (fd 0) stream)
  "Return (VALUES TTY-NAME-OR-NIL TERMINAL-P). Prints TTY name (or \"not a
tty\") to STREAM when non-nil. SILENT prints nothing and does not look up the
name, which is then NIL."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (status text)
      (tty.api:tty-status :silent silent :fd fd)
    (let ((is-tty (/= status tty.api:+exit-stdin-not-tty+)))
      (when (and stream (not silent))
        (write-line (or text "unknown") stream))
      (values (and is-tty text) is-tty))))

(defun tty:tty-string (&rest options)
  "Return what TTY writes, as a string.

OPTIONS are the keyword arguments of TTY other than STREAM."
  (with-output-to-string (out)
    (apply #'tty:tty :stream out options)))

;;; repl.cl ends here

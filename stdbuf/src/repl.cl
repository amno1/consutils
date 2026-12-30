;;; repl.cl -- stdbuf as Lisp functions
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

(in-package #:stdbuf.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %stdbuf-mode (stream value)
  "Return the buffering mode that VALUE asks for on STREAM, or NIL when VALUE
is NIL."
  ;; Public Lisp API: the value is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when value
    (multiple-value-bind (mode problem)
        (stdbuf.api:parse-mode stream (princ-to-string value))
      (when problem
        (error "stdbuf: ~a for ~(~a~): ~s"
               (case problem
                 (:line-buffered-input "line buffering is meaningless")
                 (:overflow "size too large")
                 (t "invalid mode"))
               stream value))
      mode)))

(defun stdbuf:stdbuf (command &key input output error program-path)
  "Run COMMAND cleanly in a child process with modified stdio buffering for
stdin/stdout/stderr (`\"0\"', `\"L\"', or integer/size string). Returns the
child exit status."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((cmd-list (conslib.lisp:ensure-list command))
         (modes (list (%stdbuf-mode :input input)
                      (%stdbuf-mode :output output)
                      (%stdbuf-mode :error error)))
         (prog-path (or program-path (stdbuf.api:find-program-path "stdbuf")))
         (lib-path (stdbuf.api:locate-libstdbuf prog-path)))
    (unless cmd-list
      (error "stdbuf: missing command operand"))
    (unless (some #'identity modes)
      (error "stdbuf: you must specify a buffering mode option"))
    (unless lib-path
      (error "stdbuf: failed to find libstdbuf.so"))
    (let ((conslib.common:*program-name* "stdbuf"))
      (multiple-value-bind (status code)
          (stdbuf.api:spawn-stdbuf cmd-list
                                   :input (first modes)
                                   :output (second modes)
                                   :error (third modes)
                                   :lib-path lib-path
                                   :wait t)
        (or status code)))))

;;; repl.cl ends here

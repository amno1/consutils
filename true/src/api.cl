;;; api.cl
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

;;; Pure logic for true/false. No I/O. Library users may call:
;;;   (classify-args '("--help"))  => :HELP
;;;   (mode-exit-status :false)    => 1
;;; to implement their own CLI wrapper without going through RUN.

;;; Code:

(in-package :true.api)

(declaim (optimize (speed 3) (safety 1)))

;; &optional says these return exactly one value.  Without it the types allow
;; further values, so callers could not rely on there being just one.
(declaim
 (ftype (function (keyword) (values (integer 0 1) &optional)) mode-exit-status)
 (ftype (function (keyword) (values simple-string &optional))
        mode-program-name)
 (ftype (function (list) (values keyword &optional)) classify-args))

;;; GNU true.c: #define EXIT_STATUS (true_mode != TRUE_TRUE) #define
;;;              PROGRAM_NAME (true_mode == TRUE_TRUE ? "true" : "false")
(defconstant +true-status+  0)
(defconstant +false-status+ 1)

(defun mode-exit-status (mode)
  "Return the exit status for MODE without running the program."
  (ecase mode
    (:true  +true-status+)
    (:false +false-status+)))

(defun mode-program-name (mode)
  "Return the canonical program name for MODE."
  (ecase mode
    (:true  "true")
    (:false "false")))

(defun classify-args (args)
  "Classify the command-line arguments after argv[0].

   Mirrors true.c's `if (argc == 2)' guard: --help / --version are
   recognised only when they are the SOLE argument. Any other invocation
   (zero args, or more than one argument, or a different single token)
   yields :EXIT.

   Returns one of :HELP, :VERSION, :EXIT."
  ;; String comparisons against "--help"/"--version" may dispatch on general
  ;; STRING.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (and args (null (cdr args)))
      (let ((arg (first args)))
        (cond
          ((not (stringp arg))       :exit)
          ((string= arg "--help")    :help)
          ((string= arg "--version") :version)
          (t                         :exit)))
      :exit))

;;; api.cl ends here

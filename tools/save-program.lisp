;;;; save-program.lisp -- load compiled files and save them as an executable.
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; build-program.lisp runs this in a Lisp that has never loaded ASDF.

;; An SBCL built with sb-fasteval interprets source files which it loads, and
;; the functions below are saved into the program, so they have to be compiled.
(setf sb-ext:*evaluator-mode* :compile)

(defun run-program-entry (function)
  "Run FUNCTION as the program and exit.
A serious condition that nothing handles exits with status 99, which is what
an executable made by asdf:make does."
  (handler-bind
      ((serious-condition
         (lambda (condition)
           (ignore-errors
            (format *error-output* "~&Fatal condition:~%~a~%" condition)
            (sb-debug:print-backtrace :stream *error-output*)
            (finish-output *error-output*))
           (sb-ext:exit :code 99))))
    (sb-ext:exit :code (if (funcall function) 0 1))))

(defun load-step (step)
  "Load one STEP: a keyword naming an SBCL module, or a compiled file."
  (if (keywordp step)
      (require step)
      (load step)))

(defun skip-finalizer-thread ()
  "Have the saved program start without a finalizer thread, if SBCL can."
  ;; It saves about 0.1 ms.  Finalizers and after-GC hooks then don't run, so a
  ;; program has to free what it allocates outside the Lisp heap itself.
  (let ((variable (find-symbol "*START-FINALIZER-THREAD*" "SB-IMPL")))
    (when variable
      (setf (symbol-value variable) nil))))

(defun native-cpu-arguments ()
  "Return the arguments for SAVE-LISP-AND-DIE which NATIVE_CPU=1 asks for."
  ;; The program keeps the routines chosen for the CPU it is built on, so it
  ;; starts a little faster, but it may not run on an older one.
  (when (equal (sb-ext:posix-getenv "NATIVE_CPU") "1")
    (unless (find-symbol "*NATIVE-CPU*" "SB-VM")
      (error "NATIVE_CPU=1 needs sbcl-512."))
    '(:native-cpu t)))

(defun code-order-arguments (entry)
  "Return the arguments for SAVE-LISP-AND-DIE which place first the functions
in the :CODE-ORDER property of the symbol ENTRY."
  ;; sbcl-512 orders the code this way.  Stock SBCL ignores the argument.
  (let ((functions (get entry :code-order)))
    (when functions
      (list :root-structures functions))))

(defun save-program (plan)
  "Load the steps in PLAN and save the executable it describes.
PLAN is a list of the output file, the name of the function to call, and the
steps that load the program."
  (destructuring-bind (output entry steps) plan
    (mapc #'load-step steps)
    (skip-finalizer-thread)
    (let* ((symbol (read-from-string entry))
           (function (fdefinition symbol)))
      (apply #'sb-ext:save-lisp-and-die
             output
             :executable t
             :save-runtime-options t
             :toplevel (lambda () (run-program-entry function))
             (append (code-order-arguments symbol)
                     (native-cpu-arguments))))))

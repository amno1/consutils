;;;; build-program.lisp -- compile a program with ASDF and save it without ASDF.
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

;;; asdf:make saves the same image that compiled the program, so ASDF and UIOP
;;; end up in the executable.  The Lisp that loads this file only compiles.  It
;;; then starts a second Lisp, without ASDF, which loads the compiled files and
;;; saves them with save-program.lisp.

(require :asdf)

(defparameter *save-script*
  (merge-pathnames "save-program.lisp" *load-truename*)
  "The file the second Lisp loads in order to save the executable.")

(defun module-names (system)
  "Return the SBCL modules that SYSTEM, or a system it uses, depends on."
  ;; asdf:required-components leaves these out, so walk the dependencies.
  (let ((seen '())
        (names '()))
    (labels ((visit (system)
               (unless (member system seen)
                 (push system seen)
                 (if (typep system 'asdf:require-system)
                     (push (asdf:component-name system) names)
                     (dolist (spec (asdf:system-depends-on system))
                       (visit (asdf/find-component:resolve-dependency-spec
                               system spec)))))))
      (visit system))
    (nreverse names)))

(defun load-steps (system)
  "Return the steps that load SYSTEM into a Lisp without ASDF, in load order.
A step is a keyword naming an SBCL module, or the name of a compiled file."
  (append
   (loop for name in (module-names system)
         collect (intern (string-upcase name) :keyword))
   (loop for part in (asdf:required-components
                      system :other-systems t
                             :goal-operation 'asdf:load-op
                             :keep-operation 'asdf:load-op)
         when (typep part 'asdf:cl-source-file)
           collect (namestring (asdf:output-file 'asdf:compile-op part)))))

(defun saver-arguments ()
  "Return the command line of the Lisp that saves the executable.
It gets the same core and heap size as this one, and room for 1024
thread-local symbols."
  (list "--core" (sb-ext:native-namestring sb-ext:*core-pathname*)
        "--dynamic-space-size"
        (format nil "~dKB" (floor (sb-ext:dynamic-space-size) 1024))
        ;; Every thread fills its whole thread-local area when it starts, so
        ;; a smaller area starts faster.  The executable keeps this limit.
        "--tls-limit" "1024"
        "--noinform" "--no-userinit" "--non-interactive"
        "--load" (sb-ext:native-namestring *save-script*)
        "--eval" "(save-program (read))"))

(defun run-saver (plan)
  "Run the second Lisp on PLAN, and exit with an error if it fails.
PLAN is the list that `save-program' takes."
  (let* ((text (with-standard-io-syntax (prin1-to-string plan)))
         (process (sb-ext:run-program
                   sb-ext:*runtime-pathname* (saver-arguments)
                   :input (make-string-input-stream text)
                   :output *standard-output*
                   :error *error-output*)))
    (unless (eql (sb-ext:process-exit-code process) 0)
      (sb-ext:exit :code 1))))

(defun build-program (name &key quicklisp)
  "Build the executable of the system NAME, defined in the current directory.
The system's :build-pathname and :entry-point say what to write and to call.
QUICKLISP true means load Quicklisp first, if it is installed."
  (let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
    (when (and quicklisp (probe-file setup))
      (load setup)))
  (push (uiop:getcwd) asdf:*central-registry*)
  (asdf:load-system name)
  (let* ((system (asdf:find-system name))
         (output (asdf:output-file 'asdf:program-op system)))
    (ensure-directories-exist output)
    (run-saver (list (sb-ext:native-namestring output)
                     (asdf/system:component-entry-point system)
                     (load-steps system)))))

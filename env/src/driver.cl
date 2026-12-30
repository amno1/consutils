;;; driver.cl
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

;;; Driver for env: builds the modified environment, prints it when no COMMAND
;;; is given, or applies signals/chdir/argv0 and execvp's COMMAND.

;;; Code:

(in-package #:env.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %listing-style (config out-fd program-p)
  "Return how to quote the entries that env prints, or NIL to print them as
they are."
  ;; The style is a keyword or NIL.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((style (env-config-quoting-style config)))
    (cond ((not program-p) (listing-quoting-style style out-fd))
          ((eq style :literal) nil)
          (t style))))

(defun %merge-env0 (environment file)
  "Return ENVIRONMENT with the entries read from FILE set or added."
  ;; The environment is a list of strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((sentinel (list nil))
         (tail sentinel)
         (first-cell (make-hash-table :test #'equal)))
    (dolist (e environment)
      (let ((cell (list e))
            (eq (position #\= e)))
        (setf (cdr tail) cell
              tail cell)
        (when eq
          (let ((name (subseq e 0 eq)))
            (unless (gethash name first-cell)
              (setf (gethash name first-cell) cell))))))
    (dolist (entry (read-env0-file file) (cdr sentinel))
      (let ((eq (position #\= entry)))
        (cond (eq
               (vmsg "setting:   ~a~%" (quote-arg entry))
               (let* ((name (subseq entry 0 eq))
                      (cell (gethash name first-cell)))
                 (if cell
                     (setf (car cell) entry)
                     (let ((new-cell (list entry)))
                       (setf (cdr tail) new-cell
                             tail new-cell
                             (gethash name first-cell) new-cell)))))
              (t
               (vmsg "adding:    ~a~%" (quote-arg entry))
               (let ((new-cell (list entry)))
                 (setf (cdr tail) new-cell
                       tail new-cell))))))))

(defun %starting-environment (config environment)
  "Return the environment CONFIG starts from, before it is edited."
  (let ((ignore-p (env-config-ignore-environment config))
        (file (env-config-env0-from config)))
    (when ignore-p
      (vmsg "clearing environment~%"))
    (cond ((and ignore-p file) (%merge-env0 nil file))
          (ignore-p nil)
          (file (%merge-env0 environment file))
          (t (copy-list environment)))))

(defun %build-environment (config environment)
  "Return the environment CONFIG asks for, starting from ENVIRONMENT."
  ;; The environment is a list of strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((current (%starting-environment config environment)))
    (when (or (not (env-config-ignore-environment config))
              (env-config-env0-from config))
      (dolist (name (env-config-unset-vars config))
        (vmsg "unsetting: ~a~%" (quote-arg name))
        (setf current (env-vector-unset current name))))
    (dolist (assignment (env-config-assignments config) current)
      (vmsg "setting:   ~a~%" (quote-arg assignment))
      (setf current (env-vector-set current assignment)))))

(defun %option-conflict (config program-p)
  "Return what is wrong with the options of CONFIG, or NIL."
  (cond ((and (env-config-null-terminate config) program-p)
         "cannot specify --null (-0) with command")
        (program-p nil)
        ((env-config-chdir config) "must specify command with --chdir (-C)")
        ((env-config-argv0 config) "must specify command with --argv0 (-a)")))

(defun %flush-env (out-fd)
  "Flush *OUT* to OUT-FD; return T on success or diagnose and return NIL."
  (declare (type (signed-byte 32) out-fd))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((err (flush-output-buffer out-fd)))
    (when err
      (diag-errno err "write error")
      (return-from %flush-env nil))
    t))

(defun %print-environment (config environment style out-fd)
  "Write ENVIRONMENT to OUT-FD, quoted in STYLE if there is one; return the
exit status."
  ;; Entries are strings of any length, and the errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((*out* (make-array 4096 :element-type '(unsigned-byte 8)
                                :adjustable t :fill-pointer 0))
        (end (if (env-config-null-terminate config) 0 10)))
    (dolist (entry environment)
      (let ((octets (system-octets entry)))
        (out-octets (if style
                        (string-bytes (format-entry octets style))
                        octets)))
      (out-byte end)
      (when (>= (length *out*) 32768)
        (unless (%flush-env out-fd)
          (return-from %print-environment +exit-canceled+))))
    (if (%flush-env out-fd) 0 +exit-canceled+)))

(defun %prepare-signals (config)
  "Set up the signals as CONFIG asks; return what to do just before exec."
  (let ((deferred (reset-signal-handlers (env-config-signal-modes config))))
    (when (env-config-sig-mask-changed config)
      (apply-signal-mask (env-config-block-signals config)
                         (env-config-unblock-signals config)))
    (when (env-config-list-signal-handling config)
      (list-signal-handling))
    deferred))

(defun %change-directory (dir)
  "Change to DIR if there is one; diagnose and return false on failure."
  (or (null dir)
      (progn
        (vmsg "change dir: ~a~%" (quote-arg dir))
        (handler-case (progn (sb-posix:chdir dir) t)
          (sb-posix:syscall-error (e)
            (diag-errno (sb-posix:syscall-errno e)
                        "cannot change directory to ~a" (quoteaf-arg dir))
            nil)))))

(defun %command-arguments (config)
  "Return the arguments to run the command of CONFIG with, its name first."
  (let ((command (env-config-command config))
        (argv0 (env-config-argv0 config)))
    (cond (argv0 (vmsg "argv0:     ~a~%" (quote-arg argv0))
                 (cons argv0 (rest command)))
          (t command))))

(defun %trace-execution (program arguments)
  "Print next argument to process. Only when debugging."
  (when *dev-debug*
    (vmsg "executing: ~a~%" (quote-arg program))
    (loop for argument in arguments
          for index of-type fixnum from 0
          do (vmsg "   arg[~d]= ~a~%" index (quote-arg argument)))))

(defun %exec-failure (program err)
  "Diagnose that PROGRAM could not be run; return the exit status."
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((status (if (= err sb-posix:enoent)
                    +exit-enoent+
                    +exit-cannot-invoke+)))
    (diag-errno err "~a" (quote-arg program))
    (when (and (= status +exit-enoent+)
               (some (lambda (c) (whitespace-char-p c :ascii)) program))
      (diag "use -[v]S to pass options in shebang lines"))
    status))

(defun %run-command (config environment)
  "Execute the command of CONFIG in ENVIRONMENT; return if that fails."
  ;; The status is not typed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; The signals changed here may be ones SBCL collects garbage with, so no
  ;; other thread is left and nothing is collected until the exec.
  (stop-finalizer-thread)
  (sb-sys:without-gcing
    (let ((deferred (%prepare-signals config)))
      (if (not (%change-directory (env-config-chdir config)))
          +exit-canceled+
          (let ((program (first (env-config-command config)))
                (arguments (%command-arguments config)))
            (%trace-execution program arguments)
            (%exec-failure program
                           (exec-with-env program arguments environment
                                          deferred)))))))

(defun run (config &key (environment (sb-ext:posix-environ)) (out-fd 1))
  "Execute env according to CONFIG. Returns exit status on failure or when
   printing environment (no COMMAND)."
  (let* ((program-p (not (null (env-config-command config))))
         (style (%listing-style config out-fd program-p))
         (environment (%build-environment config environment))
         (conflict (%option-conflict config program-p)))
    (cond (conflict (program-usage-failure "~a" conflict))
          (program-p (%run-command config environment))
          (t (%print-environment config environment style out-fd)))))

;;; driver.cl ends here

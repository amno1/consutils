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

;;; Driver for nohup: TTY redirections, nohup.out setup, SIGHUP ignore, and
;;; exec.

;;; Code:

(in-package #:nohup.driver)

(defun %ignore-input (redirecting-stdout redirecting-stderr)
  "Make standard input unreadable.

Returns false if that fails, and true if saying so could not be written."
  (multiple-value-bind (fd err) (fd-reopen 0 "/dev/null" sb-posix:o-wronly 0)
    (cond ((< fd 0)
           (diag-errno err "failed to render standard input unusable")
           (values nil nil))
          ((and (not redirecting-stdout) (not redirecting-stderr))
           (values t (diag "ignoring input")))
          (t (values t nil)))))

(defun %redirect-to-file (redirecting-stdout ignoring-input)
  "Open nohup.out and say so.

Returns its descriptor, or NIL if there is none, and true if the message could
not be written."
  (multiple-value-bind (fd file err1 err2 in-home)
      (open-nohup-out redirecting-stdout (%getenv "HOME"))
    (cond ((< fd 0)
           (diag-errno err1 "failed to open ~a" (quoteaf-arg file))
           (when in-home
             (diag-errno err2 "failed to open ~a" (quoteaf-arg in-home)))
           (values nil nil))
          (t (values fd (diag (if ignoring-input
                                  "ignoring input and appending output to ~a"
                                  "appending output to ~a")
                              (quoteaf-arg file)))))))

(defun %redirect-stderr (out-fd redirecting-stdout stdout-is-closed
                         ignoring-input)
  "Point standard error at OUT-FD.

Returns a copy of the old standard error (or -1), whether that worked, and true
if a message could not be written."
  (let* ((saved (handler-case (sb-posix:fcntl 2 +f-dupfd-cloexec+ 3)
                  (sb-posix:syscall-error () -1)))
         (write-failed
           (unless (or redirecting-stdout stdout-is-closed)
             (diag (if ignoring-input
                       "ignoring input and redirecting standard error to ~
                        standard output"
                       "redirecting standard error to standard output")))))
    (cond ((< (%dup2 out-fd 2) 0)
           (diag-errno (errno) "failed to redirect standard error")
           (when (>= saved 0)
             (%close saved))
           (values -1 nil write-failed))
          (t (values saved t write-failed)))))

(defun %execute (command saved-stderr-fd)
  "Run COMMAND; if that fails say why and return the exit status."
  (let ((err (exec-command command)))
    (when (and (>= saved-stderr-fd 0)
               (or (= saved-stderr-fd 2)
                   (= (%dup2 saved-stderr-fd 2) 2)))
      (diag-errno err "failed to run command ~a"
                  (quoteaf-arg (first command))))
    (when (and (>= saved-stderr-fd 0) (/= saved-stderr-fd 2))
      (%close saved-stderr-fd))
    (if (= err sb-posix:enoent) +exit-enoent+ +exit-cannot-invoke+)))

(defun %redirect-and-execute (config ignoring-input redirecting-stdout
                              stdout-is-closed redirecting-stderr
                              input-warning-failed)
  "Redirect the outputs as needed and execute the command of CONFIG."
  (let ((fail-code (nohup-config-internal-failure-code config))
        (write-failed input-warning-failed)
        (out-fd 1)
        (saved-stderr-fd 2))
    (when (or redirecting-stdout (and redirecting-stderr stdout-is-closed))
      (multiple-value-bind (fd failed)
          (%redirect-to-file redirecting-stdout ignoring-input)
        (unless fd
          (return-from %redirect-and-execute fail-code))
        (setf out-fd fd)
        (when failed
          (setf write-failed t))))
    (when redirecting-stderr
      (multiple-value-bind (saved ok failed)
          (%redirect-stderr out-fd redirecting-stdout stdout-is-closed
                            ignoring-input)
        (when failed
          (setf write-failed t))
        (unless ok
          (when stdout-is-closed
            (%close out-fd))
          (return-from %redirect-and-execute fail-code))
        (setf saved-stderr-fd saved)
        (when stdout-is-closed
          (%close out-fd))))
    (cond (write-failed
           (when (and (>= saved-stderr-fd 0) (/= saved-stderr-fd 2))
             (%close saved-stderr-fd))
           fail-code)
          (t
           (%execute (nohup-config-command config) saved-stderr-fd)))))

(defun run (config)
  "Configure stdin/stdout/stderr for nohup and execute COMMAND."
  (let* ((ignoring-input (not (zerop (%isatty 0))))
         (redirecting-stdout (progn (clear-errno) (not (zerop (%isatty 1)))))
         (stdout-is-closed (and (not redirecting-stdout)
                                (= (errno) sb-posix:ebadf)))
         (redirecting-stderr (not (zerop (%isatty 2)))))
    (multiple-value-bind (ok write-failed)
        (if ignoring-input
            (%ignore-input redirecting-stdout redirecting-stderr)
            (values t nil))
      (if ok
          (%redirect-and-execute config ignoring-input redirecting-stdout
                                 stdout-is-closed redirecting-stderr
                                 write-failed)
          (nohup-config-internal-failure-code config)))))

;;; driver.cl ends here

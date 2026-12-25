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

;;; fd-reopen, nohup.out / $HOME/nohup.out opening, and SIGHUP-ignored execvp.

;;; Code:

(in-package :nohup.api)

(declaim (ftype (function ((signed-byte 32) string (signed-byte 32)
                           (signed-byte 32))
                          (values (signed-byte 32) (or null errno) &optional))
                fd-reopen)
         (ftype (function (list) (values errno &optional)) exec-command)
         (ftype (function (t (or null string))
                          (values (signed-byte 32) cstring (or null errno)
                                  (or null errno)
                                  (or null cstring) &optional))
                open-nohup-out))

(defun fd-reopen (desired-fd path flags mode)
  "Open PATH with FLAGS/MODE and dup2 onto DESIRED-FD if different.
Returns (values fd nil) or (values -1 errno)."
  (let ((fd (%open path flags mode)))
    (cond
      ((< fd 0) (values -1 (errno)))
      ((= fd desired-fd) (values fd nil))
      (t
       (let ((r (%dup2 fd desired-fd))
             (dup-err (errno)))
         (%close fd)
         (if (< r 0)
             (values -1 dup-err)
             (values desired-fd nil)))))))

(defun %concat-path (dir file)
  (with-cstrings (dir file)
    (let ((n (length dir)))
      (cond
        ((zerop n) file)
        ((char= (char dir (1- n)) #\/) (concatenate 'string dir file))
        (t (concatenate 'string dir "/" file))))))

(defun open-nohup-out (redirecting-stdout home-dir)
  "Open or fd-reopen nohup.out (or $HOME/nohup.out) with mode 0600 (umask 0).
Returns (values fd chosen-path err1 err2 in-home-path)."
  (let* ((file "nohup.out")
         (flags (logior sb-posix:o-creat sb-posix:o-wronly sb-posix:o-append))
         (mode #o600)
         (old-umask (sb-posix:umask 0)))
    (unwind-protect
         (flet ((try-open (path)
                  (if redirecting-stdout
                      (fd-reopen 1 path flags mode)
                      (let ((fd (%open path flags mode)))
                        (if (< fd 0)
                            (values -1 (errno))
                            (values fd nil))))))
           (multiple-value-bind (fd1 err1) (try-open file)
             (when (>= fd1 0)
               (return-from open-nohup-out (values fd1 file nil nil nil)))
             (if (and home-dir (plusp (length home-dir)))
                 (let ((in-home (%concat-path home-dir file)))
                   (multiple-value-bind (fd2 err2) (try-open in-home)
                     (if (>= fd2 0)
                         (values fd2 in-home nil nil nil)
                         (values -1 file err1 err2 in-home))))
                 (values -1 file err1 nil nil))))
      (sb-posix:umask old-umask))))

(defun exec-command (argv-list)
  "Ignore SIGHUP and execvp COMMAND with ARGV-LIST.  This returns only if that
fails, and then it returns the errno."
  (%signal sb-posix:sighup (sb-sys:int-sap 1))  ; SIG_IGN
  (conslib.common:exec-command argv-list))

(defstruct (plan (:copier nil))
  "What has to be redirected for one command, and where its output goes."
  ignoring-input
  redirecting-stdout
  stdout-closed
  redirecting-stderr
  need-output-file
  path1
  path2)

(defun %home-output-path (home-dir)
  "Return the path of nohup.out in HOME-DIR, or in $HOME when HOME-DIR is NIL.
Return NIL if there is no home directory."
  (let ((home (or home-dir (%getenv "HOME"))))
    (when (and home (plusp (length home)))
      (%concat-path home "nohup.out"))))

(defun %make-redirections (home-dir)
  "Look at which of the standard streams are terminals, and return the plan for
redirecting them."
  (let* ((input (not (zerop (%isatty 0))))
         (output (progn (clear-errno) (not (zerop (%isatty 1)))))
         (closed (and (not output) (= (errno) sb-posix:ebadf)))
         (errors (not (zerop (%isatty 2))))
         (need (or output (and errors closed))))
    (make-plan :ignoring-input input
               :redirecting-stdout output
               :stdout-closed closed
               :redirecting-stderr errors
               :need-output-file need
               :path1 (when need "nohup.out")
               :path2 (when need (%home-output-path home-dir)))))

(defun %output-file-flags (plan)
  "Return the spawn flags that send the streams of PLAN to nohup.out."
  (if (plan-need-output-file plan)
      (logior +spawn-open-nohup+
              (if (plan-redirecting-stdout plan) +spawn-nohup-dup-stdout+ 0)
              (if (plan-redirecting-stderr plan) +spawn-nohup-dup-stderr+ 0))
      0))

(defun %spawn-redirected (command plan environment reset-signals)
  "Spawn COMMAND with the redirections of PLAN, and return what SPAWN-PROCESS
returns."
  (spawn-process
   command
   :flags (logior +spawn-ignore-sighup+
                  (if reset-signals +spawn-reset-signals+ 0)
                  (if (plan-ignoring-input plan) +spawn-open-devnull+ 0)
                  (%output-file-flags plan))
   :fd-ops (when (and (plan-redirecting-stderr plan)
                      (not (plan-need-output-file plan)))
             '((1 . 2)))
   :devnull-path (when (plan-ignoring-input plan) "/dev/null")
   :nohup-path1 (plan-path1 plan)
   :nohup-path2 (plan-path2 plan)
   :environment environment
   :wait nil))

(defun %report-redirections (plan file-index)
  "Say what was redirected.  FILE-INDEX tells which of the two paths of PLAN
was opened, or is NIL if neither was."
  (cond
    ((and (plan-need-output-file plan) file-index)
     (diag (if (plan-ignoring-input plan)
               "ignoring input and appending output to ~a"
               "appending output to ~a")
           (quoteaf-arg (if (eql file-index 1)
                            (plan-path2 plan)
                            (plan-path1 plan)))))
    ((and (plan-redirecting-stderr plan)
          (not (plan-redirecting-stdout plan))
          (not (plan-stdout-closed plan)))
     (diag (if (plan-ignoring-input plan)
               "ignoring input and redirecting standard error to ~
                standard output"
               "redirecting standard error to standard output")))
    ((plan-ignoring-input plan)
     (diag "ignoring input"))))

(defun %report-spawn-failure (plan stage serr warnings name)
  "Report that the command NAME did not start.  STAGE and SERR say where the
spawn failed and with which errno, and WARNINGS are those of the spawn."
  (let ((first-errno (cdr (assoc :open warnings))))
    (case stage
      (:execve
       (diag-errno serr "failed to run command ~a" (quoteaf-arg name)))
      (:open
       (cond
         (first-errno
          (diag-errno first-errno "failed to open ~a"
                      (quoteaf-arg (plan-path1 plan)))
          (diag-errno serr "failed to open ~a"
                      (quoteaf-arg (plan-path2 plan))))
         (t
          (diag-errno serr "failed to open ~a"
                      (quoteaf-arg (plan-path1 plan))))))
      (:devnull
       (diag-errno serr "failed to render standard input unusable"))
      (t
       (diag-errno serr "failed to redirect for nohup (~a)" stage)))))

(defun %wait-for-command (pid name fail-code quiet)
  "Wait for the child PID that runs NAME, and return what SPAWN-NOHUP returns
when it is asked to wait."
  (multiple-value-bind (status sig werr) (wait-process pid)
    (let ((exit (or status (and sig (+ 128 sig)))))
      (cond
        ((and exit (null werr)) (values exit 0 nil))
        (t
         (unless quiet
           (if (eq sig :already-reaped)
               (diag "child ~d already reaped" pid)
               (diag-errno werr "cannot wait for ~a" (quoteaf-arg name))))
         (values nil fail-code werr))))))

(defun spawn-nohup (command &key home-dir environment (reset-signals t)
                                 (wait nil) quiet)
  "Spawn COMMAND in a child immune to SIGHUP, redirecting TTY stdin to
/dev/null and TTY stdout/stderr to nohup.out (or HOME-DIR/nohup.out) with
umask 0 used only for opening nohup.out and restored before execve, leaving
the current Lisp process's signal handlers, umask, and fds 0/1/2 untouched.

COMMAND must be a non-empty list of strings or octet vectors. ENOEXEC always
falls back to /bin/sh identically to execvp(3).
When WAIT is NIL (default), returns (VALUES PID 0 NIL) on spawn success or
\(VALUES NIL EXIT-CODE ERRNO) on spawn failure.
When WAIT is T, emits redirection diagnostics immediately before waiting, then
waits for the child and returns (VALUES STATUS 0 NIL) on completion, or
\(VALUES NIL EXIT-CODE ERRNO) if spawning or waiting fails."
  (assert (consp command) (command)
          "COMMAND must be a non-empty list of strings or octet vectors, got ~
           ~S"
          command)
  (let ((plan (%make-redirections home-dir))
        (fail-code (if (%getenv "POSIXLY_CORRECT")
                       +exit-enoent+
                       +exit-canceled+))
        (name (first command)))
    (multiple-value-bind (pid stage serr warnings)
        (%spawn-redirected command plan environment reset-signals)
      (unless quiet
        (when (or pid (eq stage :execve))
          (%report-redirections plan (cdr (assoc :nohup-file warnings))))
        (unless pid
          (%report-spawn-failure plan stage serr warnings name)))
      (cond
        ((and pid wait) (%wait-for-command pid name fail-code quiet))
        (pid (values pid 0 nil))
        ((not (eq stage :execve)) (values nil fail-code serr))
        ((eql serr sb-posix:enoent) (values nil +exit-enoent+ serr))
        (t (values nil +exit-cannot-invoke+ serr))))))

;;; api.cl ends here

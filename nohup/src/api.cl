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
  "Ignore SIGHUP and execvp COMMAND with ARGV-LIST. Only returns on failure
(errno)."
  (%signal sb-posix:sighup (sb-sys:int-sap 1))  ; SIG_IGN
  (consutils.common:exec-command argv-list))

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
          "COMMAND must be a non-empty list of strings or octet vectors, got ~S"
          command)
  (let* ((ignoring-input (not (zerop (%isatty 0))))
         (redirecting-stdout (progn (clear-errno) (not (zerop (%isatty 1)))))
         (stdout-is-closed (and (not redirecting-stdout)
                                (= (errno) sb-posix:ebadf)))
         (redirecting-stderr (not (zerop (%isatty 2))))
         (need-nohup-out (or redirecting-stdout
                             (and redirecting-stderr stdout-is-closed)))
         (flags (logior +spawn-ignore-sighup+
                        (if reset-signals +spawn-reset-signals+ 0)
                        (if ignoring-input +spawn-open-devnull+ 0)
                        (if need-nohup-out
                            (logior +spawn-open-nohup+
                                    (if redirecting-stdout
                                        +spawn-nohup-dup-stdout+ 0)
                                    (if redirecting-stderr
                                        +spawn-nohup-dup-stderr+ 0))
                            0)))
         (home (when need-nohup-out (or home-dir (%getenv "HOME"))))
         (path1 (when need-nohup-out "nohup.out"))
         (path2 (when (and need-nohup-out home (plusp (length home)))
                  (%concat-path home "nohup.out")))
         (fd-ops (when (and redirecting-stderr (not need-nohup-out))
                   '((1 . 2))))
         (fail-code (if (%getenv "POSIXLY_CORRECT")
                        +exit-enoent+
                        +exit-canceled+)))
    (multiple-value-bind (pid stage serr warnings)
        (spawn-process command
                       :flags flags
                       :fd-ops fd-ops
                       :devnull-path (when ignoring-input "/dev/null")
                       :nohup-path1 path1
                       :nohup-path2 path2
                       :environment environment
                       :wait nil)
      (let ((nohup-idx (cdr (assoc :nohup-file warnings)))
            (open-err1 (cdr (assoc :open warnings))))
        (unless quiet
          (when (or pid (eq stage :execve))
            (cond
              ((and need-nohup-out nohup-idx)
               (diag (if ignoring-input
                         "ignoring input and appending output to ~a"
                         "appending output to ~a")
                     (quoteaf-arg (if (eql nohup-idx 1) path2 path1))))
              ((and redirecting-stderr
                    (not redirecting-stdout)
                    (not stdout-is-closed))
               (diag (if ignoring-input
                         "ignoring input and redirecting standard error to ~
                          standard output"
                         "redirecting standard error to standard output")))
              (ignoring-input
               (diag "ignoring input"))))
          (when (null pid)
            (cond
              ((eq stage :execve)
               (diag-errno serr "failed to run command ~a"
                           (quoteaf-arg (first command))))
              ((eq stage :open)
               (cond
                 (open-err1
                  (diag-errno open-err1 "failed to open ~a"
                              (quoteaf-arg path1))
                  (diag-errno serr "failed to open ~a" (quoteaf-arg path2)))
                 (t
                  (diag-errno serr "failed to open ~a" (quoteaf-arg path1)))))
              ((eq stage :devnull)
               (diag-errno serr "failed to render standard input unusable"))
              (t
               (diag-errno serr "failed to redirect for nohup (~a)" stage)))))
        (cond
          ((null pid)
           (values nil
                   (if (eq stage :execve)
                       (if (eql serr sb-posix:enoent)
                           +exit-enoent+
                           +exit-cannot-invoke+)
                       fail-code)
                   serr))
          (wait
           (multiple-value-bind (status sig werr) (wait-process pid)
             (let ((exit (or status (and sig (+ 128 sig)))))
               (if (and exit (null werr))
                   (values exit 0 nil)
                   (progn
                     (unless quiet
                       (if (eq sig :already-reaped)
                           (diag "child ~d already reaped" pid)
                           (diag-errno werr "cannot wait for ~a"
                                       (quoteaf-arg (first command)))))
                     (values nil fail-code werr))))))
          (t
           (values pid 0 nil)))))))

;;; api.cl ends here

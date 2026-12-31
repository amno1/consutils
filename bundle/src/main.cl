;;; main.cl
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

;;; BusyBox / uutils-style multicall binary entry point for all built consutils
;;; programs. Dispatches via argv[0] basename (for symlinks/hardlinks) or via
;;; the first positional subcommand (`consutils <applet> [args...]`).

;;; Code:

(in-package #:consutils)

(declaim (optimize (speed 3) (safety 1)))

(defparameter *applets*
  (list
   (cons "["        #'lbracket.cli::main)
   (cons "arch"     #'arch.cli::main)
   (cons "base32"   #'base32.cli::main)
   (cons "base64"   #'base64.cli::main)
   (cons "basename" #'basename.cli::main)
   (cons "basenc"   #'basenc.cli::main)
   (cons "cat"      #'cat.cli::main)
   (cons "chroot"   #'chroot.cli::main)
   (cons "cut"      #'cut.cli::main)
   (cons "date"     #'date.cli::main)
   (cons "dirname"  #'dirname.cli::main)
   (cons "du"       #'du.cli::main)
   (cons "echo"     #'echo.cli::main)
   (cons "env"      #'env.cli::main)
   (cons "expr"     #'expr.cli::main)
   (cons "factor"   #'factor.cli::main)
   (cons "false"    #'false.cli::main)
   (cons "groups"   #'groups.cli::main)
   (cons "head"     #'head.cli::main)
   (cons "hostid"   #'hostid.cli::main)
   (cons "id"       #'id.cli::main)
   (cons "link"     #'link.cli::main)
   (cons "logname"  #'logname.cli::main)
   (cons "nice"     #'nice.cli::main)
   (cons "nl"       #'nl.cli::main)
   (cons "nohup"    #'nohup.cli::main)
   (cons "nproc"    #'nproc.cli::main)
   (cons "pathchk"  #'pathchk.cli::main)
   (cons "pinky"    #'pinky.cli::main)
   (cons "printenv" #'printenv.cli::main)
   (cons "printf"   #'printf.cli::main)
   (cons "pwd"      #'pwd.cli::main)
   (cons "readlink" #'readlink.cli::main)
   (cons "runcon"   #'runcon.cli::main)
   (cons "seq"      #'seq.cli::main)
   (cons "sleep"    #'sleep.cli::main)
   (cons "stat"     #'stat.cli::main)
   (cons "stdbuf"   #'stdbuf.cli::main)
   (cons "stty"     #'stty.cli::main)
   (cons "tac"      #'tac.cli::main)
   (cons "tail"     #'tail.cli::main)
   (cons "tee"      #'tee.cli::main)
   (cons "test"     #'lbracket.cli::main)
   (cons "timeout"  #'timeout.cli::main)
   (cons "true"     #'true.cli::main-true)
   (cons "tty"      #'tty.cli::main)
   (cons "uname"    #'uname.cli::main)
   (cons "unlink"   #'unlink.cli::main)
   (cons "uptime"   #'uptime.cli::main)
   (cons "users"    #'users.cli::main)
   (cons "wc"       #'wc.cli::main)
   (cons "who"      #'who.cli::main)
   (cons "whoami"   #'whoami.cli::main)
   (cons "yes"      #'yes.cli::main))
  "Alist mapping applet names to their CLI entry-point functions.")

(defun %print-usage (prog)
  (format t "Usage: ~a [FUNCTION [ARGUMENTS]...]~%~
             ~8Tor: FUNCTION [ARGUMENTS]... (via symlink)~%~%~
             Currently defined functions:~%~{  ~a~^, ~}~%"
          prog (mapcar #'car *applets*))
  (finish-output))

(defun main ()
  "Multicall dispatcher for consutils."
  (sb-ext:disable-debugger)
  (conslib.common:use-byte-error-output)
  (let* ((argv sb-ext:*posix-argv*)
         (argv0 (the string (or (first argv) "consutils")))
         (bname (conslib.common:program-basename argv0))
         (direct (assoc bname (the list *applets*) :test #'string=)))
    (when direct
      (funcall (the function (cdr direct)))
      (sb-ext:exit :code 0 :abort t))
    (let ((sub (and (second argv) (cstr (second argv)))))
      (cond
        ((or (null sub) (string= sub "--help") (string= sub "-h"))
         (%print-usage bname)
         (sb-ext:exit :code 0 :abort t))
        ((or (string= sub "--version") (string= sub "-V"))
         (format t "consutils (CL) 0.1.0~%")
         (finish-output)
         (sb-ext:exit :code 0 :abort t))
        ((string= sub "--list")
         (dolist (entry *applets*)
           (write-line (car entry)))
         (finish-output)
         (sb-ext:exit :code 0 :abort t))
        (t
         (let ((entry (assoc sub (the list *applets*) :test #'string=)))
           (unless entry
             (format *error-output* "~a: ~a: applet not found~%" bname sub)
             (finish-output *error-output*)
             (sb-ext:exit :code 127 :abort t))
           (setf sb-ext:*posix-argv* (rest argv))
           (funcall (the function (cdr entry)))
           (sb-ext:exit :code 0 :abort t)))))))

;;; main.cl ends here

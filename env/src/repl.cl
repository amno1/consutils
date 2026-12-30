;;; repl.cl -- env as Lisp functions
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

(in-package #:env.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %env-start (ignore-environment env0-from base)
  "Return the environment ENV starts from."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((and ignore-environment env0-from)
     (env.api:read-env0-file env0-from))
    (ignore-environment nil)
    (env0-from
     (let ((current (copy-list base))
           ;; Entries without `=' not yet appended, last first.
           (bare nil))
       (dolist (e (env.api:read-env0-file env0-from))
         (if (find #\= e)
             (setf current (env.api:env-vector-set
                            (nconc current (nreverse (shiftf bare nil))) e))
             (push e bare)))
       (nconc current (nreverse bare))))
    (t (copy-list base))))

(defun %env-print (environment style null stream)
  "Write ENVIRONMENT to STREAM, if any, quoted in STYLE."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when stream
    (let ((end (if null #\Nul #\Newline)))
      (dolist (entry environment)
        (write-string (if style
                          (conslib.lisp:quoted-text
                           entry (lambda (octets)
                                   (env.api:format-entry octets style)))
                          entry)
                      stream)
        (write-char end stream)))))

(defun env:env (&key command ignore-environment unset set chdir null argv0
                     quoting-style default-signal ignore-signal block-signal
                     list-signal-handling debug env0-from
                  (stream *standard-output*))
  "Report modified environment (when COMMAND is NIL) or execute COMMAND in a
forked child with modified environment, working directory, signal handling,
and argv[0]. Returns the resulting environment list (when COMMAND is NIL) or
child exit status (when COMMAND is provided)."
  (declare (ignore debug))
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((env.api:*exit-on-error* nil)
        (command (conslib.lisp:ensure-list command))
        (base (sb-ext:posix-environ)))
    (when (and null command)
      (error "env: cannot specify --null with command"))
    (when (and (or chdir argv0) (null command))
      (error "env: --chdir and --argv0 require a command"))
    (let ((environment (%env-start ignore-environment env0-from base)))
      (when (or (not ignore-environment) env0-from)
        (dolist (name (conslib.lisp:ensure-list unset))
          (setf environment (env.api:env-vector-unset environment name))))
      (dolist (assignment (conslib.lisp:ensure-list set))
        (setf environment (env.api:env-vector-set environment assignment)))
      (cond
        ((null command)
         (when list-signal-handling
           (env.api:list-signal-handling))
         (%env-print environment (conslib.lisp:quoting-style
                                  "env" quoting-style
                                  #'env.api:match-quoting-style) null
                     stream)
         environment)
        (t
         ;; Parsed here, so that a bad signal is the caller's error.
         (multiple-value-bind (dfl-mask ign-mask blk-mask)
             (env.api:env-signals->masks default-signal ignore-signal
                                         block-signal)
           (let ((conslib.common:*program-name* "env"))
             (multiple-value-bind (status code)
                 (env.api:spawn-env command
                                    :environment environment
                                    :argv0 argv0
                                    :chdir chdir
                                    :default-signals dfl-mask
                                    :ignore-signals ign-mask
                                    :block-signals blk-mask
                                    :list-signal-handling list-signal-handling
                                    :wait t)
               (or status code)))))))))

(defun env:env-string (&rest options &key command &allow-other-keys)
  "Return what ENV writes, as a string.

OPTIONS are the keyword arguments of ENV other than STREAM.  COMMAND cannot be
one of them, since what a command writes does not pass through Lisp."
  (when command
    (error "env-string: cannot collect what a command writes"))
  (with-output-to-string (out)
    (apply #'env:env :stream out options)))

;;; repl.cl ends here

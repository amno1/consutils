;;; cli-options.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; Argument parsing for who. Handles the full -abdlmpqrstuwHT cluster
;;; plus --lookup, --all, etc., and the "who am i" two-operand form.

;;; Code:

(in-package #:who.driver)

(declaim (optimize (speed 3) (safety 1)))


;;; Help / version

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [ FILE | ARG1 ARG2 ]~%"
          *invocation-name*)
  (format stream
          "Print information about users who are currently logged in.~%~%")
  (format stream "  -a, --all         same as -b -d --login -p -r -t -T -u~%")
  (format stream "  -b, --boot        time of last system boot~%")
  (format stream "  -d, --dead        print dead processes~%")
  (format stream "  -H, --heading     print line of column headings~%")
  (format stream "  -l, --login       print system login processes~%")
  (format stream
          "      --lookup      attempt to canonicalize hostnames via DNS~%")
  (format stream
          "  -m                only hostname and user associated with ~
           standard input~%")
  (format stream
          "  -p, --process     print active processes spawned by init~%")
  (format stream
          "  -q, --count       all login names and number of users logged ~
           on~%")
  (format stream "  -r, --runlevel    print current runlevel~%")
  (format stream
          "  -s, --short       print only name, line, and time (default)~%")
  (format stream "  -t, --time        print last system clock change~%")
  (format stream
          "  -T, -w, --mesg    add user's message status as +, - or ?~%")
  (format stream
          "  -u, --users       list users logged in, including idle time~%")
  (format stream "      --message     same as -T~%")
  (format stream "      --writable    same as -T~%")
  (format stream "      --help        display this help and exit~%")
  (format stream "      --version     output version information and exit~%~%")
  (format stream "If FILE is not specified, use ~a.  ~a as FILE is common.~%"
          +utmp-file+ +wtmp-file+)
  (format stream "If ARG1 ARG2 given, -m presumed: 'am i' or 'mom likes' are ~
           usual.
~%~?" *help-header* '("who")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "who"
                      "Joseph Arceneaux, David MacKenzie, and Michael Stone"
                      stream))

(defparameter *long-options*
  '(("all" #\a)
    ("boot" #\b)
    ("count" #\q)
    ("dead" #\d)
    ("heading" #\H)
    ("login" #\l)
    ("lookup" :lookup)
    ("message" #\T)
    ("mesg" #\T)
    ("process" #\p)
    ("runlevel" #\r)
    ("short" #\s)
    ("time" #\t)
    ("users" #\u)
    ("writable" #\T)
    ("help" :help)
    ("version" :version)))

(defun parse-cli-args (args)
  "Parse ARGS (list after argv[0]). Returns (VALUES CONFIG OPERANDS TERMINAL).
Operands are the positional arguments remaining after options; TERMINAL is
:HELP, :VERSION or NIL."
  (let* ((config (make-who-config))
         (assumptions t)
         (operands
           (with-cli-args (args :long *long-options*
                                :short "abdlmpqrstuwHT"
                                :equiv (lambda (a b)
                                         (eq (second a) (second b)))
                                :diag-long-arg-p t
                                :fail #'usage-failure
                                :key key)
             (t (case (apply-who-option config key)
                  (:assumptions-off (setf assumptions nil))
                  ((:help :version)
                   (return-from parse-cli-args (values config nil key))))))))
    (finish-who-config config assumptions)
    (values config operands)))

;;; cli-options.cl ends here

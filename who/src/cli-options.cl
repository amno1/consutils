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

(in-package :who)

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
          "  -m                only hostname and user associated with standard ~
           input~%")
  (format stream "  -p, --process     print active processes spawned by init~%")
  (format stream
          "  -q, --count       all login names and number of users logged on~%")
  (format stream "  -r, --runlevel    print current runlevel~%")
  (format stream
          "  -s, --short       print only name, line, and time (default)~%")
  (format stream "  -t, --time        print last system clock change~%")
  (format stream "  -T, -w, --mesg    add user's message status as +, - or ?~%")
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

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "who (CL consutils) ~a~%~a
Original coreutils version written by Joseph Arceneaux, David MacKenzie, and
Michael Stone.
" *version* *copyright-header*))


(defparameter *long-options*
  '(("all" #\a) ("boot" #\b) ("count" #\q) ("dead" #\d) ("heading" #\H)
    ("login" #\l) ("lookup" :lookup) ("message" #\T) ("mesg" #\T)
    ("process" #\p) ("runlevel" #\r) ("short" #\s) ("time" #\t)
    ("users" #\u) ("writable" #\T) ("help" :help) ("version" :version)))

;;; Option application

(defun %apply-option (config key)
  "Record option KEY in CONFIG; :ASSUMPTIONS-OFF when it picks what to list."
  (case key
    (#\a
     (setf (who-config-need-boottime config) t
           (who-config-need-deadprocs config) t
           (who-config-need-login config) t
           (who-config-need-initspawn config) t
           (who-config-need-runlevel config) t
           (who-config-need-clockchange config) t
           (who-config-need-users config) t
           (who-config-include-mesg config) t
           (who-config-include-idle config) t
           (who-config-include-exit config) t)
     :assumptions-off)
    (#\b (setf (who-config-need-boottime config) t) :assumptions-off)
    (#\d (setf (who-config-need-deadprocs config) t
               (who-config-include-idle config) t
               (who-config-include-exit config) t)
     :assumptions-off)
    (#\H (setf (who-config-include-heading config) t) :no-change)
    (#\l (setf (who-config-need-login config) t
               (who-config-include-idle config) t)
     :assumptions-off)
    (#\m (setf (who-config-my-line-only config) t) :no-change)
    (#\p (setf (who-config-need-initspawn config) t) :assumptions-off)
    (#\q (setf (who-config-short-list config) t) :no-change)
    (#\r (setf (who-config-need-runlevel config) t
               (who-config-include-idle config) t)
     :assumptions-off)
    (#\s (setf (who-config-short-output config) t) :no-change)
    (#\t (setf (who-config-need-clockchange config) t) :assumptions-off)
    ((#\T #\w) (setf (who-config-include-mesg config) t) :no-change)
    (#\u (setf (who-config-need-users config) t
               (who-config-include-idle config) t)
     :assumptions-off)
    (:lookup (setf (who-config-do-lookup config) t) :no-change)
    ;; Left to the caller, which prints and returns.
    ((:help :version) key)))

(defun %finish-config (config assumptions)
  "Fill in what follows from the options as a whole."
  ;; -a clears SHORT-OUTPUT; default from `assumptions' is users+short.
  (when assumptions
    (setf (who-config-need-users config) t
          (who-config-short-output config) t))

  ;; include_exit forces long output.
  (when (who-config-include-exit config)
    (setf (who-config-short-output config) nil))

  ;; Time-format selection.
  (if (hard-locale-time-p)
      (setf (who-config-time-format config) "%Y-%m-%d %H:%M"
            (who-config-time-format-width config) 16)
      (setf (who-config-time-format config) "%b %e %H:%M"
            (who-config-time-format-width config) 12)))

;;; Parser

(defun parse-cli-args (args)
  "Parse ARGS (list after argv[0]). Returns (VALUES CONFIG OPERANDS TERMINAL).
Operands are the positional arguments remaining after options; TERMINAL is
:HELP, :VERSION or NIL."
  (let* ((config (make-who-config))
         (assumptions t)
         (operands
           (with-cli-args (args :long *long-options*
                                :short "abdlmpqrstuwHT"
                                :equiv (lambda (a b) (eq (second a) (second b)))
                                :diag-long-arg-p t
                                :fail #'usage-failure
                                :key key)
             (t (case (%apply-option config key)
                  (:assumptions-off (setf assumptions nil))
                  ((:help :version)
                   (return-from parse-cli-args (values config nil key))))))))
    (%finish-config config assumptions)
    (values config operands)))

;;; cli-options.cl ends here

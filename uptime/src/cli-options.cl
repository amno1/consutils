;;; cli-options.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; Mirrors parse_gnu_standard_options_only (scan_all=true): --help /
;;; --version scanned until first non-option; unknown options fatal;
;;; everything after the first non-option becomes operand.

;;; Code:

(in-package :uptime)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]
Print the current time, the length of time the system has been up,
the number of users on the system, and the average number of jobs
in the run queue over the last 1, 5 and 15 minutes.  Processes in
an uninterruptible sleep state also contribute to the load average.
If FILE is not specified, use ~a.  ~a as FILE is common.

Mandatory arguments to long options are mandatory for short options too.
        --help     display this help and exit
        --version  output version information and exit
~%~?" *program-name* +utmp-file+ +wtmp-file+ *help-header* '("uptime")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "uptime (CL consutils) ~a~%~a
Original coreutils version written by Joseph Arceneaux, David MacKenzie, and
Kaveh Ghazi.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (the list after argv[0]).  Returns (VALUES OPERANDS TERMINAL),
where TERMINAL is :HELP, :VERSION or NIL."
  (parse-standard-args args))

;;; cli-options.cl ends here

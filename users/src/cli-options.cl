;;; cli-options.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Code:

(in-package :users)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]
Output who is currently logged in according to FILE.
If FILE is not specified, use ~a.  ~a as FILE is common.

Mandatory arguments to long options are mandatory for short options too.
        --help     display this help and exit
        --version  output version information and exit
~%~?" *program-name* +utmp-file+ +wtmp-file+ *help-header* '("users")))

(defparameter *version* "0.1.0")

(defun print-version (&optional (stream *standard-output*))
  (format stream "users (CL consutils) ~a~%~a
Original coreutils version written by Joseph Arceneaux and David MacKenzie.
" *version* *copyright-header*))

(defun parse-cli-args (args)
  "Parse ARGS (the list after argv[0]).  Returns (VALUES OPERANDS TERMINAL),
where TERMINAL is :HELP, :VERSION or NIL."
  (parse-standard-args args))

;;; cli-options.cl ends here

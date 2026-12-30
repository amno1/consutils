;;; cli-options.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Code:

(in-package #:users.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]
Output who is currently logged in according to FILE.
If FILE is not specified, use ~a.  ~a as FILE is common.

        --help     display this help and exit
        --version  output version information and exit
~%~?" *invocation-name* +utmp-file+ +wtmp-file+ *help-header* '("users")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "users" "Joseph Arceneaux and David MacKenzie" stream))

;;; cli-options.cl ends here

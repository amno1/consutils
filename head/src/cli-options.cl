;;; cli-options.cl -- the command line of head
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

;;; Commentary:

;;; The options, and the old form `head -5q', which is only understood as the
;;; first argument.

;;; Code:

(in-package :head)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (head-config (:copier nil))
  (files nil :type list)
  (count 10 :type fixnum)
  (lines t :type boolean)
  (delim 10 :type (unsigned-byte 8))
  (elide nil :type boolean)
  (headers :several))               ; :SEVERAL, :ALWAYS or :NEVER

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("bytes"               :required #\c)
    ("lines"               :required #\n)
    ("-presume-input-pipe" nil       :presume-pipe)
    ("quiet"               nil       #\q)
    ("silent"              nil       #\q)
    ("verbose"             nil       #\v)
    ("zero-terminated"     nil       #\z)
    ("help"                nil       :help)
    ("version"             nil       :version)))

(defparameter *short-options* "c:n:qvz0123456789")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]...
Print the first 10 lines of each FILE to standard output.
With more than one FILE, precede each with a header giving the file name.

With no FILE, or when FILE is -, read standard input.

Mandatory arguments to long options are mandatory for short options too.
  -c, --bytes=[-]NUM
         print the first NUM bytes of each file;
         with the leading '-', print all but the last NUM bytes of each file
  -n, --lines=[-]NUM
         print the first NUM lines instead of the first 10;
         with the leading '-', print all but the last NUM lines of each file
  -q, --quiet, --silent
         never print headers giving file names
  -v, --verbose
         always print headers giving file names
  -z, --zero-terminated
         line delimiter is NUL, not newline
      --help
         display this help and exit
      --version
         output version information and exit

NUM may have a multiplier suffix:
b 512, kB 1000, K 1024, MB 1000*1000, M 1024*1024,
GB 1000*1000*1000, G 1024*1024*1024, and so on for T, P, E, Z, Y, R, Q.
Binary prefixes can be used, too: KiB=K, MiB=M, and so on.
~%~?" *invocation-name* *help-header* '("head")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "head" "David MacKenzie and Jim Meyering" stream))

;;; cli-options.cl ends here

;;; cli-options.cl -- the command line of tail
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

;;; The options, and the old form `tail -5f', which is only understood when it
;;; is the only option and at most one file follows it.

;;; Code:

(in-package :tail.cli)

(declaim (optimize (speed 3) (safety 1)))

;; A double float is boxed when read through its accessor.
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(defstruct (tail-config (:copier nil))
  (files nil :type list)
  (count 10 :type index)
  (lines t :type boolean)
  (from-start nil :type boolean)
  (delim 10 :type (unsigned-byte 8))
  (follow nil :type (member nil :descriptor :name))
  (retry nil :type boolean)
  (headers :several :type (member :several :always :never))
  (sleep 1d0 :type double-float)
  (max-unchanged 5 :type index)
  (pids nil :type list)
  (debug nil :type boolean)
  (disable-inotify nil :type boolean))
(declaim (sb-ext:unmuffle-conditions sb-ext:compiler-note))

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("bytes"               :required #\c)
    ("debug"               nil       :debug)
    ("follow"              :optional :follow)
    ("lines"               :required #\n)
    ("max-unchanged-stats" :required :max-unchanged)
    ("-disable-inotify"    nil       :disable-inotify)
    ("pid"                 :required :pid)
    ("-presume-input-pipe" nil       :presume-pipe)
    ("quiet"               nil       #\q)
    ("retry"               nil       :retry)
    ("silent"              nil       #\q)
    ("sleep-interval"      :required #\s)
    ("verbose"             nil       #\v)
    ("zero-terminated"     nil       #\z)
    ("help"                nil       :help)
    ("version"             nil       :version)))

(defparameter *short-options* "c:n:fFqs:vz0123456789")

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: ~a [OPTION]... [FILE]...
Print the last 10 lines of each FILE to standard output.
With more than one FILE, precede each with a header giving the file name.

With no FILE, or when FILE is -, read standard input.

Mandatory arguments to long options are mandatory for short options too.
  -c, --bytes=[+]NUM
         output the last NUM bytes;
         or use -c +NUM to output starting with byte NUM of each file
      --debug
         indicate which --follow implementation is used
  -f, --follow[={name|descriptor}]
         output appended data as the file grows;
         an absent option argument means 'descriptor'
  -F
         same as --follow=name --retry
  -n, --lines=[+]NUM
         output the last NUM lines, instead of the last 10;
         or use -n +NUM to skip NUM-1 lines at the start
      --max-unchanged-stats=N
         with --follow=name, reopen a FILE which has not
         changed size after N (default 5) iterations
         to see if it has been unlinked or renamed
         (this is the usual case of rotated log files);
         with inotify, this option is rarely useful
      --pid=PID
         with -f, exit after PID no longer exists;
         can be repeated to watch multiple processes
  -q, --quiet, --silent
         never output headers giving file names
      --retry
         keep trying to open a file if it is inaccessible
  -s, --sleep-interval=N
         with -f, sleep for approximately N seconds
         (default 1.0) between iterations;
         with inotify and --pid=P,
         check process P at least once every N seconds
  -v, --verbose
         always output headers giving file names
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

With --follow (-f), tail defaults to following the file descriptor, which
means that even if a tail'ed file is renamed, tail will continue to track
its end.  This default behavior is not desirable when you really want to
track the actual name of the file, not the file descriptor (e.g., log
rotation).  Use --follow=name in that case.  That causes tail to track the
named file in a way that accommodates renaming, removal and creation.
~%~?" *invocation-name* *help-header* '("tail")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info
   "tail" "Paul Rubin, David MacKenzie, Ian Lance Taylor, and Jim Meyering"
   stream))



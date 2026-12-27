;;; benchmark.cl -- time head against GNU head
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

;;; Run it with
;;;
;;;   sbcl --script head/tests/bench/benchmark.cl [HEAD] [RUNS]
;;;
;;; HEAD is the program to time, ../bin/head by default, and RUNS is how often
;;; each command is run.  It makes a 256 MiB text file in a new directory
;;; under /tmp, runs each case with GNU head and with HEAD by turns, and prints
;;; the median times as a Markdown table.  Before a case is timed, the output
;;; of the two programs is compared.

;;; Code:

(require :sb-posix)

(defpackage #:head-benchmark
  (:use #:cl))

(in-package #:head-benchmark)

(defconstant +data-size+ (* 256 1024 1024))

(defparameter *gnu* "/usr/bin/head")

(defparameter *cases*
  ;; label, whether the input is a pipe, options
  '(("10 lines, file"     nil "")
    ("10 lines, pipe"     t   "")
    ("`-n 4000000`, file" nil "-n 4000000")
    ("`-n 4000000`, pipe" t   "-n 4000000")
    ("`-n -10`, file"     nil "-n -10")
    ("`-n -10`, pipe"     t   "-n -10")
    ("`-c 200M`, file"    nil "-c 200M")
    ("`-c 200M`, pipe"    t   "-c 200M")
    ("`-c -10`, file"     nil "-c -10")
    ("`-c -10`, pipe"     t   "-c -10")))

(defparameter *sinks*
  '(" > /dev/null" " > out" " | /usr/bin/cat > /dev/null")
  "Where the output of each case goes.")

(sb-alien:define-alien-routine "clock_gettime" sb-alien:int
  (clock sb-alien:int)
  (timespec (* (array sb-alien:long 2))))

(defun now ()
  "Return the nanoseconds of the monotonic clock."
  (sb-alien:with-alien ((ts (array sb-alien:long 2)))
    (clock-gettime 1 (sb-alien:addr ts))
    (+ (* (sb-alien:deref ts 0) 1000000000)
       (sb-alien:deref ts 1))))

(defun shell (command &optional output)
  "Run COMMAND in a shell, writing to OUTPUT, and fail if it does."
  (let ((process (sb-ext:run-program "/bin/sh" (list "-c" command)
                                     :output output)))
    (unless (zerop (sb-ext:process-exit-code process))
      (error "failed: ~a" command))))

(defun command (program pipe options)
  "Return the command that runs PROGRAM with OPTIONS on the data.
PIPE says to feed it through a pipe."
  (if pipe
      (format nil "/usr/bin/cat big | ~a ~a" program options)
      (format nil "~a ~a big" program options)))

(defun checksum (command)
  "Return the checksum of what COMMAND writes."
  (with-output-to-string (out)
    (shell (format nil "{ ~a; } | cksum" command) out)))

(defun milliseconds (command)
  "Return how long COMMAND takes."
  (let ((start (now)))
    (shell command)
    (/ (- (now) start) 1d6)))

(defun median (numbers)
  "Return the middle one of NUMBERS."
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(defun medians (one other runs)
  "Return the median times of the commands ONE and OTHER, each run RUNS times.
They take turns at going first."
  (loop with ones = '()
        with others = '()
        for i from 0 below runs
        do (if (evenp i)
               (progn (push (milliseconds one) ones)
                      (push (milliseconds other) others))
               (progn (push (milliseconds other) others)
                      (push (milliseconds one) ones)))
        finally (return (values (median ones) (median others)))))

(defun run-case (label pipe options program runs)
  "Time one case with every sink and print its row of the table."
  (loop with gnu = (command *gnu* pipe options)
        with ours = (command program pipe options)
        initially (unless (string= (checksum gnu) (checksum ours))
                    (error "the outputs differ: ~a" label))
                  (format t "| ~a |" label)
        for sink in *sinks*
        do (multiple-value-bind (theirs mine)
               (medians (concatenate 'string gnu sink)
                        (concatenate 'string ours sink)
                        runs)
             (format t " ~,1f / ~,1f |" theirs mine))
        finally (terpri)
                (finish-output)))

(defun run-all (program runs)
  "Print the whole table for PROGRAM."
  (format t "| Case, GNU / ours in ms | to `/dev/null` | to a file ~
             | to a pipe |~%|---|---|---|---|~%")
  (loop for (label pipe options) in *cases*
        do (run-case label pipe options program runs)))

(defun program-path (program)
  "Return the full name of PROGRAM, quoted for the shell.
Without PROGRAM it is the head that was built in this repository."
  (format nil "'~a'"
          (sb-ext:native-namestring
           (truename (or program
                         (merge-pathnames "../../../bin/head"
                                          *load-truename*))))))

(defun make-data ()
  "Write the text file that the cases read."
  (shell (format nil "yes 'a line of ordinary text, about sixty bytes long, ~
                      for head' | ~a -c ~d > big"
                 *gnu* +data-size+)))

(defun remove-data ()
  "Remove the current directory and the files made in it."
  (let ((dir (sb-posix:getcwd)))
    (shell "rm -f big out")
    (sb-posix:chdir "/")
    (sb-posix:rmdir dir)))

(defun main (&optional program (runs "11"))
  "Make the data, run the cases with PROGRAM RUNS times and remove the data."
  ;; Programs writing to a closed pipe should die quietly, as in a shell.
  (sb-sys:enable-interrupt sb-unix:sigpipe :default)
  (let ((path (program-path program)))
    (sb-posix:chdir (sb-posix:mkdtemp "/tmp/head-bench.XXXXXX"))
    (unwind-protect (progn (make-data)
                           (run-all path (parse-integer runs)))
      (remove-data))))

(apply #'main (rest sb-ext:*posix-argv*))

;;; benchmark.cl ends here

;;; bench3x3.lisp -- 3x3 timing of a program against GNU's, for head and tail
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

;;; A benchmark file loads this one and calls RUN with its cases.  Each case
;;; is timed with three sinks, in 3 sets of 3 runs.  The best run of each set
;;; is kept and the median of the three is reported.  The two programs take
;;; turns at going first, and their output is compared before they are timed.
;;;
;;; The data and a copy of our program are put in one directory on disk, and
;;; not in /tmp, where a program takes more page faults.

;;; Code:

(require :sb-posix)

(defpackage #:bench3x3
  (:use #:cl)
  (:export #:run))

(in-package #:bench3x3)

(defconstant +data-size+ (* 64 1024 1024))
(defconstant +sets+ 3)
(defconstant +runs+ 3)

;; The program that is timed, what feeds it and what reads it each get a core
;; of their own, the same ones for GNU and for us.
(defparameter *pin* "taskset -c 2")
(defparameter *feeder-pin* "taskset -c 3")
(defparameter *reader-pin* "taskset -c 4")

(defun sinks ()
  "Return where the output of each case goes, as shell text."
  (list " > /dev/null"
        " > out"
        (format nil " | ~a /usr/bin/cat > /dev/null" *reader-pin*)))

;;; Running commands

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

(defun shell-output (command)
  "Return what COMMAND writes, without the newline at the end."
  (string-right-trim '(#\Newline)
                     (with-output-to-string (out)
                       (shell command out))))

(defun command (program pipe options)
  "Return the command that runs PROGRAM with OPTIONS on the data.
PIPE says to feed it through a pipe."
  (if pipe
      (format nil "~a /usr/bin/cat big | ~a ~a ~a"
              *feeder-pin* *pin* program options)
      (format nil "~a ~a ~a big" *pin* program options)))

(defun checksum (command)
  "Return the checksum of what COMMAND writes."
  (shell-output (format nil "{ ~a; } | cksum" command)))

(defun milliseconds (command)
  "Return how long COMMAND takes."
  (let ((start (now)))
    (shell command)
    (/ (- (now) start) 1d6)))

;;; The 3x3 protocol

(defun median (numbers)
  "Return the middle one of NUMBERS."
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(defun spread (numbers)
  "Return how far apart NUMBERS are, in percent of their median."
  (* 100 (/ (- (reduce #'max numbers) (reduce #'min numbers))
            (median numbers))))

(defun best-of-set (one other set)
  "Return the best times of the commands ONE and OTHER in the set numbered SET."
  (loop with best-one = most-positive-double-float
        with best-other = most-positive-double-float
        for i below +runs+
        do (if (evenp (+ set i))
               (setf best-one (min best-one (milliseconds one))
                     best-other (min best-other (milliseconds other)))
               (setf best-other (min best-other (milliseconds other))
                     best-one (min best-one (milliseconds one))))
        finally (return (values best-one best-other))))

(defun measure (one other)
  "Time the commands ONE and OTHER.
Returns the median of the set bests of each, and the larger of their spreads."
  (loop with ones = '()
        with others = '()
        for set below +sets+
        do (multiple-value-bind (a b) (best-of-set one other set)
             (push a ones)
             (push b others))
        finally (return (values (median ones)
                                (median others)
                                (max (spread ones) (spread others))))))

;;; The table

(defun run-case (label pipe options gnu program)
  "Time one case with every sink and print its row.
Returns the ratios of the time of GNU to that of PROGRAM, one for each sink."
  (loop with theirs = (command gnu pipe options)
        with ours = (command program pipe options)
        with widest = 0
        initially (unless (string= (checksum theirs) (checksum ours))
                    (error "the outputs differ: ~a" label))
                  (format t "| ~a |" label)
        for sink in (sinks)
        collect (multiple-value-bind (a b spread)
                    (measure (concatenate 'string theirs sink)
                             (concatenate 'string ours sink))
                  (setf widest (max widest spread))
                  (format t " ~,1f / ~,1f = ~,2fx |" a b (/ a b))
                  (/ a b))
          into ratios
        finally (format t " ~d |~%" (round widest))
                (finish-output)
                (return ratios)))

(defun geomean (numbers)
  "Return the geometric mean of NUMBERS."
  (exp (/ (reduce #'+ numbers :key #'log) (length numbers))))

(defun run-table (cases gnu program)
  "Print the whole table for CASES, comparing GNU with PROGRAM."
  (format t "| Case, GNU / ours in ms = ratio | to `/dev/null` | to a file ~
             | to a pipe | spread% |~%|---|---|---|---|---|~%")
  (loop for (label pipe options) in cases
        collect (run-case label pipe options gnu program) into rows
        finally (format t "| geomean ratio |~{ ~,2fx |~} |~%"
                        (loop for i below (length (first rows))
                              collect (geomean (loop for row in rows
                                                     collect (nth i row)))))))

;;; What the numbers were measured on

(defun start-cost ()
  "Return the median time of running /usr/bin/true as a case runs a program."
  (loop with command = (format nil "~a /usr/bin/true > /dev/null" *pin*)
        repeat 15
        collect (milliseconds command) into times
        finally (return (median times))))

(defun print-conditions (gnu program)
  "Print the machine and the programs that the table below was measured on."
  (format t "~a~%" (shell-output (format nil "~a --version | head -n 1" gnu)))
  (format t "ours: ~a~%" program)
  (format t "CPU: ~a, Linux ~a~%"
          (shell-output "grep -m1 'model name' /proc/cpuinfo | cut -d: -f2")
          (shell-output "uname -r"))
  (format t "clock limit ~,1f GHz, governor ~a, on AC: ~a~%"
          (/ (parse-integer
              (shell-output
               "cat /sys/devices/system/cpu/cpu2/cpufreq/scaling_max_freq"))
             1d6)
          (shell-output
           "cat /sys/devices/system/cpu/cpu2/cpufreq/scaling_governor")
          (shell-output
           "grep -q 1 /sys/class/power_supply/A*/online && echo yes || echo no"))
  (format t "input ~d MiB; ~d sets of ~d runs, median of the set bests~%"
          (floor +data-size+ (* 1024 1024)) +sets+ +runs+)
  (format t "program pinned to core 2, feeder to 3, reader to 4~%")
  (format t "every time includes /bin/sh and taskset: /usr/bin/true takes ~
             ~,1f ms~%~%"
          (start-cost)))

;;; Setting up

(defun make-data ()
  "Write the text file that the cases read."
  (shell (format nil "yes 'a line of ordinary text, about sixty bytes long' ~
                      | /usr/bin/head -c ~d > big"
                 +data-size+)))

(defun install (program name)
  "Copy PROGRAM to NAME here, and read it into the page cache afresh."
  (shell (format nil "cp '~a' ~a && sync ~a && ~
                      dd if=~a iflag=nocache count=0 status=none && ~
                      cat ~a > /dev/null"
                 program name name name name)))

(defun call-in-bench-directory (name program function)
  "Call FUNCTION in a new directory on disk that holds the data and PROGRAM,
under the name NAME, and remove the directory afterwards."
  ;; The directory is new, so that only our own files are removed.
  (let ((dir (sb-posix:mkdtemp
              (format nil "~a.cache/bench3x3-XXXXXX"
                      (sb-ext:native-namestring (user-homedir-pathname)))))
        (old (sb-posix:getcwd)))
    (sb-posix:chdir dir)
    (unwind-protect
         (progn (make-data)
                (install program name)
                (funcall function))
      (shell (format nil "rm -f big out ~a" name))
      (sb-posix:chdir old)
      (sb-posix:rmdir dir))))

(defun run (name cases &key program output)
  "Time the program NAME in CASES against GNU's and print the results.

CASES is a list of a label, whether the input is a pipe, and the options.
PROGRAM is the file to time.  OUTPUT, if given, is a file that gets a copy of
what is printed."
  ;; Programs writing to a closed pipe should die quietly, as in a shell.
  (sb-sys:enable-interrupt sb-unix:sigpipe :default)
  (let ((gnu (format nil "/usr/bin/~a" name))
        (path (sb-ext:native-namestring (truename program)))
        (file (and output (sb-ext:native-namestring
                           (merge-pathnames output))))
        (text (make-string-output-stream)))
    (let ((*standard-output* (make-broadcast-stream *standard-output* text)))
      (call-in-bench-directory
       name path
       (lambda ()
         (print-conditions gnu path)
         (run-table cases gnu (format nil "./~a" name)))))
    (when file
      (with-open-file (out file :direction :output :if-exists :supersede)
        (write-string (get-output-stream-string text) out)))))

;;; bench3x3.lisp ends here

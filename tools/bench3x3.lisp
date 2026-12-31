;;; bench3x3.lisp -- 3x3 timing of a program against GNU's and others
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
;;; is kept and the median of the three is reported.  The programs take turns
;;; at going first, and their output is compared before they are timed.  A
;;; benchmark file can name other programs to time next to GNU's and ours.
;;;
;;; The data and a copy of our program are put in one directory on disk, and
;;; not in /tmp, where a program takes more page faults.

;;; Code:

(require :sb-posix)

(defpackage #:bench3x3
  (:use #:cl)
  (:export #:run))

(in-package #:bench3x3)

(defparameter *data-size* (* 64 1024 1024))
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

(defun best-of-set (commands set)
  "Return the best time of each of COMMANDS in the set numbered SET."
  (loop with count = (length commands)
        with best = (make-list count
                               :initial-element most-positive-double-float)
        for i below +runs+
        do (loop for k below count
                 for at = (mod (+ set i k) count)
                 do (setf (nth at best)
                          (min (nth at best)
                               (milliseconds (nth at commands)))))
        finally (return best)))

(defun measure (commands)
  "Time COMMANDS.
Returns the median of the set bests of each, and the largest of their spreads."
  (loop for set below +sets+
        collect (best-of-set commands set) into sets
        finally (let ((bests (apply #'mapcar #'list sets)))
                  (return (values (mapcar #'median bests)
                                  (reduce #'max (mapcar #'spread bests)))))))

;;; The table

(defun time-sink (commands sink)
  "Time COMMANDS with their output sent to SINK and print the table cell.
Returns the ratios of each time to the last one, and the largest spread."
  (multiple-value-bind (times spread)
      (measure (loop for command in commands
                     collect (concatenate 'string command sink)))
    (let* ((ours (first (last times)))
           (ratios (loop for time in (butlast times)
                         collect (/ time ours))))
      (format t "~{ ~,1f~^ /~} =~{ ~,2fx~^,~} |" times ratios)
      (values ratios spread))))

(defun check-outputs (label commands)
  "Compare what COMMANDS write.  The first is GNU's and the last is ours.
Ours has to match GNU's.  Returns LABEL, with a star if another one differs."
  (let ((sums (mapcar #'checksum commands)))
    (unless (string= (first sums) (first (last sums)))
      (error "the outputs differ: ~a" label))
    (if (every (lambda (sum) (string= sum (first sums))) sums)
        label
        (format nil "~a *" label))))

(defun run-case (label pipe options programs)
  "Time one case with every sink and print its row.
Returns, for each sink, the ratios of the time of each program to ours."
  (loop with commands = (loop for program in programs
                              collect (command program pipe options))
        with widest = 0
        initially (format t "| ~a |" (check-outputs label commands))
        for sink in (sinks)
        collect (multiple-value-bind (ratios spread)
                    (time-sink commands sink)
                  (setf widest (max widest spread))
                  ratios)
          into row
        finally (format t " ~d |~%" (round widest))
                (finish-output)
                (return row)))

(defun geomean (numbers)
  "Return the geometric mean of NUMBERS."
  (exp (/ (reduce #'+ numbers :key #'log) (length numbers))))

(defun print-geomeans (rows names)
  "Print for each of NAMES the geometric means of its ratios to ours."
  (loop for name in names
        for k from 0
        do (format t "| geomean ~a |~{ ~,2fx |~} |~%"
                   (if (rest names) (format nil "~a / ours" name) "ratio")
                   (loop for sink below (length (first rows))
                         collect (geomean
                                  (loop for row in rows
                                        collect (nth k (nth sink row))))))))

(defun run-table (cases programs names)
  "Print the whole table for CASES.

PROGRAMS are the files to run, GNU's first and ours last.
NAMES    are what all but ours are called in the table."
  (format t "| Case, ~{~a / ~}ours in ms = ratio~a | to `/dev/null` ~
             | to a file | to a pipe | spread% |~%|---|---|---|---|---|~%"
          names (if (rest names) "s to ours" ""))
  (loop for (label pipe options) in cases
        collect (run-case label pipe options programs) into rows
        finally (print-geomeans rows names)))

;;; What the numbers were measured on

(defun start-cost ()
  "Return the median time of running /usr/bin/true as a case runs a program."
  (loop with command = (format nil "~a /usr/bin/true > /dev/null" *pin*)
        repeat 15
        collect (milliseconds command) into times
        finally (return (median times))))

(defun version-line (program)
  "Return the first line that PROGRAM --version writes."
  (shell-output (format nil "~a --version 2>&1 | head -n 1" program)))

(defun print-conditions (gnu program others)
  "Print the machine and the programs that the table below was measured on.
OTHERS is a list of the name and the file of each other program."
  (format t "~a~%" (version-line gnu))
  (loop for (name file) in others
        do (format t "~a: ~a, ~a~%" name file (version-line file)))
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
          (floor *data-size* (* 1024 1024)) +sets+ +runs+)
  (format t "program pinned to core 2, feeder to 3, reader to 4~%")
  (format t "every time includes /bin/sh and taskset: /usr/bin/true takes ~
             ~,1f ms~%~%"
          (start-cost)))

;;; Setting up

(defun make-data (lines)
  "Write the text file that the cases read.
LINES is a shell command that writes the lines of the file without end."
  (shell (format nil "~a | /usr/bin/head -c ~d > big" lines *data-size*)))

(defun install (program name)
  "Copy PROGRAM to NAME here, and read it into the page cache afresh."
  (shell (format nil "cp '~a' ~a && sync ~a && ~
                      dd if=~a iflag=nocache count=0 status=none && ~
                      cat ~a > /dev/null"
                 program name name name name)))

(defun call-in-bench-directory (programs lines function)
  "Call FUNCTION in a new directory on disk that holds the data and PROGRAMS,
and remove the directory afterwards.

PROGRAMS is a list of the name to give each program there and its file.
LINES    is what MAKE-DATA takes."
  ;; The directory is new, so that only our own files are removed.
  (let ((dir (sb-posix:mkdtemp
              (format nil "~a.cache/bench3x3-XXXXXX"
                      (sb-ext:native-namestring (user-homedir-pathname)))))
        (old (sb-posix:getcwd)))
    (sb-posix:chdir dir)
    (unwind-protect
         (progn (make-data lines)
                (loop for (name file) in programs
                      do (install file name))
                (funcall function))
      (shell (format nil "rm -f big out~{ ~a~}" (mapcar #'first programs)))
      (sb-posix:chdir old)
      (sb-posix:rmdir dir))))

(defun native (file)
  "Return the full name of FILE, which has to exist."
  (sb-ext:native-namestring (truename file)))

(defparameter *lines*
  "yes 'a line of ordinary text, about sixty bytes long'"
  "The shell command that writes the input, unless a benchmark has its own.")

(defun run (name cases &key program output others (lines *lines*))
  "Time the program NAME in CASES against GNU's and print the results.

CASES   is a list of a label, whether the input is a pipe, and the options.
PROGRAM is the file to time.
OUTPUT  if given, is a file that gets a copy of what is printed.
OTHERS  is a list of the name and the file of more programs to time.
LINES   is a shell command that writes the lines of the input without end."
  ;; Programs writing to a closed pipe should die quietly, as in a shell.
  (sb-sys:enable-interrupt sb-unix:sigpipe :default)
  (let* ((gnu (format nil "/usr/bin/~a" name))
         (path (native program))
         (others (loop for (other file) in others
                       collect (list other (native file))))
         (file (and output (sb-ext:native-namestring
                            (merge-pathnames output))))
         (text (make-string-output-stream)))
    (let ((*standard-output* (make-broadcast-stream *standard-output* text)))
      (call-in-bench-directory
       (cons (list name path) others)
       lines
       (lambda ()
         (print-conditions gnu path others)
         (run-table cases
                    (append (list gnu)
                            (loop for (other) in others
                                  collect (format nil "./~a" other))
                            (list (format nil "./~a" name)))
                    (cons "GNU" (mapcar #'first others))))))
    (when file
      (with-open-file (out file :direction :output :if-exists :supersede)
        (write-string (get-output-stream-string text) out)))))

;;; bench3x3.lisp ends here

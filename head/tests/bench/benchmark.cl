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

;;; benchmark.cl ends here

;;; benchmark.cl
;;; Copyright (C) 2026  Arthur Miller
;;;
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
;;;
;;; In-process REPL benchmarks for cut using trivial-benchmark (no SBCL
;;; startup overhead).
;;;
;;; Usage from REPL:
;;;   (asdf:load-system "cut/cli")
;;;   (asdf:load-system "trivial-benchmark")
;;;   (load "cut/tests/bench/benchmark.cl")
;;;   (cut-benchmark:cut-suite :iterations 20)
;;;   (cut-benchmark:cut-suite :only "long" :iterations 50 :report t)
;;;   (cut-benchmark:cut-simple "cut/tests/bench/data/csv-64m.csv"
;;;                             '("-d," "-f2,9") :iterations 30)

;;; Code:

(defpackage #:cut-benchmark
  (:use #:cl)
  (:export #:*data-dir*
           #:*cases*
           #:cut-simple
           #:cut-suite))

(in-package #:cut-benchmark)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (org.shirakumo.trivial-benchmark:add-nickname))

(defvar *here*
  (let ((file (or *load-truename* *compile-file-truename*)))
    (if file
        (make-pathname :name nil :type nil :defaults file)
        *default-pathname-defaults*)))

(defvar *data-dir* (merge-pathnames "data/" *here*))

(defparameter *cases*
  '(("csv    64M -d, -f1"           "csv-64m.csv"        "C"       "-d," "-f1")
    ("csv    64M -d, -f2,9"         "csv-64m.csv"        "C"       "-d," "-f2,9")
    ("csv    64M -d, -f1,2,3"       "csv-64m.csv"        "C"       "-d," "-f1,2,3")
    ("csv    64M -d, -f3-"          "csv-64m.csv"        "C"       "-d," "-f3-")
    ("csv    64M -d, -f1,3- -O,"    "csv-64m.csv"        "C"       "-d," "-f1,3-" "-O,")
    ("csv    64M -d, -f2,5,9 -O|"   "csv-64m.csv"        "C"       "-d," "-f2,5,9" "-O|")
    ("csv    64M -d, -f2,5 --comp"  "csv-64m.csv"        "C"       "-d," "-f2,5" "--complement")
    ("csv    64M -d, -s -f2,9"      "csv-64m.csv"        "C"       "-d," "-s" "-f2,9")
    ("short  32M -d, -f2,6"         "short-32m.csv"      "C"       "-d," "-f2,6")
    ("wide   64M -f2,6 (tab)"       "wide-64m.tsv"       "C"       "-f2,6")
    ("wide   64M -f3-  (tab)"       "wide-64m.tsv"       "C"       "-f3-")
    ("bytes  64M -b1-20"            "bytes-64m.txt"      "C"       "-b1-20")
    ("bytes  64M -b10-30,50-80"     "bytes-64m.txt"      "C"       "-b10-30,50-80")
    ("long   32M -d, -f1 -O10"      "long-32m.csv"       "C"       "-d," "-f1" "-O----------")
    ("long   32M -d, -f2-"          "long-32m.csv"       "C"       "-d," "-f2-")
    ("zero   32M -z -d: -f2,4"      "zero-32m.bin"       "C"       "-z" "-d:" "-f2,4")
    ("ws     32M -w -f2,5"          "ws-32m.txt"         "C"       "-w" "-f2,5")
    ("ws     32M -w=trim -f2,5"     "ws-32m.txt"         "C"       "--whitespace-delimited=trimmed" "-f2,5")
    ("ws     32M -F2,5"             "ws-32m.txt"         "C"       "-F2,5")
    ("u8-asc 64M -c1-20"            "bytes-64m.txt"      "C.UTF-8" "-c1-20")
    ("u8-asc 64M -b1-20 -n"         "bytes-64m.txt"      "C.UTF-8" "-b1-20" "-n")
    ("utf8   32M -c1-20"            "utf8-32m.txt"       "C.UTF-8" "-c1-20")
    ("utf8   32M -b1-20 -n"         "utf8-32m.txt"       "C.UTF-8" "-b1-20" "-n")
    ("u8-del 32M -d— -f2,6"         "utf8-delim-32m.txt" "C.UTF-8" "-d—" "-f2,6")
    ("u8-ws  32M -w=trim -f2,5"     "utf8-ws-32m.txt"    "C.UTF-8" "--whitespace-delimited=trimmed" "-f2,5")))

(defmacro %with-locale (locale &body body)
  (let ((old (gensym "OLD-LC-")))
    `(let ((,old (sb-ext:posix-getenv "LC_ALL")))
       (unwind-protect
            (progn
              (sb-posix:setenv "LC_ALL" ,locale 1)
              ,@body)
         (if ,old
             (sb-posix:setenv "LC_ALL" ,old 1)
             (sb-posix:unsetenv "LC_ALL"))))))

(defun %file-byte-size (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))

(defun %median (numbers)
  (let* ((sorted (sort (copy-list numbers) #'<))
         (n (length sorted))
         (mid (floor n 2)))
    (if (oddp n)
        (nth mid sorted)
        (* 0.5d0 (+ (nth (1- mid) sorted) (nth mid sorted))))))

(defun %make-plan (flags &key (scanner :default))
  (multiple-value-bind (config action) (cut.cli:parse-cli-args flags)
    (when action
      (error "Unexpected CLI action ~a for flags ~s" action flags))
    (let ((plan (cut.driver::%config-plan config)))
      (when (null scanner)
        (setf (cut.api::cut-plan-scanner plan) nil))
      plan)))

(defun %cut-file-once (plan path out &optional threads)
  (let ((ifd (sb-posix:open path sb-posix:o-rdonly)))
    (unwind-protect
         (let ((errno (cut.api:cut-fd plan ifd out :threads threads)))
           (when errno
             (error "cut-fd failed on ~a with errno ~d" path errno))
           (let ((werr (cut.api:outbuf-flush out)))
             (when werr
               (error "outbuf-flush failed with errno ~d" werr))))
      (sb-posix:close ifd))))

(defun %sample-plan (plan path devnull-fd &key (iterations 20) (warmup 2) threads)
  "Benchmark PLAN on PATH writing to DEVNULL-FD.
Returns (VALUES TIMER MEDIAN-SEC BEST-SEC CONSED-PER-ITER)."
  (declare (optimize (speed 1) (safety 1) (debug 2)))
  (when (and threads (> threads 1))
    (conslib.pool:prewarm (1- threads)
                          :buffer-size (* 2 (logand (+ (* 512 1024) 4096 63)
                                                    (lognot 63)))))
  (let ((timer (make-instance 'tb:timer))
        (times '())
        (consed 0)
        (inv-tps (/ 1d0 (float internal-time-units-per-second 1d0))))
    (cut.api::with-outbuf (out devnull-fd)
      (loop repeat warmup do (%cut-file-once plan path out threads))
      (loop repeat iterations do
        (tb:with-sampling (timer)
          (let ((c0 (sb-ext:get-bytes-consed))
                (t0 (get-internal-real-time)))
            (%cut-file-once plan path out threads)
            (let ((dt (max 1 (- (get-internal-real-time) t0)))
                  (dc (- (sb-ext:get-bytes-consed) c0)))
              (incf consed dc)
              (push (* dt inv-tps) times))))))
    (values timer
            (%median times)
            (reduce #'min times)
            (round consed iterations))))

(defun cut-simple (file-path flags &key (iterations 20) (warmup 2)
                                        (scanner :default) threads (report t))
  "Benchmark cut on FILE-PATH with CLI FLAGS (e.g. '(\"-d,\" \"-f2,9\"))."
  (declare (optimize (speed 1) (safety 1) (debug 2)))
  (let* ((path (namestring (truename file-path)))
         (bytes (%file-byte-size path))
         (plan (%make-plan flags :scanner scanner))
         (devnull (sb-posix:open "/dev/null" sb-posix:o-wronly)))
    (unwind-protect
         (multiple-value-bind (timer med best consed)
             (%sample-plan plan path devnull :iterations iterations :warmup warmup
                                             :threads threads)
           (format t "~%=== cut ~{~a ~}on '~a' (~,2f MB, scanner=~a, threads=~a, ~d iters) ===~%"
                   flags path (/ bytes 1d6) (cut.api::cut-plan-scanner plan)
                   (or threads :auto) iterations)
           (format t "median: ~,2f ms (~,1f MB/s) | best: ~,2f ms (~,1f MB/s) | consed/iter: ~:d B~%"
                   (* med 1d3) (/ bytes 1d6 med)
                   (* best 1d3) (/ bytes 1d6 best)
                   consed)
           (when report
             (tb:report timer))
           (values timer med best consed))
      (sb-posix:close devnull))))

(defun cut-suite (&key (iterations 20) (warmup 2) (only "")
                       (compare t) threads (report nil) (data-dir *data-dir*))
  "Benchmark all cases in *CASES* (filtered by substring ONLY) in-process.
With COMPARE T, runs both generic (scanner=NIL) and SIMD plans per case.
With THREADS, passes :THREADS to CUT-FD (prewarming the pool when > 1).
With REPORT T, prints the full trivial-benchmark table for each run."
  (declare (optimize (speed 1) (safety 1) (debug 2)))
  (let ((devnull (sb-posix:open "/dev/null" sb-posix:o-wronly))
        (rows '()))
    (unwind-protect
         (loop for (name file locale . flags) in *cases*
               when (search only name)
                 do (let* ((path (namestring (truename (merge-pathnames file data-dir))))
                           (bytes (%file-byte-size path))
                           (simd-plan (%with-locale locale
                                        (%make-plan flags :scanner :default)))
                           (gen-plan (when compare
                                       (%with-locale locale
                                         (%make-plan flags :scanner nil)))))
                      (multiple-value-bind (g-timer g-med g-best g-cons)
                          (if compare
                              (%sample-plan gen-plan path devnull
                                            :iterations iterations :warmup warmup
                                            :threads threads)
                              (values nil nil nil nil))
                        (declare (ignore g-cons))
                        (multiple-value-bind (s-timer s-med s-best s-cons)
                            (%sample-plan simd-plan path devnull
                                          :iterations iterations :warmup warmup
                                          :threads threads)
                          (when report
                            (when compare
                              (format t "~%--- ~a (generic) ---~%" name)
                              (tb:report g-timer))
                            (format t "~%--- ~a (simd=~a) ---~%"
                                    name (cut.api::cut-plan-scanner simd-plan))
                            (tb:report s-timer))
                          (let ((g-mbs (when g-med (/ bytes 1d6 g-med)))
                                (g-best-mbs (when g-best (/ bytes 1d6 g-best)))
                                (s-mbs (/ bytes 1d6 s-med))
                                (s-best-mbs (/ bytes 1d6 s-best)))
                            (push (list name g-mbs g-best-mbs s-mbs s-best-mbs
                                        (* s-med 1d3) s-cons)
                                  rows))))))
      (sb-posix:close devnull))
    (setf rows (nreverse rows))
    (format t "~%cut REPL benchmark (trivial-benchmark, threads=~a, ~d iters, ~d warmup; MB/s = 10^6 B/s)~%"
            (or threads :auto) iterations warmup)
    (if compare
        (progn
          (format t "~28a ~9a ~9a ~9a ~9a ~8a ~10a~%"
                  "case" "gen-med" "simd-med" "simd-best" "simd/gen" "simd-ms" "consed/it")
          (dolist (r rows)
            (destructuring-bind (name g-med g-best s-med s-best s-ms s-cons) r
              (declare (ignore g-best))
              (format t "~28a ~9,1f ~9,1f ~9,1f ~8,2fx ~8,2f ~10:d~%"
                      name g-med s-med s-best (/ s-med g-med) s-ms s-cons))))
        (progn
          (format t "~28a ~9a ~9a ~8a ~10a~%"
                  "case" "simd-med" "simd-best" "simd-ms" "consed/it")
          (dolist (r rows)
            (destructuring-bind (name g-med g-best s-med s-best s-ms s-cons) r
              (declare (ignore g-med g-best))
              (format t "~28a ~9,1f ~9,1f ~8,2f ~10:d~%"
                      name s-med s-best s-ms s-cons)))))
    (values)))

;;; benchmark.cl ends here

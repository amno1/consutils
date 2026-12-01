;;; tools/bench-threshold.lisp
;;;
;;; Measures the single-threaded (linear) vs multi-threaded (MT) execution
;;; across various file sizes to determine the break-even threshold where
;;; parallel processing outweighs thread creation and synchronization costs.

(in-package :wc)

(defun %rule (char)
  "Print a line of 120 CHARs."
  (format t "~a~%" (make-string 120 :initial-element char)))

(defun %print-heading (base-file nthreads chunk-size)
  "Print what is measured and the column titles."
  (terpri)
  (%rule #\=)
  (format t
          " Benchmarking Linear vs MT Across File Sizes (AVX-512, ~d threads, ~
           ~d KB chunks)~%"
          nthreads (round chunk-size 1024))
  (format t " Base file: ~a~%" base-file)
  (%rule #\=)
  (format t " ~9a | ~22a | ~22a | ~22a | ~14a~%"
          "Size" "Linear (1 thread)" "MT Warm (pool ready)"
          "MT Cold (spawn pool)" "Speedup (Warm)")
  (%rule #\-))

(defun %write-slice (base-file path bytes)
  "Copy the first BYTES bytes of BASE-FILE to PATH."
  (with-open-file (in base-file :direction :input
                                :element-type '(unsigned-byte 8))
    (with-open-file (out path :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
      (loop with buffer = (make-array (min bytes (* 1024 1024))
                                      :element-type '(unsigned-byte 8))
            with remaining = bytes
            while (> remaining 0)
            for n = (read-sequence buffer in
                                   :end (min remaining (length buffer)))
            until (zerop n)
            do (write-sequence buffer out :end n)
               (decf remaining n)))))

(defmacro %seconds-per-run (runs &body body)
  "Run BODY RUNS times and return the seconds one run takes."
  (let ((start (gensym "START"))
        (count (gensym "COUNT")))
    `(let ((,count ,runs)
           (,start (get-internal-real-time)))
       (dotimes (i ,count)
         ,@body)
       (/ (- (get-internal-real-time) ,start)
          (* ,count 1.0 internal-time-units-per-second)))))

(defun %print-row (megabytes size linear warm cold)
  "Print the times for one file size."
  (flet ((rate (seconds)
           (/ (/ size 1e9) (max 1e-9 seconds))))
    (format t
            " ~6,2f MB | ~8,6f s (~5,1f GB/s) | ~8,6f s (~5,1f GB/s) | ~
             ~8,6f s (~5,1f GB/s) | ~5,2fx~%"
            megabytes linear (rate linear) warm (rate warm) cold (rate cold)
            (/ linear (max 1e-9 warm)))))

(defun %measure-file (megabytes fd nthreads chunk-size)
  "Time the ways of counting the file open on FD and print the row."
  (let* ((size (sb-posix:lseek fd 0 sb-posix:seek-end))
         (iters (max 5 (min 50 (floor 50000000 (max 1 size))))))
    (flet ((linear ()
             (sb-posix:lseek fd 0 sb-posix:seek-set)
             (process-fd-linear fd 7 :chars :avx512 chunk-size))
           (parallel ()
             (process-fd-mt fd size nthreads 7 :chars :avx512 chunk-size)))
      ;; Warm-up run
      (linear)
      (let ((single (%seconds-per-run iters (linear)))
            (warm (%seconds-per-run iters (parallel)))
            ;; the pool is torn down and rebuilt for every cold run
            (cold (%seconds-per-run (min 5 iters)
                    (shutdown-worker-pool)
                    (parallel))))
        (%print-row megabytes size single warm cold)))))

(defun run-threshold-benchmark (base-file &key (nthreads (min 8 (ncpus)))
                                            (chunk-size +default-chunk-size+))
  (%print-heading base-file nthreads chunk-size)
  ;; Pre-ensure worker pool exists for warm testing
  (ensure-worker-pool nthreads chunk-size)
  (dolist (megabytes '(0.25 0.5 1.0 2.0 4.0 6.0 8.0 12.0 16.0 24.0 32.0 64.0))
    (let ((path (format nil "/tmp/wc_bench_thresh_~a.tmp" megabytes)))
      (unwind-protect
           (progn
             ;; Create truncated temporary slice from base file
             (%write-slice base-file path (round (* megabytes 1024 1024)))
             (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
               (unwind-protect
                    (%measure-file megabytes fd nthreads chunk-size)
                 (sb-posix:close fd))))
        (when (probe-file path)
          (delete-file path)))))
  (%rule #\=)
  (terpri))

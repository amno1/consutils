;;;; basenc/tests/bench/bench-base58.lisp -- in-process Base58 microbenchmark.
;;;;
;;;; Measures cold (first call, including lazy powtab / mu-inv / NTT twiddle
;;;; setup) vs. warm steady-state throughput and allocation for encode-base58
;;;; and decode-base58 without SBCL startup overhead.
;;;;
;;;; Environment:
;;;;   ROUNDS   timed rounds per case (best kept, default: 5)
;;;;   MIN_MS   minimum milliseconds per timed round (default: 50)
;;;;   ONLY     optional substring filter on size label (e.g. "64KiB")
;;;;   PROFILE  when non-empty, prints sb-sprof flat report per case

(require :asdf)
(asdf:load-asd (merge-pathnames "../../basenc.asd" *load-truename*))
(let ((*error-output* (make-broadcast-stream))
      (*standard-output* (make-broadcast-stream)))
  (asdf:load-system :basenc/api))

(defvar *rounds* (parse-integer (or (sb-ext:posix-getenv "ROUNDS") "5")))
(defvar *min-ms* (parse-integer (or (sb-ext:posix-getenv "MIN_MS") "50")))
(defvar *only* (or (sb-ext:posix-getenv "ONLY") ""))
(defvar *profile* (let ((v (sb-ext:posix-getenv "PROFILE")))
                    (and v (plusp (length v)))))

(when *profile*
  (require :sb-sprof))

(defparameter *sizes*
  '(("64B"    64)
    ("1KiB"   1024)
    ("16KiB"  16384)
    ("64KiB"  65536)
    ("256KiB" 262144)))

(defun now ()
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ sec (/ usec 1d6))))

(defun random-bytes (n)
  (let ((v (make-array n :element-type '(unsigned-byte 8)))
        (state (sb-ext:seed-random-state 44)))
    (dotimes (i n v) (setf (aref v i) (random 256 state)))))

(defun time-case (label op bytes fn)
  (let* ((t0 (now))
         (res (funcall fn))
         (cold-s (- (now) t0))
         ;; Pick reps so each timed round runs for at least *min-ms*.
         (reps (max 1 (ceiling (/ *min-ms* 1d3) (max cold-s 1d-6))))
         (best-s most-positive-double-float)
         (best-consed 0))
    (dotimes (r *rounds*)
      (sb-ext:gc :full t)
      (let ((c0 (sb-ext:get-bytes-consed))
            (s0 (now)))
        (dotimes (i reps) (funcall fn))
        (let ((dt (/ (- (now) s0) reps))
              (consed (round (- (sb-ext:get-bytes-consed) c0) reps)))
          (when (< dt best-s)
            (setf best-s dt
                  best-consed consed)))))
    (format t "~8a ~6a ~9,3f ~9,3f ~9,2f ~10,1f ~6d~%"
            label op
            (* 1d3 cold-s)
            (* 1d3 best-s)
            (/ bytes 1d6 best-s)
            (/ best-consed 1024d0)
            reps)
    (finish-output)
    (when *profile*
      (format t "--- sb-sprof ~a ~a ---~%" label op)
      (let ((nreps (max reps 5)))
        (eval `(,(find-symbol "WITH-PROFILING" "SB-SPROF")
                (:max-samples 2000 :sample-interval 0.0005
                 :mode :cpu :report :flat)
                (dotimes (i ,nreps) (funcall ,fn))))))
    res))

(format t "Base58 in-process benchmark (impl=~(~a~), ifma=~a, dq=~a, rounds=~d)~%"
        basenc.api::+best-implementation+
        basenc.api::+has-avx512ifma+
        basenc.api::+has-avx512dq+
        *rounds*)
(format t "~8a ~6a ~9a ~9a ~9a ~10a ~6a~%"
        "size" "op" "cold(ms)" "warm(ms)" "warm MB/s" "KiB/iter" "reps")

(loop for (label n) in *sizes*
      when (search *only* label)
        do (let* ((raw (random-bytes n))
                  (enc (time-case label "encode" n
                                  (lambda () (basenc.api:encode-base58 raw))))
                  (dec (time-case label "decode" n
                                  (lambda () (basenc.api:decode-base58 enc)))))
             (unless (equalp dec raw)
               (error "base58 round-trip mismatch at ~a" label))))

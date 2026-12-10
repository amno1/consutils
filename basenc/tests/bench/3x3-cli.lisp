;;;; basenc/tests/bench/3x3-cli.lisp -- 3x3 CLI benchmark across all basenc encodings.
;;;;
;;;; Compares GNU coreutils basenc, portable generic basenc (BASENC_NO_SIMD=1),
;;;; and AVX-512 basenc using cold CLI subprocess invocations:
;;;;   - 3 sets of 3 runs; per set, keep the best (highest MB/s) of the 3 runs;
;;;;     report the median of the 3 set bests.
;;;;   - Rotates contender order by (mod (+ set run) 3) per run.
;;;;   - Verifies exact md5sum stdout parity across all three contenders.
;;;;
;;;; Environment:
;;;;   BASENC_BIN   path to AVX-512 bin/basenc (default: ../../../bin/basenc)
;;;;   GENERIC_BIN  path to BASENC_NO_SIMD=1 basenc (default: ./basenc-generic)
;;;;   GNU_BASENC   path to GNU basenc (default: /usr/bin/basenc)
;;;;   ROUNDS       timed runs per worker pass (default: 3)
;;;;   ONLY         optional substring filter on case names
;;;;   CPU          optional core pin for taskset -c $CPU
;;;;
;;;; Usage:
;;;;   sbcl --script basenc/tests/bench/3x3-cli.lisp [OUTPUT-FILE]

(defparameter *sets* 3)
(defparameter *runs* 3)
(defparameter *here* (directory-namestring *load-truename*))
(defparameter *lisp*
  (or (sb-ext:posix-getenv "LISP")
      (namestring
       (merge-pathnames "repos/sbcl-512/run-sbcl.sh" (user-homedir-pathname)))))
(defparameter *basenc-bin*
  (or (sb-ext:posix-getenv "BASENC_BIN")
      (namestring (truename (merge-pathnames "../../../bin/basenc" *here*)))))
(defparameter *generic-bin*
  (or (sb-ext:posix-getenv "GENERIC_BIN")
      (namestring (truename (merge-pathnames "basenc-generic" *here*)))))
(defparameter *gnu-basenc* (or (sb-ext:posix-getenv "GNU_BASENC") "/usr/bin/basenc"))

(defparameter *impls*
  '((:gnu     "gnu")
    (:generic "generic")
    (:avx512  "avx512")))

(defun split-tabs (line)
  (loop with start = 0
        for pos = (position #\Tab line :start start)
        collect (subseq line start pos)
        while pos do (setf start (1+ pos))))

(defun run-worker (impl-key)
  "Run one worker: return (VALUES TABLE NAMES) mapping case -> (mb/s md5)."
  (let* ((cpu (sb-ext:posix-getenv "CPU"))
         (program (if cpu "taskset" *lisp*))
         (args (append (when cpu (list "-c" cpu *lisp*))
                       (list "--noinform" "--non-interactive" "--no-userinit"
                             "--load"
                             (concatenate 'string *here* "3x3-cli-worker.lisp"))))
         (env (list* (format nil "IMPL=~(~a~)" impl-key)
                     (format nil "BASENC_BIN=~a" *basenc-bin*)
                     (format nil "GENERIC_BIN=~a" *generic-bin*)
                     (format nil "GNU_BASENC=~a" *gnu-basenc*)
                     (sb-ext:posix-environ)))
         (errors (make-string-output-stream))
         (output (with-output-to-string (out)
                   (sb-ext:run-program program args :output out :error errors
                                                    :search t :environment env)))
         (table (make-hash-table :test 'equal))
         (names '()))
    (with-input-from-string (in output)
      (loop for line = (read-line in nil) while line
            do (let ((parts (split-tabs line)))
                 (when (= (length parts) 3)
                   (push (first parts) names)
                   (setf (gethash (first parts) table)
                         (list (let ((*read-default-float-format* 'double-float))
                                 (read-from-string (second parts)))
                               (third parts)))))))
    (when (zerop (hash-table-count table))
      (error "worker ~a printed no results; stderr:~%~a"
             impl-key (get-output-stream-string errors)))
    (values table (nreverse names))))

(defun median (numbers)
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(defun check-sums (table sums)
  (maphash (lambda (name result)
             (let ((old (gethash name sums)))
               (when (and old (string/= old (second result)))
                 (error "output md5 mismatch on ~a: ~a vs ~a"
                        name (second result) old))
               (setf (gethash name sums) (second result))))
           table))

(defun run-set (set sums)
  (let ((runs (mapcar (lambda (i) (cons (first i) '())) *impls*))
        (names '())
        (n (length *impls*)))
    (dotimes (r *runs*)
      (format *error-output* "  set ~D/~D run ~D/~D~%"
              (1+ set) *sets* (1+ r) *runs*)
      (let ((k (mod (+ set r) n)))
        (dolist (impl (append (nthcdr k *impls*) (subseq *impls* 0 k)))
          (multiple-value-bind (table order) (run-worker (first impl))
            (setf names order)
            (push table (cdr (assoc (first impl) runs)))
            (check-sums table sums)))))
    (values runs names)))

(defun best-of (tables names)
  (let ((best (make-hash-table :test 'equal)))
    (dolist (name names best)
      (setf (gethash name best)
            (reduce #'max (mapcar (lambda (table) (first (gethash name table)))
                                  tables))))))

(defun measure ()
  (let ((set-bests (mapcar (lambda (i) (cons (first i) '())) *impls*))
        (sums (make-hash-table :test 'equal))
        (names '()))
    (dotimes (set *sets*)
      (multiple-value-bind (runs order) (run-set set sums)
        (setf names order)
        (dolist (impl *impls*)
          (push (best-of (cdr (assoc (first impl) runs)) names)
                (cdr (assoc (first impl) set-bests))))))
    (values set-bests names)))

(defun median-and-spread (set-bests impl name)
  (let ((vals (mapcar (lambda (m) (gethash name m))
                      (cdr (assoc impl set-bests)))))
    (values (median vals)
            (* 100 (/ (- (reduce #'max vals) (reduce #'min vals))
                      (max 1d-9 (median vals)))))))

(defun case-line (set-bests name)
  (multiple-value-bind (gnu gnu-sp) (median-and-spread set-bests :gnu name)
    (multiple-value-bind (gen gen-sp) (median-and-spread set-bests :generic name)
      (multiple-value-bind (a512 a512-sp) (median-and-spread set-bests :avx512 name)
        (format nil "~28a ~9,1f ~9,1f ~9,1f ~8,2fx ~8,2fx ~7,1f"
                name gnu gen a512
                (/ a512 gnu) (/ a512 gen)
                (max gnu-sp gen-sp a512-sp))))))

(defun gnu-version-line ()
  (let ((out (with-output-to-string (s)
               (ignore-errors
                (sb-ext:run-program *gnu-basenc* '("--version")
                                    :search nil :output s)))))
    (or (with-input-from-string (in out) (read-line in nil))
        *gnu-basenc*)))

(defun machine-cpu-line ()
  (or (ignore-errors
       (with-open-file (s "/proc/cpuinfo")
         (loop for line = (read-line s nil) while line
               when (eql 0 (search "model name" line))
                 return (string-trim '(#\Space #\Tab)
                                     (subseq line (1+ (position #\: line)))))))
      "unknown CPU"))

(defun report-lines (set-bests names)
  (list*
   "basenc CLI all-encodings, 3 sets x 3 runs: median of per-set best (MB/s)"
   "(MB/s = 10^6 bytes/s of input for encode, of decoded output for decode)"
   (format nil "gnu:     ~a (~a)" *gnu-basenc* (gnu-version-line))
   (format nil "generic: ~a (BASENC_NO_SIMD=1)" *generic-bin*)
   (format nil "avx512:  ~a" *basenc-bin*)
   (format nil "lisp:    ~a" *lisp*)
   ""
   (format nil "~28a ~9a ~9a ~9a ~9a ~9a ~7a"
           "case" "gnu" "generic" "avx512" "a512/gnu" "a512/gen" "spread%")
   (append
    (mapcar (lambda (name) (case-line set-bests name)) names)
    (list
     ""
     "a512/gnu = avx512 / gnu; a512/gen = avx512 / generic (above 1: faster)."
     "spread%  = largest difference between 3 set bests relative to median (noisiest column)."
     ""
     "--------------------------------------------------------------------------------------"
     "BENCHMARK LIMITS (read before citing any ratio):"
     (format nil "  * CPU: ~a" (machine-cpu-line))
     "  * Measurement: full cold CLI subprocess wall time (includes ~6-10 ms SBCL startup"
     "    vs ~0.4 ms for GNU basenc, which compresses ratios on fast <20 ms runs like base58 64KiB)."
     "  * Cache: warm OS page cache, output redirected to /dev/null; every case checks exact md5sum parity."
     "--------------------------------------------------------------------------------------"))))

(defun main (out-file)
  (multiple-value-bind (set-bests names) (measure)
    (let ((text (format nil "~{~a~%~}" (report-lines set-bests names))))
      (write-string text)
      (when out-file
        (with-open-file (s out-file :direction :output
                                    :if-exists :supersede)
          (write-string text s))))))

(let ((args (cdr sb-ext:*posix-argv*)))
  (main (first args)))

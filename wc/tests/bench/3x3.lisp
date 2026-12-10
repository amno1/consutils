;;;; wc/tests/bench/3x3.lisp -- 3x3 comparison of wordcount backends vs GNU wc.
;;;;
;;;; Mirrors basenc/tests/bench/3x3.lisp and decompress/tests/bench/3x3.lisp:
;;;;   - 3 sets of 3 runs; per set, take the best (highest GiB/s) of the 3 runs
;;;;     for each case; report the median of the 3 set bests.
;;;;   - Each run rotates which contender executes first by (mod (+ set run) 5)
;;;;     so thermal/frequency drift hits all implementations symmetrically.
;;;;   - Every run checks that exact line/word[/char] counts agree across all
;;;;     five implementations (mismatch aborts the benchmark).
;;;;
;;;; Environment:
;;;;   WC_BIN    path to consutils wc binary (default: ../../../bin/wc)
;;;;   GNU_WC    path to GNU wc (default: /usr/bin/wc)
;;;;   THREADS   threads for avx512-mt (default: 8)
;;;;   ROUNDS    timed invocations inside each worker (default: 3)
;;;;   ONLY      substring filter on case names
;;;;   CPU       if set, runs each worker via `taskset -c $CPU` (skip or adjust
;;;;             when testing avx512-mt across multiple cores)
;;;;
;;;; Usage:
;;;;   sbcl --script wc/tests/bench/3x3.lisp [OUTPUT-FILE]

(defparameter *sets* 3)
(defparameter *runs* 3)
(defparameter *here* (directory-namestring *load-truename*))
(defparameter *lisp*
  (or (sb-ext:posix-getenv "LISP")
      (namestring
       (merge-pathnames "repos/sbcl-512/run-sbcl.sh" (user-homedir-pathname)))))
(defparameter *wc-bin*
  (or (sb-ext:posix-getenv "WC_BIN")
      (namestring (truename (merge-pathnames "../../../bin/wc" *here*)))))
(defparameter *gnu-wc* (or (sb-ext:posix-getenv "GNU_WC") "/usr/bin/wc"))
(defparameter *threads* (parse-integer (or (sb-ext:posix-getenv "THREADS") "8")))

(defparameter *impls*
  '((:gnu       "gnu")
    (:swar      "swar")
    (:avx2      "avx2")
    (:avx512    "avx512")
    (:avx512-mt "avx512-mt")))

(defun split-tabs (line)
  (loop with start = 0
        for pos = (position #\Tab line :start start)
        collect (subseq line start pos)
        while pos do (setf start (1+ pos))))

(defun run-worker (impl-key)
  "Run one worker: return (VALUES TABLE NAMES) mapping case -> (gib/s sig)."
  (let* ((cpu (sb-ext:posix-getenv "CPU"))
         (program (if cpu "taskset" *lisp*))
         (args (append (when cpu (list "-c" cpu *lisp*))
                       (list "--noinform" "--non-interactive" "--no-userinit"
                             "--load"
                             (concatenate 'string *here* "3x3-worker.lisp"))))
         (env (list* (format nil "IMPL=~a" impl-key)
                     (format nil "WC_BIN=~a" *wc-bin*)
                     (format nil "GNU_WC=~a" *gnu-wc*)
                     (format nil "THREADS=~D" *threads*)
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
                 (error "count mismatch on ~a: ~a vs ~a" name (second result) old))
               (setf (gethash name sums) (second result))))
           table))

(defun run-set (set sums)
  (let ((runs (mapcar (lambda (i) (cons (first i) '())) *impls*))
        (names '())
        (n (length *impls*)))
    (dotimes (r *runs*)
      (format *error-output* "  set ~D/~D run ~D/~D~%"
              (1+ set) *sets* (1+ r) *runs*)
      (let* ((k (mod (+ set r) n))
             (order (append (nthcdr k *impls*) (subseq *impls* 0 k))))
        (dolist (impl order)
          (multiple-value-bind (table order-names) (run-worker (second impl))
            (setf names order-names)
            (push table (cdr (assoc (first impl) runs)))
            (check-sums table sums)))))
    (values runs names)))

(defun best-of (tables names)
  (let ((best (make-hash-table :test 'equal)))
    (dolist (name names best)
      (setf (gethash name best)
            (reduce #'max (mapcar (lambda (tbl) (first (gethash name tbl)))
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

(defun median-and-spread (set-bests impl-name case-name)
  (let* ((vals (mapcar (lambda (m) (gethash case-name m))
                       (cdr (assoc impl-name set-bests))))
         (med (median vals)))
    (values med (* 100d0 (/ (- (reduce #'max vals) (reduce #'min vals)) med)))))

(defun command-line-line (prog args)
  (string-trim '(#\Newline #\Return #\Space)
               (with-output-to-string (out)
                 (ignore-errors
                   (sb-ext:run-program prog args :search t :output out :error nil)))))

(defun disclosure-lines ()
  (let ((gnu-ver (with-input-from-string
                     (s (command-line-line *gnu-wc* '("--version")))
                   (or (read-line s nil) *gnu-wc*)))
        (cpu (command-line-line
              "sh" '("-c" "lscpu | awk -F: '/Model name/{gsub(/^ +/,\"\",$2); print $2; exit}'")))
        (kern (command-line-line "uname" '("-sr"))))
    (list
     ""
     (make-string 86 :initial-element #\-)
     "BENCHMARK LIMITS (read before citing any ratio):"
     (format nil "  * CPU / OS: ~a / ~a" cpu kern)
     (format nil "  * C baseline: ~a (single-threaded)" gnu-ver)
     (format nil "  * Lisp binary: ~a (~a); MT column uses --number-threads=~D"
             *wc-bin* *lisp* *threads*)
     "  * Locale: LC_ALL=C.UTF-8 (POSIXLY_CORRECT unset); every run checks exact count parity vs GNU wc."
     "  * Measurement: full cold CLI subprocess wall time (`bin/wc` includes ~6 ms SBCL runtime startup"
     "    vs ~0.4 ms for GNU wc, which slightly compresses avx512-1t/mt ratios on 64 MiB ~10-20 ms runs)."
     "  * Cache: warm OS page cache (inputs ~64 MiB from tests/bench/data/, repeated whole-line corpora)."
     "  * Apples-to-apples: gnu, swar, avx2, avx512 are all 1-thread; avx512-mt shows multi-thread scaling."
     (make-string 86 :initial-element #\-))))

(defun case-line (set-bests name)
  (multiple-value-bind (g gs) (median-and-spread set-bests :gnu name)
    (multiple-value-bind (s ss) (median-and-spread set-bests :swar name)
      (multiple-value-bind (a2 a2s) (median-and-spread set-bests :avx2 name)
        (multiple-value-bind (a5 a5s) (median-and-spread set-bests :avx512 name)
          (multiple-value-bind (mt mts) (median-and-spread set-bests :avx512-mt name)
            (format nil "~24a ~7,2f ~7,2f ~7,2f ~7,2f ~9,2f ~7,2fx ~7,2fx ~6,1f"
                    name g s a2 a5 mt (/ a5 g) (/ mt g)
                    (max gs ss a2s a5s mts))))))))

(defun main (out-file)
  (multiple-value-bind (set-bests names) (measure)
    (let* ((header
             (list
              "wordcount UTF-8 CLI, 3 sets x 3 runs: median of per-set best (GiB/s)"
              (format nil "gnu:       ~a (C, 1t)" *gnu-wc*)
              (format nil "consutils: ~a (--implementation generic/avx2/avx512 1t, and avx512 ~Dt)"
                      *wc-bin* *threads*)
              (format nil "lisp:      ~a" *lisp*)
              ""
              (format nil "~24a ~7a ~7a ~7a ~7a ~9a ~8a ~8a ~7a"
                      "case" "gnu" "swar" "avx2" "avx512" "avx512-mt"
                      "a512/gnu" "mt/gnu" "spread%")))
           (rows (mapcar (lambda (n) (case-line set-bests n)) names))
           (footer (append
                    (list ""
                          "a512/gnu = avx512(1t) / gnu; mt/gnu = avx512-mt / gnu (above 1: faster)."
                          "spread%  = largest difference between 3 set bests relative to median (noisiest column).")
                    (disclosure-lines)))
           (text (format nil "~{~a~%~}" (append header rows footer))))
      (write-string text)
      (when out-file
        (with-open-file (s out-file :direction :output :if-exists :supersede)
          (write-string text s))))))

(let ((args (cdr sb-ext:*posix-argv*)))
  (main (first args)))

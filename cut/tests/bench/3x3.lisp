;;;; cut/tests/bench/3x3.lisp -- 3x3 CLI benchmark for cut.
;;;;
;;;; Compares GNU coreutils cut, generic consutils cut (CUT_NO_SIMD=1), and
;;;; SIMD consutils cut (bin/cut) using cold CLI subprocess invocations:
;;;;   - 3 sets of 3 runs; per set, keep the best (highest MB/s) of the 3 runs;
;;;;     report the median of the 3 set bests.
;;;;   - Rotates contender order by (mod (+ set run) 3) per run.
;;;;   - Verifies exact md5sum stdout parity across all three contenders.
;;;;
;;;; Environment:
;;;;   CUT_BIN  path to consutils bin/cut (default: ../../../bin/cut)
;;;;   GNU_CUT  path to GNU cut (default: /usr/bin/cut)
;;;;   ROUNDS   timed invocations per case per worker pass (default: 1)
;;;;   ONLY     optional substring filter on case names
;;;;   CPU      optional core pin for taskset -c $CPU
;;;;
;;;; Usage:
;;;;   sbcl --script cut/tests/bench/3x3.lisp [OUTPUT-FILE]

(require :sb-posix)

(defparameter *sets* 3)
(defparameter *runs* 3)
(defparameter *scale*
  (max 1 (parse-integer (or (sb-ext:posix-getenv "SCALE") "4"))))
(defparameter *rounds*
  (max 1 (parse-integer (or (sb-ext:posix-getenv "ROUNDS") "1"))))
(defparameter *here* (directory-namestring *load-truename*))
(defparameter *lisp*
  (or (sb-ext:posix-getenv "LISP")
      (namestring
       (merge-pathnames "repos/sbcl-512/run-sbcl.sh" (user-homedir-pathname)))))
(defparameter *cut-bin*
  (or (sb-ext:posix-getenv "CUT_BIN")
      (namestring (truename (merge-pathnames "../../../bin/cut" *here*)))))
(defparameter *gnu-cut* (or (sb-ext:posix-getenv "GNU_CUT") "/usr/bin/cut"))

(defparameter *impls*
  '((:gnu     "gnu")
    (:single  "1t")
    (:generic "generic")
    (:avx512  "avx512")))

(defun split-tabs (line)
  (loop with start = 0
        for pos = (position #\Tab line :start start)
        collect (subseq line start pos)
        while pos do (setf start (1+ pos))))

(defun strip-env (prefixes env)
  (remove-if (lambda (entry)
               (some (lambda (prefix)
                       (let ((n (length prefix)))
                         (and (>= (length entry) n)
                              (string= entry prefix :end1 n))))
                     prefixes))
             env))

(defun %concat-file (src dst copies)
  (let ((buf (make-array (* 1024 1024) :element-type '(unsigned-byte 8))))
    (with-open-file (out dst :direction :output :if-exists :supersede
                             :element-type '(unsigned-byte 8))
      (dotimes (_ copies)
        (with-open-file (in src :element-type '(unsigned-byte 8))
          (loop for n = (read-sequence buf in)
                while (plusp n)
                do (write-sequence buf out :end n)))))))

(defun with-scaled-data (fn)
  "Call FN with the data directory path. When *SCALE* > 1, stage concatenated
copies in /tmp and delete them on exit."
  (let ((src-dir (merge-pathnames "data/" *here*)))
    (if (<= *scale* 1)
        (funcall fn (namestring src-dir))
        (let* ((dir-str (format nil "/tmp/cut-3x3-data-~d/" (sb-posix:getpid)))
               (dir (pathname dir-str))
               (created '()))
          (ensure-directories-exist dir)
          (unwind-protect
               (progn
                 (dolist (src (directory (merge-pathnames "*.*" src-dir)))
                   (let* ((name (file-namestring src))
                          (dst (merge-pathnames name dir)))
                     (%concat-file src dst *scale*)
                     (push dst created)))
                 (funcall fn dir-str))
            (dolist (f created)
              (ignore-errors (delete-file f)))
            (ignore-errors (sb-posix:rmdir dir-str)))))))

(defun run-worker (impl-key data-dir &key verify)
  "Run one worker: when VERIFY is true, return (VALUES TABLE NAMES) mapping
case -> md5; otherwise mapping case -> mb/s."
  (let* ((cpu (sb-ext:posix-getenv "CPU"))
         (program (if cpu "taskset" *lisp*))
         (args (append (when cpu (list "-c" cpu *lisp*))
                       (list "--noinform" "--non-interactive" "--no-userinit"
                             "--load"
                             (concatenate 'string *here* "3x3-worker.lisp"))))
         (base-env (strip-env '("IMPL=" "CUT_BIN=" "GNU_CUT=" "DATA_DIR="
                                "VERIFY=" "ROUNDS=" "LC_ALL=")
                              (sb-ext:posix-environ)))
         (env (append (list (format nil "IMPL=~(~a~)" impl-key)
                            (format nil "CUT_BIN=~a" *cut-bin*)
                            (format nil "GNU_CUT=~a" *gnu-cut*)
                            (format nil "DATA_DIR=~a" data-dir)
                            (format nil "ROUNDS=~d" *rounds*)
                            "LC_ALL=C.UTF-8")
                      (when verify (list "VERIFY=1"))
                      base-env))
         (errors (make-string-output-stream))
         (output (with-output-to-string (out)
                   (sb-ext:run-program program args :output out :error errors
                                                    :search t :environment env)))
         (table (make-hash-table :test 'equal))
         (names '()))
    (with-input-from-string (in output)
      (loop for line = (read-line in nil) while line
            do (let ((parts (split-tabs line)))
                 (when (= (length parts) 2)
                   (push (first parts) names)
                   (setf (gethash (first parts) table)
                         (if verify
                             (second parts)
                             (let ((*read-default-float-format* 'double-float))
                               (read-from-string (second parts)))))))))
    (when (zerop (hash-table-count table))
      (error "worker ~a printed no results; stderr:~%~a"
             impl-key (get-output-stream-string errors)))
    (values table (nreverse names))))

(defun median (numbers)
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(defun verify-all (data-dir)
  "Verify exact md5sum parity across all contenders once before timing."
  (let ((sums (make-hash-table :test 'equal)))
    (format *error-output* "  verifying md5sum parity (scale=~dx)...~%" *scale*)
    (dolist (impl *impls*)
      (multiple-value-bind (table names)
          (run-worker (first impl) data-dir :verify t)
        (declare (ignore names))
        (maphash (lambda (name sum)
                   (let ((old (gethash name sums)))
                     (when (and old (string/= old sum))
                       (error "output md5 mismatch on ~a: ~a vs ~a"
                              name sum old))
                     (setf (gethash name sums) sum)))
                 table)))))

(defun run-set (set data-dir)
  (let ((runs (mapcar (lambda (i) (cons (first i) '())) *impls*))
        (names '())
        (n (length *impls*)))
    (dotimes (r *runs*)
      (format *error-output* "  set ~D/~D run ~D/~D~%"
              (1+ set) *sets* (1+ r) *runs*)
      (let ((k (mod (+ set r) n)))
        (dolist (impl (append (nthcdr k *impls*) (subseq *impls* 0 k)))
          (multiple-value-bind (table order)
              (run-worker (first impl) data-dir)
            (setf names order)
            (push table (cdr (assoc (first impl) runs)))))))
    (values runs names)))

(defun best-of (tables names)
  (let ((best (make-hash-table :test 'equal)))
    (dolist (name names best)
      (setf (gethash name best)
            (reduce #'max (mapcar (lambda (table) (gethash name table))
                                  tables))))))

(defun measure ()
  (with-scaled-data
      (lambda (data-dir)
        (verify-all data-dir)
        (let ((set-bests (mapcar (lambda (i) (cons (first i) '())) *impls*))
              (names '()))
          (dotimes (set *sets*)
            (multiple-value-bind (runs order) (run-set set data-dir)
              (setf names order)
              (dolist (impl *impls*)
                (push (best-of (cdr (assoc (first impl) runs)) names)
                      (cdr (assoc (first impl) set-bests))))))
          (values set-bests names)))))

(defun median-and-spread (set-bests impl name)
  (let ((vals (mapcar (lambda (m) (gethash name m))
                      (cdr (assoc impl set-bests)))))
    (values (median vals)
            (* 100 (/ (- (reduce #'max vals) (reduce #'min vals))
                      (max 1d-9 (median vals)))))))

(defun geomean (ratios)
  (exp (/ (reduce #'+ (mapcar (lambda (x) (log (float x 1d0))) ratios))
          (length ratios))))

(defun case-line (set-bests name)
  (multiple-value-bind (gnu gnu-sp) (median-and-spread set-bests :gnu name)
    (multiple-value-bind (t1 t1-sp) (median-and-spread set-bests :single name)
      (multiple-value-bind (gen gen-sp) (median-and-spread set-bests :generic name)
        (multiple-value-bind (a512 a512-sp) (median-and-spread set-bests :avx512 name)
          (format nil "~30a ~8,1f ~8,1f ~8,1f ~8,1f ~7,2fx ~7,2fx ~7,2fx ~6,1f"
                  name gnu t1 gen a512
                  (/ t1 gnu) (/ a512 gnu) (/ a512 gen)
                  (max gnu-sp t1-sp gen-sp a512-sp)))))))

(defun geomean-line (label set-bests names)
  (let ((r-1t '()) (r-gnu '()) (r-gen '()))
    (dolist (name names)
      (let ((gnu (median-and-spread set-bests :gnu name))
            (t1  (median-and-spread set-bests :single name))
            (gen (median-and-spread set-bests :generic name))
            (a512 (median-and-spread set-bests :avx512 name)))
        (push (/ t1 gnu) r-1t)
        (push (/ a512 gnu) r-gnu)
        (push (/ a512 gen) r-gen)))
    (format nil "~30a ~8a ~8a ~8a ~8a ~7,2fx ~7,2fx ~7,2fx"
            label "" "" "" ""
            (geomean r-1t) (geomean r-gnu) (geomean r-gen))))

(defun utf8-case-p (name)
  (or (search "u8-" name) (search "utf8" name)))

(defun gnu-version-line ()
  (let ((out (with-output-to-string (s)
               (ignore-errors
                (sb-ext:run-program *gnu-cut* '("--version")
                                    :search nil :output s)))))
    (or (with-input-from-string (in out) (read-line in nil))
        *gnu-cut*)))

(defun machine-cpu-line ()
  (or (ignore-errors
       (with-open-file (s "/proc/cpuinfo")
         (loop for line = (read-line s nil) while line
               when (eql 0 (search "model name" line))
                 return (string-trim '(#\Space #\Tab)
                                     (subseq line (1+ (position #\: line)))))))
      "unknown CPU"))

(defun cpu-governor-line ()
  (or (ignore-errors
       (with-open-file (s "/sys/devices/system/cpu/cpu0/cpufreq/scaling_governor")
         (string-trim '(#\Space #\Tab #\Newline) (read-line s nil ""))))
      "unknown"))

(defun report-lines (set-bests names)
  (let ((c-names (remove-if #'utf8-case-p names))
        (u-names (remove-if-not #'utf8-case-p names)))
    (list*
     "cut CLI, 3 sets x 3 runs: median of per-set best (MB/s)"
     "(MB/s = 10^6 bytes/s of input; C and C.UTF-8 locales)"
     (format nil "gnu:     ~a (~a)" *gnu-cut* (gnu-version-line))
     (format nil "1t:      ~a (CUT_THREADS=1)" *cut-bin*)
     (format nil "generic: ~a (CUT_NO_SIMD=1)" *cut-bin*)
     (format nil "avx512:  ~a" *cut-bin*)
     (format nil "lisp:    ~a" *lisp*)
     ""
     (format nil "~30a ~8a ~8a ~8a ~8a ~8a ~8a ~8a ~7a"
             "case" "gnu" "1t" "generic" "avx512"
             "1t/gnu" "a512/gnu" "a512/gen" "spread%")
     (append
      (mapcar (lambda (name) (case-line set-bests name)) names)
      (list "")
      (when names
        (list (geomean-line (format nil "geomean (all ~d)" (length names))
                            set-bests names)))
      (when c-names
        (list (geomean-line (format nil "geomean (C, ~d)" (length c-names))
                            set-bests c-names)))
      (when u-names
        (list (geomean-line (format nil "geomean (C.UTF-8, ~d)" (length u-names))
                            set-bests u-names)))
      (list
       ""
       "1t/gnu   = single-threaded avx512 / gnu; a512/gnu = avx512 / gnu;"
       "a512/gen = avx512 / generic (above 1: faster)."
       "spread%  = largest difference between 3 set bests relative to median (noisiest column)."
       ""
       "------------------------------------------------------------------------------------------------"
       "BENCHMARK LIMITS (read before citing any ratio):"
       (format nil "  * CPU: ~a (governor: ~a, pin: ~a)"
               (machine-cpu-line) (cpu-governor-line)
               (or (sb-ext:posix-getenv "CPU") "none"))
       (format nil "  * Input scale: ~dx (64M -> ~dM, 32M -> ~dM), rounds/pass: ~d"
               *scale* (* 64 *scale*) (* 32 *scale*) *rounds*)
       "  * Measurement: full cold CLI subprocess wall time (includes SBCL image startup"
       "    vs ~0.4 ms for GNU cut, which compresses ratios on fast runs)."
       "  * Cache: warm OS page cache, output redirected to /dev/null."
       "  * Verification: exact md5sum stdout parity checked once before timed sets."
       "------------------------------------------------------------------------------------------------")))))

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

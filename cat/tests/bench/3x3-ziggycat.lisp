;;;; cat/tests/bench/3x3-ziggycat.lisp -- 3x3 CLI benchmark: consutils cat vs ziggycat.
;;;;
;;;; Compares GNU cat, ziggycat (ReleaseFast), consutils cat (1 thread), and
;;;; consutils cat (default threads) using cold CLI subprocess invocations:
;;;;   - 3 sets x 3 runs; keep the best (highest MB/s) per set; report the
;;;;     median of the 3 set bests.
;;;;   - Rotates contender order by (mod (+ set run) N) per run.
;;;;   - Times output to /dev/null, to a pipe and to a file, and a 4 KiB file.
;;;;   - Verifies exact md5sum stdout parity across all contenders before timing.
;;;;   - Auto-generates the cat-mixed-* files in BENCH_DIR if absent.
;;;;
;;;; Environment:
;;;;   CAT_BIN    path to consutils bin/cat (default: ../../../bin/cat)
;;;;   GNU_CAT    path to GNU cat (default: /usr/bin/cat)
;;;;   ZIGGY_BIN  path to ziggycat binary
;;;;              (default: ~/repos/ziggycat/zig-out/bin/ziggycat-fast)
;;;;   BENCH_DIR  data directory with src.txt and the cat-mixed-* files
;;;;              (default: ~/.cache/consutils-bench/)
;;;;   OUT_DIR    directory for output files (default: /tmp/)
;;;;   SETS       number of sets (default: 3)
;;;;   RUNS       runs per set (default: 3)
;;;;   ROUNDS     timed invocations per case per worker pass (default: 1)
;;;;   ONLY       optional substring filter on case names
;;;;   CPU        optional core pin for taskset -c $CPU
;;;;
;;;; Usage:
;;;;   nice -n 19 sbcl --script cat/tests/bench/3x3-ziggycat.lisp [OUTPUT-FILE]

(require :sb-posix)

(defun env-count (name default)
  "Return the environment variable NAME as a count of at least 1, or DEFAULT
if it is not set."
  (let ((value (sb-ext:posix-getenv name)))
    (if value
        (max 1 (parse-integer value))
        default)))

(defparameter *sets* (env-count "SETS" 3))
(defparameter *runs* (env-count "RUNS" 3))
(defparameter *rounds* (env-count "ROUNDS" 1))
(defparameter *here* (directory-namestring *load-truename*))
(defparameter *lisp*
  (or (sb-ext:posix-getenv "LISP")
      (namestring
       (merge-pathnames "repos/sbcl-512/run-sbcl.sh" (user-homedir-pathname)))))
(defparameter *cat-bin*
  (or (sb-ext:posix-getenv "CAT_BIN")
      (namestring (truename (merge-pathnames "../../../bin/cat" *here*)))))
(defparameter *gnu-cat* (or (sb-ext:posix-getenv "GNU_CAT") "/usr/bin/cat"))
(defparameter *ziggy-bin*
  (or (sb-ext:posix-getenv "ZIGGY_BIN")
      (namestring (merge-pathnames "repos/ziggycat/zig-out/bin/ziggycat-fast"
                                   (user-homedir-pathname)))))
(defparameter *data-dir*
  (let ((d (sb-ext:posix-getenv "BENCH_DIR")))
    (if (and d (plusp (length d)))
        (if (char= (char d (1- (length d))) #\/) d (concatenate 'string d "/"))
        (namestring (merge-pathnames ".cache/consutils-bench/"
                                     (user-homedir-pathname))))))
(defconstant +small-bytes+ 4096
  "Size of the small input file.")

(defparameter *impls*
  '((:gnu     "gnu")
    (:ziggy   "ziggy")
    (:cons-1t "cons-1t")
    (:cons    "cons")))

;; The parts of the report, by the kind the worker prints for each case.
(defparameter *sections*
  '(("null"  "Output to /dev/null (MB/s)")
    ("pipe"  "Output to a pipe read by wc -c (MB/s)")
    ("file"  "Output to a file (MB/s)")
    ("small" "4 KiB file to /dev/null (ms per run, lower is faster)")))

(defvar *kinds* (make-hash-table :test 'equal)
  "Case name to the kind the worker printed for it.")

(defun ensure-mixed-fixture ()
  "Create deterministic 128 MiB ASCII fixture with blank runs and tabs (no CR)."
  (let ((path (merge-pathnames "cat-mixed-128m.txt" (pathname *data-dir*)))
        (target (* 128 1024 1024)))
    (unless (probe-file path)
      (ensure-directories-exist path)
      (format *error-output* "  generating ~a (128 MiB)...~%" path)
      (let* ((chunk-lines
               (vector
                (format nil "alpha beta gamma delta epsilon zeta eta theta iota kappa~%")
                (format nil "	indented line with leading tab and	mid tab 0123456789~%")
                (format nil "the quick brown fox jumps over the lazy dog again and again~%")
                (format nil "~%")
                (format nil "~%")
                (format nil "col1	col2	col3	col4	col5	col6	col7	col8~%")
                (format nil "defun example (x y) (+ x (* y 2)) ; pure ascii source text~%")
                (format nil "~%")
                (format nil "lorem ipsum dolor sit amet consectetur adipiscing elit sed~%")
                (format nil "	return value;	// trailing comment with tabs	ok~%")))
             (block (with-output-to-string (s)
                      (loop for i below 100
                            do (write-string (svref chunk-lines (mod i (length chunk-lines))) s))))
             (octets (sb-ext:string-to-octets block :external-format :ascii)))
        (with-open-file (out path :direction :output
                                  :if-exists :supersede
                                  :element-type '(unsigned-byte 8))
          (loop with written = 0
                while (< written target)
                do (let ((n (min (length octets) (- target written))))
                     (write-sequence octets out :end n)
                     (incf written n))))))))

(defun ensure-small-fixture ()
  "Create the small input file from the start of the mixed one."
  (let ((source (merge-pathnames "cat-mixed-128m.txt" (pathname *data-dir*)))
        (path (merge-pathnames "cat-mixed-4k.txt" (pathname *data-dir*)))
        (octets (make-array +small-bytes+ :element-type '(unsigned-byte 8))))
    (unless (probe-file path)
      (with-open-file (in source :element-type '(unsigned-byte 8))
        (read-sequence octets in))
      (with-open-file (out path :direction :output
                                :element-type '(unsigned-byte 8))
        (write-sequence octets out)))))

(defun split-tabs (line)
  (loop with start = 0
        for pos = (position #\Tab line :start start)
        collect (subseq line start pos)
        while pos do (setf start (1+ pos))))

(defun clean-env (overrides)
  (let* ((prefixes (mapcar (lambda (kv)
                             (concatenate 'string (car kv) "="))
                           overrides))
         (kept (remove-if (lambda (entry)
                            (some (lambda (pfx)
                                    (let ((n (length pfx)))
                                      (and (>= (length entry) n)
                                           (string= entry pfx :end1 n))))
                                  prefixes))
                          (sb-ext:posix-environ))))
    (append (mapcar (lambda (kv) (format nil "~a=~a" (car kv) (cdr kv)))
                    overrides)
            kept)))

(defun worker-env (impl verify)
  "Return the environment for a worker that runs IMPL.  VERIFY asks for md5
sums instead of timings."
  (clean-env
   (append (list (cons "IMPL" (format nil "~(~a~)" impl))
                 (cons "CAT_BIN" *cat-bin*)
                 (cons "GNU_CAT" *gnu-cat*)
                 (cons "ZIGGY_BIN" *ziggy-bin*)
                 (cons "BENCH_DIR" *data-dir*)
                 (cons "ROUNDS" (princ-to-string *rounds*)))
           (when verify
             (list (cons "VERIFY" "1"))))))

(defun worker-output (impl verify)
  "Run one worker pass and return what it prints.  IMPL and VERIFY are as in
WORKER-ENV."
  (let* ((cpu (sb-ext:posix-getenv "CPU"))
         (program (if cpu "taskset" *lisp*))
         (args (append (when cpu (list "-c" cpu *lisp*))
                       (list "--noinform" "--non-interactive" "--no-userinit"
                             "--load" (concatenate
                                       'string *here*
                                       "3x3-ziggycat-worker.lisp"))))
         (errors (make-string-output-stream))
         (output (with-output-to-string (out)
                   (let ((proc (sb-ext:run-program
                                program args
                                :output out :error errors :search t
                                :environment (worker-env impl verify))))
                     (unless (zerop (sb-ext:process-exit-code proc))
                       (error "worker ~a failed (exit ~d); stderr:~%~a"
                              impl (sb-ext:process-exit-code proc)
                              (get-output-stream-string errors)))))))
    (when (zerop (length output))
      (error "worker ~a printed no results; stderr:~%~a"
             impl (get-output-stream-string errors)))
    output))

(defun parse-value (text verify)
  "Return the md5 sum TEXT itself if VERIFY, else the number it spells."
  (if verify
      text
      (let ((*read-default-float-format* 'double-float))
        (read-from-string text))))

(defun run-worker (impl &key verify)
  "Run one worker pass for IMPL.  Return a table from case name to result and
the case names in order."
  (with-input-from-string (in (worker-output impl verify))
    (loop with table = (make-hash-table :test 'equal)
          for line = (read-line in nil)
          while line
          for parts = (split-tabs line)
          when (= (length parts) 3)
            collect (second parts) into names
            and do (setf (gethash (second parts) *kinds*) (first parts)
                         (gethash (second parts) table)
                         (parse-value (third parts) verify))
          finally (return (values table names)))))

(defun verify-parity ()
  (format *error-output* "  verifying stdout md5 parity...~%")
  (let ((ref nil))
    (dolist (impl *impls*)
      (multiple-value-bind (table names) (run-worker (first impl) :verify t)
        (if (null ref)
            (setf ref table)
            (dolist (name names)
              (let ((got (gethash name table))
                    (want (gethash name ref)))
                (unless (string= got want)
                  (error "md5 mismatch on ~a: ~a=~a vs ~a=~a"
                         name (second impl) got
                         (second (first *impls*)) want)))))))))

(defun median (numbers)
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(defun run-set (set)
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
            (push table (cdr (assoc (first impl) runs)))))))
    (values runs names)))

(defun best-of (tables names)
  (let ((best (make-hash-table :test 'equal)))
    (dolist (name names best)
      (setf (gethash name best)
            (reduce #'max (mapcar (lambda (table) (gethash name table))
                                  tables))))))

(defun measure ()
  (ensure-mixed-fixture)
  (ensure-small-fixture)
  (verify-parity)
  (let ((set-bests (mapcar (lambda (i) (cons (first i) '())) *impls*))
        (names '()))
    (dotimes (set *sets*)
      (multiple-value-bind (runs order) (run-set set)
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

(defun geomean (ratios)
  (exp (/ (reduce #'+ (mapcar (lambda (x) (log (max 1d-9 (float x 1d0))))
                              ratios))
          (max 1 (length ratios)))))

(defun speeds (set-bests name)
  "Return the median speed of each of *IMPLS* for the case NAME."
  (mapcar (lambda (impl) (median-and-spread set-bests (first impl) name))
          *impls*))

(defun ratios (speeds)
  "Return cons/ziggy, cons-1t/ziggy and cons/gnu from SPEEDS, a list in the
order of *IMPLS*."
  (destructuring-bind (gnu ziggy one all) speeds
    (list (/ all (max 1d-9 ziggy))
          (/ one (max 1d-9 ziggy))
          (/ all (max 1d-9 gnu)))))

(defun cell (speed smallp)
  "Format SPEED in MB/s for the table, as ms per run if SMALLP."
  (if smallp
      (format nil "~9,2f" (/ +small-bytes+ (max 1d-9 speed) 1000))
      (format nil "~9,1f" speed)))

(defun case-line (set-bests name)
  "Return the table row of the case NAME.  SET-BESTS holds the set bests."
  (let ((speeds (speeds set-bests name))
        (smallp (string= (gethash name *kinds*) "small")))
    (format nil "~26a~{ ~a~}~{ ~9,2fx ~9,2fx ~8,2fx~} ~7,1f"
            name
            (mapcar (lambda (speed) (cell speed smallp)) speeds)
            (ratios speeds)
            (loop for (impl) in *impls*
                  maximize (nth-value
                            1 (median-and-spread set-bests impl name))))))

(defun geomean-line (label set-bests names)
  "Return a row called LABEL with the geometric mean ratios over NAMES."
  (let ((rows (mapcar (lambda (name) (ratios (speeds set-bests name)))
                      names)))
    (format nil "~26a~40a~{ ~9,2fx ~9,2fx ~8,2fx~}"
            label ""
            (apply #'mapcar
                   (lambda (&rest column) (geomean column))
                   rows))))

(defun formatted-names (names)
  "Return the NAMES of the cases that format their input."
  (remove-if (lambda (name) (eql 0 (search "plain" name))) names))

(defun header-line ()
  (format nil "~26a ~9a ~9a ~9a ~9a ~10a ~10a ~9a ~7a"
          "case" "gnu" "ziggy" "cons-1t" "cons"
          "cons/zig" "1t/zig" "cons/gnu" "spread%"))

(defun section-lines (set-bests names section)
  "Return the table of SECTION, an element of *SECTIONS*, or NIL if none of
the case NAMES belongs to it."
  (destructuring-bind (kind title) section
    (let* ((mine (remove kind names
                         :test-not #'string=
                         :key (lambda (name) (gethash name *kinds*))))
           (fmt (formatted-names mine)))
      (when mine
        (append
         (list "" title (header-line))
         (mapcar (lambda (name) (case-line set-bests name)) mine)
         (when fmt
           (list (geomean-line (format nil "geomean (fmt ~d)" (length fmt))
                               set-bests fmt))))))))

(defun version-line (bin)
  (let ((out (with-output-to-string (s)
               (ignore-errors
                (sb-ext:run-program bin '("--version")
                                    :search nil :output s)))))
    (or (with-input-from-string (in out) (read-line in nil))
        bin)))

(defun machine-cpu-line ()
  (or (ignore-errors
       (with-open-file (s "/proc/cpuinfo")
         (loop for line = (read-line s nil) while line
               when (eql 0 (search "model name" line))
                 return (string-trim '(#\Space #\Tab)
                                     (subseq line
                                             (1+ (position #\: line)))))))
      "unknown CPU"))

(defun cpu-governor-line ()
  (or (ignore-errors
       (with-open-file
           (s "/sys/devices/system/cpu/cpu0/cpufreq/scaling_governor")
         (string-trim '(#\Space #\Tab #\Newline) (read-line s nil ""))))
      "unknown"))

(defun heading-lines ()
  (list
   (format nil "cat vs ziggycat CLI, ~d sets x ~d runs: median of per-set best"
           *sets* *runs*)
   (format nil "gnu:     ~a (~a)" *gnu-cat* (version-line *gnu-cat*))
   (format nil "ziggy:   ~a (~a)" *ziggy-bin* (version-line *ziggy-bin*))
   (format nil "cons-1t: ~a --threads=1 (~a)"
           *cat-bin* (version-line *cat-bin*))
   (format nil "cons:    ~a (~a)" *cat-bin* (version-line *cat-bin*))
   (format nil "data:    ~a" *data-dir*)
   "MB/s = 10^6 bytes/s; LC_ALL=C"))

(defun limit-lines ()
  (list
   ""
   "cons/zig, 1t/zig and cons/gnu compare speeds; above 1: cons is faster."
   "spread%  = largest difference between set bests relative to median."
   ""
   (make-string 79 :initial-element #\-)
   "BENCHMARK LIMITS (read before citing any ratio):"
   (format nil "  * CPU: ~a (governor: ~a, pin: ~a)"
           (machine-cpu-line) (cpu-governor-line)
           (or (sb-ext:posix-getenv "CPU") "none"))
   (format nil "  * Rounds/pass: ~d" *rounds*)
   "  * Measurement: wall time of a cold CLI subprocess, with the harness's"
   "    own spawn cost.  consutils cat also pays ~8 ms of SBCL image startup,"
   "    against under 1 ms for GNU cat and ziggycat."
   "  * 4 KiB: 50 runs in one bash loop; ms per run includes bash's fork/exec."
   "  * Pipe: run by bash as `cat ... | wc -c`.  File: written to OUT_DIR"
   "    (default /tmp/) and removed before each run."
   "  * Plain 128M: GNU cat uses splice(2) for all destinations; consutils cat"
   "    uses sendfile(2) to /dev/null, and splice(2) to a pipe or to a file on"
   "    another file system.  ziggycat uses read(2)/write(2), 1 MiB buffer."
   "  * Cache: warm OS page cache; stdout md5 parity verified before timing."
   (make-string 79 :initial-element #\-)))

(defun report-lines (set-bests names)
  (append (heading-lines)
          (loop for section in *sections*
                append (section-lines set-bests names section))
          (limit-lines)))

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

;;;; tests/bench/3x3.lisp -- 3x3 comparison of three base64 encoders on the same
;;;; cases.
;;;;
;;;; Same method as the 3x3 of the decompress benchmarks: 3 sets of 3 runs; per
;;;; set the best (highest MB/s) of the 3 runs for each case; the median of the
;;;; 3 set bests is the reported number. Each run measures all three
;;;; implementations back to back, rotating which goes first, so drift of a
;;;; noisy machine hits all of them. Every implementation is its own process
;;;; (3x3-worker.lisp).
;;;;
;;;;   sbcl --script 3x3.lisp [OLD_DIR [OUTPUT-FILE]]
;;;;
;;;;   old   the basenc tree in OLD_DIR, by default baseline/ next to this file,
;;;;         a snapshot of the version before the SIMD kernels
;;;;   new   this checkout (NEW_DIR overrides it)
;;;;   C     simdutf for the array cases, GNU base64 for the command line cases
;;;;
;;;; LISP is the SBCL that runs the workers (default: ~/repos/sbcl-512, the fork
;;;; with the AVX-512 sb-simd); ROUNDS, TARGET and ONLY are passed on; CPU=n
;;;; runs the workers under taskset -c n. The output of every case is
;;;; checksummed and must agree between the implementations.
;;;;
;;;; Needs tests/bench/data/, see make-data.sh.

(defparameter *sets* 3)
(defparameter *runs* 3)
(defparameter *here* (directory-namestring *load-truename*))
(defparameter *lisp*
  (or (sb-ext:posix-getenv "LISP")
      (namestring
       (merge-pathnames "repos/sbcl-512/run-sbcl.sh" (user-homedir-pathname)))))
(defparameter *new-dir*
  (or (sb-ext:posix-getenv "NEW_DIR")
      (namestring (truename (merge-pathnames "../../" *here*)))))

(defun split-tabs (line)
  (loop with start = 0
        for pos = (position #\Tab line :start start)
        collect (subseq line start pos)
        while pos do (setf start (1+ pos))))

(defun run-worker (impl dir)
  "Run one worker: (values table names) with table name -> (mb/s checksum)."
  (let* ((cpu (sb-ext:posix-getenv "CPU"))
         (program (if cpu "taskset" *lisp*))
         (args (append (when cpu (list "-c" cpu *lisp*))
                       (list "--noinform" "--non-interactive" "--no-userinit"
                             "--load"
                             (concatenate 'string *here* "3x3-worker.lisp"))))
         (env (append (list (format nil "IMPL=~a" (if (eq impl :c) "c" "lisp"))
                            (format nil "DIR=~a" (or dir "")))
                      (sb-ext:posix-environ)))
         (errors (make-string-output-stream))
         (output (with-output-to-string (out)
                   (sb-ext:run-program program args :output out :error errors
                                                    :search t
                                                    :environment env)))
         (table (make-hash-table :test 'equal))
         (names '()))
    (with-input-from-string (in output)
      (loop for line = (read-line in nil) while line
            do (let ((parts (split-tabs line)))
                 (when (= (length parts) 3)
                   (push (first parts) names)
                   (setf (gethash (first parts) table)
                         (list
                          (let ((*read-default-float-format* 'double-float))
                            (read-from-string (second parts)))
                          (third parts)))))))
    (when (zerop (hash-table-count table))
      (error "the ~a worker (~a) printed no results; its stderr:~%~a"
             impl (or dir "C") (get-output-stream-string errors)))
    (values table (nreverse names))))

(defun median (numbers)
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(defun check-sums (table sums)
  "Fail if an output in TABLE differs from the one SUMS has for the case."
  (maphash (lambda (name result)
             (let ((old (gethash name sums)))
               (when (and old (string/= old (second result)))
                 (error "output of ~a differs between implementations" name))
               (setf (gethash name sums) (second result))))
           table))

(defun run-set (impls set sums)
  "Run set number SET; return the tables of each of IMPLS and the case names."
  (let ((runs (mapcar (lambda (i) (cons (first i) '())) impls))
        (names '()))
    (dotimes (r *runs*)
      (format *error-output* "  set ~D/~D run ~D/~D~%"
              (1+ set) *sets* (1+ r) *runs*)
      (let ((k (mod (+ set r) 3)))
        (dolist (impl (append (nthcdr k impls) (subseq impls 0 k)))
          (multiple-value-bind (table order) (apply #'run-worker impl)
            (setf names order)
            (push table (cdr (assoc (first impl) runs)))
            (check-sums table sums)))))
    (values runs names)))

(defun best-of (tables names)
  "Return the best figure for each of NAMES among TABLES."
  (let ((best (make-hash-table :test 'equal)))
    (dolist (name names best)
      (setf (gethash name best)
            (reduce #'max (mapcar (lambda (table) (first (gethash name table)))
                                  tables))))))

(defun measure (impls)
  "Return the best figures of every set and the case names."
  (let ((set-bests (mapcar (lambda (i) (cons (first i) '())) impls))
        (sums (make-hash-table :test 'equal))
        (names '()))
    (dotimes (set *sets*)
      (multiple-value-bind (runs order) (run-set impls set sums)
        (setf names order)
        (dolist (impl impls)
          (push (best-of (cdr (assoc (first impl) runs)) names)
                (cdr (assoc (first impl) set-bests))))))
    (values set-bests names)))

(defun median-and-spread (set-bests impl name)
  "Return the median of IMPL's set bests for NAME and their spread in %."
  (let ((values (mapcar (lambda (m) (gethash name m))
                        (cdr (assoc impl set-bests)))))
    (values (median values)
            (* 100 (/ (- (reduce #'max values) (reduce #'min values))
                      (median values))))))

(defun case-line (set-bests name)
  "Return the line of the report for the case NAME."
  (multiple-value-bind (old old-spread)
      (median-and-spread set-bests :old name)
    (multiple-value-bind (new new-spread)
        (median-and-spread set-bests :new name)
      (multiple-value-bind (c c-spread) (median-and-spread set-bests :c name)
        (format nil "~32a ~9,1f ~9,1f ~9,1f ~8,2fx ~8,2fx ~8,1f"
                name old new c (/ new old) (/ new c)
                (max old-spread new-spread c-spread))))))

(defun report-lines (old-dir set-bests names)
  "Return the lines of the report."
  (list*
   (format nil "base64 encode and decode, 3 sets x 3 runs: median of the ~
                per-set best (MB/s of input; of decoded output for decode)")
   (format nil "old:  ~a" old-dir)
   (format nil "new:  ~a" *new-dir*)
   (format nil "C:    simdutf (array cases, through shim.c), GNU base64 (cli ~
                cases)")
   (format nil "lisp: ~a" *lisp*)
   ""
   (format nil "~32a ~9a ~9a ~9a ~9a ~9a ~8a"
           "case" "old" "new" "C" "new/old" "new/C" "spread%")
   (mapcar (lambda (name) (case-line set-bests name)) names)))

(defun main (old-dir out-file)
  (let ((impls (list (list :old old-dir)
                     (list :new *new-dir*)
                     (list :c nil))))
    (multiple-value-bind (set-bests names) (measure impls)
      (let ((text (format nil
                          "~{~a~%~}~%new/old = new / old (above 1: new is ~
                           faster).~%spread% = largest difference between the ~
                           3 set bests of a case, relative to its median, for ~
                           the noisiest of the three columns.~%"
                          (report-lines old-dir set-bests names))))
        (write-string text)
        (when out-file
          (with-open-file (s out-file :direction :output
                                      :if-exists :supersede)
            (write-string text s)))))))

(let ((args (cdr sb-ext:*posix-argv*)))
  (main (namestring (truename (if (member (first args) '(nil "") :test #'equal)
                                  (merge-pathnames "baseline/" *here*)
                                  (first args))))
        (second args)))

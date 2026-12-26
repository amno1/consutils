;;;; cat/tests/bench/3x3-ziggycat-worker.lisp -- worker pass for 3x3-ziggycat.lisp.
;;;;
;;;; Runs every benchmark case with one contender binary and prints:
;;;;   kind<TAB>case<TAB>MB/s   (when timing)
;;;;   kind<TAB>case<TAB>md5    (when VERIFY=1)
;;;; KIND says where the output goes: null, pipe, file or small.
;;;;
;;;; Environment:
;;;;   IMPL       gnu | ziggy | cons-1t | cons
;;;;   CAT_BIN    path to consutils bin/cat
;;;;   GNU_CAT    path to GNU cat (default: /usr/bin/cat)
;;;;   ZIGGY_BIN  path to ziggycat binary
;;;;   BENCH_DIR  directory containing src.txt and the cat-mixed-* files
;;;;   OUT_DIR    directory for output files (default: /tmp/)
;;;;   ROUNDS     timed invocations per case per worker pass (default: 1)
;;;;   ONLY       optional substring filter on case names
;;;;   VERIFY     if non-empty, output md5sum of each case instead of timing

(require :sb-posix)

(defun %ensure-dir (path)
  (if (and (plusp (length path))
           (char= (char path (1- (length path))) #\/))
      (pathname path)
      (pathname (concatenate 'string path "/"))))

(defvar *here* (directory-namestring *load-truename*))
(defvar *data-dir*
  (let ((d (sb-ext:posix-getenv "BENCH_DIR")))
    (if (and d (plusp (length d)))
        (%ensure-dir d)
        (merge-pathnames ".cache/consutils-bench/" (user-homedir-pathname)))))
(defvar *out-dir*
  (namestring (%ensure-dir (or (sb-ext:posix-getenv "OUT_DIR") "/tmp/"))))
(defvar *impl* (or (sb-ext:posix-getenv "IMPL") "cons"))
(defvar *cat-bin*
  (or (sb-ext:posix-getenv "CAT_BIN")
      (namestring (truename (merge-pathnames "../../../bin/cat" *here*)))))
(defvar *gnu-cat* (or (sb-ext:posix-getenv "GNU_CAT") "/usr/bin/cat"))
(defvar *ziggy-bin*
  (or (sb-ext:posix-getenv "ZIGGY_BIN")
      (namestring (merge-pathnames "repos/ziggycat/zig-out/bin/ziggycat-fast"
                                   (user-homedir-pathname)))))
(defvar *rounds*
  (max 1 (parse-integer (or (sb-ext:posix-getenv "ROUNDS") "1"))))
(defvar *verify*
  (let ((v (sb-ext:posix-getenv "VERIFY")))
    (and v (plusp (length v)))))

;; One run of a small file is too short to time, so a shell loop repeats it.
(defparameter *small-reps* 50)
(defparameter *loop-script*
  (format nil "for ((i = 0; i < ~d; i++)); do \"$0\" \"$@\" || exit 1; done"
          *small-reps*))
(defparameter *pipe-script*
  "set -o pipefail; \"$0\" \"$@\" | wc -c > /dev/null")
(defparameter *pipe-verify-script*
  "set -o pipefail; \"$0\" \"$@\" | cat")

;; (label kind file &rest flags-before-file)
(defparameter *cases*
  '(("plain  src 63M"           :null  "src.txt")
    ("-n     src 63M"           :null  "src.txt"            "-n")
    ("-T     src 63M (no tabs)" :null  "src.txt"            "-T")
    ("plain  mixed 128M"        :null  "cat-mixed-128m.txt")
    ("-n     mixed 128M"        :null  "cat-mixed-128m.txt" "-n")
    ("-b     mixed 128M"        :null  "cat-mixed-128m.txt" "-b")
    ("-s     mixed 128M"        :null  "cat-mixed-128m.txt" "-s")
    ("-E     mixed 128M"        :null  "cat-mixed-128m.txt" "-E")
    ("-T     mixed 128M"        :null  "cat-mixed-128m.txt" "-T")
    ("-TE    mixed 128M"        :null  "cat-mixed-128m.txt" "-TE")
    ("-nbsET mixed 128M"        :null  "cat-mixed-128m.txt" "-nbsET")
    ("plain  mixed > pipe"      :pipe  "cat-mixed-128m.txt")
    ("-n     mixed > pipe"      :pipe  "cat-mixed-128m.txt" "-n")
    ("-T     mixed > pipe"      :pipe  "cat-mixed-128m.txt" "-T")
    ("plain  mixed > file"      :file  "cat-mixed-128m.txt")
    ("-n     mixed > file"      :file  "cat-mixed-128m.txt" "-n")
    ("-T     mixed > file"      :file  "cat-mixed-128m.txt" "-T")
    ("plain  4 KiB"             :small "cat-mixed-4k.txt")
    ("-n     4 KiB"             :small "cat-mixed-4k.txt"   "-n")))

(defun now ()
  "Return the monotonic clock in seconds, with nanosecond resolution."
  (multiple-value-bind (sec nsec)
      (sb-unix::clock-gettime sb-unix::clock-monotonic)
    (+ sec (/ nsec 1d9))))

(defun file-byte-size (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (file-length s)))

(defun strip-env (prefixes env)
  (remove-if (lambda (entry)
               (some (lambda (prefix)
                       (let ((n (length prefix)))
                         (and (>= (length entry) n)
                              (string= entry prefix :end1 n))))
                     prefixes))
             env))

(defun impl-spec ()
  "Return (VALUES BIN EXTRA-PREFIX-ARGS ENV)."
  (let* ((base (strip-env '("LC_ALL=" "LC_CTYPE=" "LANG=" "CAT_NO_SIMD=")
                          (sb-ext:posix-environ)))
         (env (cons "LC_ALL=C" base)))
    (cond
      ((string= *impl* "gnu")
       (values *gnu-cat* nil env))
      ((string= *impl* "ziggy")
       (values *ziggy-bin* nil env))
      ((string= *impl* "cons-1t")
       (values *cat-bin* '("--threads=1") env))
      ((string= *impl* "cons")
       (values *cat-bin* nil env))
      (t (error "Unknown IMPL: ~a" *impl*)))))

(defun run-once (bin args env output)
  (let ((proc (sb-ext:run-program bin args :search nil
                                           :output output
                                           :if-output-exists :supersede
                                           :error *error-output*
                                           :environment env)))
    (let ((code (sb-ext:process-exit-code proc)))
      (unless (zerop code)
        (error "~a ~{~a ~}failed with exit code ~d" bin args code)))))

(defun run-shell (script bin args env output)
  "Run SCRIPT with bash.  The script sees BIN as $0 and ARGS as $@, and its
standard output goes to the file OUTPUT."
  (run-once "/bin/bash" (list* "-c" script bin args) env output))

(defun run-case (kind bin args env out)
  "Do one timed run of BIN with ARGS and the environment ENV.  KIND says
where the output goes, and OUT is the output file used by the :FILE kind."
  (ecase kind
    (:null (run-once bin args env "/dev/null"))
    (:file (run-once bin args env out))
    (:pipe (run-shell *pipe-script* bin args env "/dev/null"))
    (:small (run-shell *loop-script* bin args env "/dev/null"))))

(defun seconds-for (kind bin args env out)
  "Return how many seconds one RUN-CASE with the same arguments takes."
  ;; Freeing the previous output file is not part of the run.
  (when (probe-file out)
    (delete-file out))
  (let ((start (now)))
    (run-case kind bin args env out)
    (- (now) start)))

(defun speed-of (kind bytes bin args env out)
  "Return the best speed in MB/s over *ROUNDS* runs.  BYTES is the input
size, and the other arguments are those of RUN-CASE."
  (/ (* bytes (if (eq kind :small) *small-reps* 1))
     1d6
     (loop repeat *rounds*
           minimize (seconds-for kind bin args env out))))

(defun md5-of (path)
  (let ((out (with-output-to-string (s)
               (sb-ext:run-program "md5sum" (list path) :search t :output s))))
    (subseq out 0 32)))

(defun sum-of (kind bin args env out)
  "Return the md5 sum of the output, sent to the file OUT through a pipe if
KIND is :PIPE.  The other arguments are those of RUN-CASE."
  (if (eq kind :pipe)
      (run-shell *pipe-verify-script* bin args env out)
      (run-once bin args env out))
  (prog1 (md5-of out)
    (delete-file out)))

(defun report-case (spec bin extra-args env out)
  "Run the case SPEC, an element of *CASES*, and print its result line.  BIN,
EXTRA-ARGS and ENV come from IMPL-SPEC, and OUT names a scratch file."
  (destructuring-bind (name kind file . flags) spec
    (let* ((path (namestring (merge-pathnames file *data-dir*)))
           (args (append extra-args flags (list path))))
      (format t "~(~a~)~c~a~c" kind #\Tab name #\Tab)
      (if *verify*
          (format t "~a~%" (sum-of kind bin args env out))
          (format t "~,4f~%"
                  (speed-of kind (file-byte-size path) bin args env out)))
      (finish-output))))

(defun run-cases ()
  "Run every case whose name contains the ONLY filter."
  (multiple-value-bind (bin extra-args env) (impl-spec)
    (let ((out (format nil "~acat-3x3-~d.out" *out-dir* (sb-posix:getpid))))
      (unwind-protect
           (loop with only = (or (sb-ext:posix-getenv "ONLY") "")
                 for spec in *cases*
                 when (search only (first spec))
                   do (report-case spec bin extra-args env out))
        (when (probe-file out)
          (delete-file out))))))

(run-cases)

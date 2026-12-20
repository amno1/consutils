;;;; cut/tests/bench/3x3-worker.lisp -- one worker pass of 3x3.lisp.
;;;;
;;;; Runs every benchmark case with one contender binary and prints:
;;;;   case<TAB>MB/s<TAB>md5
;;;;
;;;; Environment:
;;;;   IMPL     gnu | single | generic | avx512
;;;;   CUT_BIN  path to consutils bin/cut
;;;;   GNU_CUT  path to GNU cut (default: /usr/bin/cut)
;;;;   ROUNDS   timed invocations per case per worker pass (best kept, default: 1)
;;;;   ONLY     optional substring filter on case names

(require :sb-posix)

(defun %ensure-dir (path)
  (if (and (plusp (length path))
           (char= (char path (1- (length path))) #\/))
      (pathname path)
      (pathname (concatenate 'string path "/"))))

(defvar *here* (directory-namestring *load-truename*))
(defvar *data-dir*
  (let ((d (sb-ext:posix-getenv "DATA_DIR")))
    (if (and d (plusp (length d)))
        (%ensure-dir d)
        (merge-pathnames "data/" *here*))))
(defvar *impl* (or (sb-ext:posix-getenv "IMPL") "avx512"))
(defvar *cut-bin*
  (or (sb-ext:posix-getenv "CUT_BIN")
      (namestring (truename (merge-pathnames "../../../bin/cut" *here*)))))
(defvar *gnu-cut* (or (sb-ext:posix-getenv "GNU_CUT") "/usr/bin/cut"))
(defvar *rounds* (parse-integer (or (sb-ext:posix-getenv "ROUNDS") "1")))
(defvar *verify*
  (let ((v (sb-ext:posix-getenv "VERIFY")))
    (and v (plusp (length v)))))

;; (label-template file locale &rest args-before-file)
;; ~a in label-template expands to the actual MiB size tag (e.g. 256M, 128M).
;; Throughput is MB/s (10^6 bytes/s) of input file size.
(defparameter *cases*
  '(("csv    ~a -d, -f1"           "csv-64m.csv"        "C"       "-d," "-f1")
    ("csv    ~a -d, -f2,9"         "csv-64m.csv"        "C"       "-d," "-f2,9")
    ("csv    ~a -d, -f1,2,3"       "csv-64m.csv"        "C"       "-d," "-f1,2,3")
    ("csv    ~a -d, -f3-"          "csv-64m.csv"        "C"       "-d," "-f3-")
    ("csv    ~a -d, -f1,3- -O,"    "csv-64m.csv"        "C"       "-d," "-f1,3-" "-O,")
    ("csv    ~a -d, -f2,5,9 -O|"   "csv-64m.csv"        "C"       "-d," "-f2,5,9" "-O|")
    ("csv    ~a -d, -f2,5 --comp"  "csv-64m.csv"        "C"       "-d," "-f2,5" "--complement")
    ("csv    ~a -d, -s -f2,9"      "csv-64m.csv"        "C"       "-d," "-s" "-f2,9")
    ("short  ~a -d, -f2,6"         "short-32m.csv"      "C"       "-d," "-f2,6")
    ("wide   ~a -f2,6 (tab)"       "wide-64m.tsv"       "C"       "-f2,6")
    ("wide   ~a -f3-  (tab)"       "wide-64m.tsv"       "C"       "-f3-")
    ("bytes  ~a -b1-20"            "bytes-64m.txt"      "C"       "-b1-20")
    ("bytes  ~a -b10-30,50-80"     "bytes-64m.txt"      "C"       "-b10-30,50-80")
    ("long   ~a -d, -f1 -O10"      "long-32m.csv"       "C"       "-d," "-f1" "-O----------")
    ("long   ~a -d, -f2-"          "long-32m.csv"       "C"       "-d," "-f2-")
    ("zero   ~a -z -d: -f2,4"      "zero-32m.bin"       "C"       "-z" "-d:" "-f2,4")
    ("ws     ~a -w -f2,5"          "ws-32m.txt"         "C"       "-w" "-f2,5")
    ("ws     ~a -w=trim -f2,5"     "ws-32m.txt"         "C"       "--whitespace-delimited=trimmed" "-f2,5")
    ("ws     ~a -F2,5"             "ws-32m.txt"         "C"       "-F2,5")
    ("u8-asc ~a -c1-20"            "bytes-64m.txt"      "C.UTF-8" "-c1-20")
    ("u8-asc ~a -b1-20 -n"         "bytes-64m.txt"      "C.UTF-8" "-b1-20" "-n")
    ("utf8   ~a -c1-20"            "utf8-32m.txt"       "C.UTF-8" "-c1-20")
    ("utf8   ~a -b1-20 -n"         "utf8-32m.txt"       "C.UTF-8" "-b1-20" "-n")
    ("u8-del ~a -d— -f2,6"         "utf8-delim-32m.txt" "C.UTF-8" "-d—" "-f2,6")
    ("u8-ws  ~a -w=trim -f2,5"     "utf8-ws-32m.txt"    "C.UTF-8" "--whitespace-delimited=trimmed" "-f2,5")))

(defun format-size-tag (bytes)
  (let ((mib (round bytes #.(* 1024 1024))))
    (format nil "~3dM" mib)))

(defun now ()
  (/ (float (get-internal-real-time) 1d0)
     #.(float internal-time-units-per-second 1d0)))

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

(defun impl-binary-and-env ()
  (let ((base (strip-env '("LC_ALL=" "LC_CTYPE=" "LANG="
                           "CUT_NO_SIMD=" "CUT_THREADS=")
                         (sb-ext:posix-environ))))
    (cond
      ((string= *impl* "gnu")
       (values *gnu-cut* base))
      ((string= *impl* "single")
       (values *cut-bin* (list* "CUT_THREADS=1" base)))
      ((string= *impl* "generic")
       (values *cut-bin* (list* "CUT_NO_SIMD=1" base)))
      ((string= *impl* "avx512")
       (values *cut-bin* base))
      (t (error "Unknown IMPL: ~a" *impl*)))))

(defun run-once (bin args env output)
  (let ((proc (sb-ext:run-program bin args :search nil
                                           :output output
                                           :if-output-exists :supersede
                                           :error *error-output*
                                           :environment env)))
    (unless (zerop (sb-ext:process-exit-code proc))
      (error "~a ~{~a ~}failed with exit code ~d"
             bin args (sb-ext:process-exit-code proc)))))

(defun md5-of (path)
  (let ((out (with-output-to-string (s)
               (sb-ext:run-program "md5sum" (list path) :search t :output s))))
    (subseq out 0 32)))

(multiple-value-bind (bin env) (impl-binary-and-env)
  (let ((only (or (sb-ext:posix-getenv "ONLY") ""))
        (tmp (format nil "/tmp/cut-3x3-~d.out" (sb-posix:getpid))))
    (unwind-protect
         (loop for (template file locale . flags) in *cases*
               for path = (namestring (merge-pathnames file *data-dir*))
               for bytes = (file-byte-size path)
               for name = (format nil template (format-size-tag bytes))
               when (search only name)
                 do (let ((args (append flags (list path)))
                          (case-env (cons (format nil "LC_ALL=~a" locale) env)))
                      (cond
                        (*verify*
                         (run-once bin args case-env tmp)
                         (let ((sum (prog1 (md5-of tmp) (delete-file tmp))))
                           (format t "~a~c~a~%" name #\Tab sum)))
                        (t
                         (let ((best-elapsed most-positive-double-float))
                           (dotimes (k *rounds*)
                             (let ((t0 (now)))
                               (run-once bin args case-env "/dev/null")
                               (let ((dt (- (now) t0)))
                                 (when (< dt best-elapsed)
                                   (setf best-elapsed dt)))))
                           (format t "~a~c~,2f~%"
                                   name #\Tab (/ bytes 1d6 best-elapsed)))))
                      (finish-output)))
      (ignore-errors (delete-file tmp)))))

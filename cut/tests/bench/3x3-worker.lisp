;;;; cut/tests/bench/3x3-worker.lisp -- one worker pass of 3x3.lisp.
;;;;
;;;; Runs every benchmark case with one contender binary and prints:
;;;;   case<TAB>MB/s<TAB>md5
;;;;
;;;; Environment:
;;;;   IMPL     gnu | generic | avx512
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

;; (prefix file suffix &rest args-before-file)
;; Size label is formatted from actual input bytes in MiB.
;; Throughput is MB/s (10^6 bytes/s) of input file size.
(defparameter *cases*
  '(("csv  " "csv-64m.csv"   "-d, -f1"          "-d," "-f1")
    ("csv  " "csv-64m.csv"   "-d, -f2,9"        "-d," "-f2,9")
    ("csv  " "csv-64m.csv"   "-d, -f1,2,3"      "-d," "-f1,2,3")
    ("csv  " "csv-64m.csv"   "-d, -f3-"         "-d," "-f3-")
    ("csv  " "csv-64m.csv"   "-d, -f1,3- -O,"   "-d," "-f1,3-" "-O,")
    ("csv  " "csv-64m.csv"   "-d, -f2,5,9 -O|"  "-d," "-f2,5,9" "-O|")
    ("csv  " "csv-64m.csv"   "-d, -f2,5 --comp" "-d," "-f2,5" "--complement")
    ("csv  " "csv-64m.csv"   "-d, -s -f2,9"     "-d," "-s" "-f2,9")
    ("short" "short-32m.csv" "-d, -f2,6"        "-d," "-f2,6")
    ("wide " "wide-64m.tsv"  "-f2,6 (tab)"      "-f2,6")
    ("wide " "wide-64m.tsv"  "-f3-  (tab)"      "-f3-")
    ("bytes" "bytes-64m.txt" "-b1-20"           "-b1-20")
    ("bytes" "bytes-64m.txt" "-b10-30,50-80"    "-b10-30,50-80")
    ("long " "long-32m.csv"  "-d, -f1 -O10"     "-d," "-f1" "-O----------")
    ("long " "long-32m.csv"  "-d, -f2-"         "-d," "-f2-")
    ("zero " "zero-32m.bin"  "-z -d: -f2,4"     "-z" "-d:" "-f2,4")))

(defun format-case-name (prefix bytes suffix)
  (format nil "~a ~3dM ~a" prefix (round bytes #.(* 1024 1024)) suffix))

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
  (let ((base (strip-env '("LC_ALL=" "CUT_NO_SIMD=") (sb-ext:posix-environ))))
    (cond
      ((string= *impl* "gnu")
       (values *gnu-cut* (list* "LC_ALL=C" base)))
      ((string= *impl* "generic")
       (values *cut-bin* (list* "LC_ALL=C" "CUT_NO_SIMD=1" base)))
      ((string= *impl* "avx512")
       (values *cut-bin* (list* "LC_ALL=C" base)))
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
         (loop for (prefix file suffix . flags) in *cases*
               for path = (namestring (merge-pathnames file *data-dir*))
               for bytes = (file-byte-size path)
               for name = (format-case-name prefix bytes suffix)
               when (search only name)
                 do (let ((args (append flags (list path))))
                      (cond
                        (*verify*
                         (run-once bin args env tmp)
                         (let ((sum (prog1 (md5-of tmp) (delete-file tmp))))
                           (format t "~a~c~a~%" name #\Tab sum)))
                        (t
                         (let ((best-elapsed most-positive-double-float))
                           (dotimes (k *rounds*)
                             (let ((t0 (now)))
                               (run-once bin args env "/dev/null")
                               (let ((dt (- (now) t0)))
                                 (when (< dt best-elapsed)
                                   (setf best-elapsed dt)))))
                           (format t "~a~c~,2f~%"
                                   name #\Tab (/ bytes 1d6 best-elapsed)))))
                      (finish-output)))
      (ignore-errors (delete-file tmp)))))

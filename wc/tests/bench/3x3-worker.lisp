;;;; wc/tests/bench/3x3-worker.lisp -- one worker pass of 3x3.lisp for wordcount.
;;;;
;;;; Runs every benchmark case with one contender and prints:
;;;;   case<TAB>GiB/s<TAB>counts-signature
;;;;
;;;; Environment:
;;;;   IMPL      gnu | swar | avx2 | avx512 | avx512-mt
;;;;   WC_BIN    path to consutils bin/wc (default: ../../../bin/wc)
;;;;   GNU_WC    path to GNU wc (default: /usr/bin/wc)
;;;;   THREADS   thread count for avx512-mt (default: 8)
;;;;   ROUNDS    timed invocations per case per worker run (best kept, default: 3)
;;;;   ONLY      optional substring filter on case names

(defvar *here* (directory-namestring *load-truename*))
(defvar *data-dir* (merge-pathnames "data/" *here*))
(defvar *impl* (or (sb-ext:posix-getenv "IMPL") "avx512"))
(defvar *wc-bin*
  (or (sb-ext:posix-getenv "WC_BIN")
      (namestring (truename (merge-pathnames "../../../bin/wc" *here*)))))
(defvar *gnu-wc* (or (sb-ext:posix-getenv "GNU_WC") "/usr/bin/wc"))
(defvar *threads* (parse-integer (or (sb-ext:posix-getenv "THREADS") "8")))
(defvar *rounds* (parse-integer (or (sb-ext:posix-getenv "ROUNDS") "1")))

(defparameter *cases*
  '(("lw  plato-en 64m"       "-lw"  "bench-plato-en-64m.txt")
    ("lw  plato-el 64m"       "-lw"  "bench-plato-el-64m.txt")
    ("lw  ell-poly 64m"       "-lw"  "bench-ell-poly-64m.txt")
    ("lw  hugo-fr-typo 64m"   "-lw"  "bench-hugo-fr-typo-64m.txt")
    ("lw  cyrillic 64m"       "-lw"  "bench-cyrillic-64m.txt")
    ("lw  hongloumeng 64m"    "-lw"  "bench-hongloumeng-64m.txt")
    ("lw  wagahai-jp 64m"     "-lw"  "bench-wagahai-jp-64m.txt")
    ("lw  udhr-all 64m"       "-lw"  "bench-udhr-all-64m.txt")
    ("lw  emoji 64m"          "-lw"  "bench-emoji-64m.txt")
    ("lw  stress-all 64m"     "-lw"  "bench-stress-all-64m.txt")
    ("lwm plato-en 64m"       "-lwm" "bench-plato-en-64m.txt")
    ("lwm ell-poly 64m"       "-lwm" "bench-ell-poly-64m.txt")
    ("lwm wagahai-jp 64m"     "-lwm" "bench-wagahai-jp-64m.txt")
    ("lwm stress-all 64m"     "-lwm" "bench-stress-all-64m.txt")))

(defun now ()
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ sec (/ usec 1d6))))

(defun utf8-clean-env ()
  (let ((base (remove-if
               (lambda (entry)
                 (let ((eq-pos (position #\= entry)))
                   (and eq-pos
                        (member (subseq entry 0 eq-pos)
                                '("LC_ALL" "LC_CTYPE" "LANG" "POSIXLY_CORRECT")
                                :test #'string=))))
               (sb-ext:posix-environ))))
    (list* "LC_ALL=C.UTF-8" "LANG=C.UTF-8" base)))

(defun impl-command (flags path)
  "Return (VALUES PROGRAM ARGS) for *IMPL* on PATH with FLAGS."
  (cond
    ((string= *impl* "gnu")
     (values *gnu-wc* (list flags path)))
    ((string= *impl* "swar")
     (values *wc-bin*
             (list flags "--implementation=generic" "--number-threads=1" path)))
    ((string= *impl* "avx2")
     (values *wc-bin*
             (list flags "--implementation=avx2" "--number-threads=1" path)))
    ((string= *impl* "avx512")
     (values *wc-bin*
             (list flags "--implementation=avx512" "--number-threads=1" path)))
    ((string= *impl* "avx512-mt")
     (values *wc-bin*
             (list flags "--implementation=avx512"
                   (format nil "--number-threads=~D" *threads*)
                   path)))
    (t (error "Unknown IMPL: ~a" *impl*))))

(defun normalize-counts (stdout-str)
  "Collapse whitespace on the count columns (dropping trailing filename)."
  (let ((tokens '())
        (len (length stdout-str))
        (i 0))
    (loop while (< i len) do
      (loop while (and (< i len)
                       (member (char stdout-str i)
                               '(#\Space #\Tab #\Newline #\Return)))
            do (incf i))
      (when (< i len)
        (let ((start i))
          (loop while (and (< i len)
                           (not (member (char stdout-str i)
                                        '(#\Space #\Tab #\Newline #\Return))))
                do (incf i))
          (push (subseq stdout-str start i) tokens))))
    (let ((ordered (nreverse tokens)))
      ;; drop final token (file path)
      (format nil "~{~a~^:~}" (butlast ordered)))))

(defun run-timed (program args env size-bytes)
  "Run PROGRAM once cleanly and verify counts; then keep best of *ROUNDS*."
  (let ((err (make-string-output-stream))
        (out (make-string-output-stream)))
    (let ((proc (sb-ext:run-program program args :search t :environment env
                                                 :output out :error err)))
      (unless (zerop (sb-ext:process-exit-code proc))
        (error "~a ~{~a ~}failed: ~a" program args (get-output-stream-string err))))
    (let ((sig (normalize-counts (get-output-stream-string out)))
          (best-sec 1d9)
          (gib (/ (float size-bytes 1d0) (* 1024d0 1024d0 1024d0))))
      (dotimes (k *rounds*)
        (let ((t0 (now)))
          (let ((proc (sb-ext:run-program program args :search t :environment env
                                                       :output nil :error nil)))
            (unless (zerop (sb-ext:process-exit-code proc))
              (error "~a timed run failed" program)))
          (setf best-sec (min best-sec (- (now) t0)))))
      (values (/ gib best-sec) sig))))

(let ((env (utf8-clean-env))
      (only (or (sb-ext:posix-getenv "ONLY") "")))
  (loop for (name flags file) in *cases*
        when (search only name)
          do (let ((path (namestring (merge-pathnames file *data-dir*))))
               (unless (probe-file path)
                 (error "Missing benchmark file ~a (run make-data.sh first)" path))
               (let ((size (with-open-file (s path :element-type '(unsigned-byte 8))
                             (file-length s))))
                 (multiple-value-bind (prog args) (impl-command flags path)
                   (multiple-value-bind (gibs sig) (run-timed prog args env size)
                     (format t "~a~c~,3f~c~a~%" name #\Tab gibs #\Tab sig)
                     (finish-output)))))))

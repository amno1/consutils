;;;; basenc/tests/bench/3x3-cli-worker.lisp -- one worker pass of 3x3-cli.lisp.
;;;;
;;;; Runs every benchmark case with one contender binary and prints:
;;;;   case<TAB>MB/s<TAB>md5
;;;;
;;;; Environment:
;;;;   IMPL        gnu | generic | avx512
;;;;   BASENC_BIN  path to consutils AVX-512 bin/basenc
;;;;   GENERIC_BIN path to consutils BASENC_NO_SIMD=1 basenc binary
;;;;   GNU_BASENC  path to GNU basenc (default: /usr/bin/basenc)
;;;;   ROUNDS      timed invocations per case per worker pass (best kept, default: 3)
;;;;   ONLY        optional substring filter on case names

(require :sb-posix)

(defvar *here* (directory-namestring *load-truename*))
(defvar *data-dir* (merge-pathnames "data/" *here*))
(defvar *impl* (or (sb-ext:posix-getenv "IMPL") "avx512"))
(defvar *basenc-bin*
  (or (sb-ext:posix-getenv "BASENC_BIN")
      (namestring (truename (merge-pathnames "../../../bin/basenc" *here*)))))
(defvar *generic-bin*
  (or (sb-ext:posix-getenv "GENERIC_BIN")
      (namestring (merge-pathnames "basenc-generic" *here*))))
(defvar *gnu-basenc* (or (sb-ext:posix-getenv "GNU_BASENC") "/usr/bin/basenc"))
(defvar *rounds* (parse-integer (or (sb-ext:posix-getenv "ROUNDS") "1")))

;; (case-label . args-list): speeds are MB/s of input for encode, MB/s of
;; decoded output for decode.
(defparameter *cases*
  '(("base64    enc 64MiB -w 76"    "--base64"    "-w" "76" "random-64m.bin"  67108864)
    ("base64    enc 64MiB -w 0"     "--base64"    "-w" "0"  "random-64m.bin"  67108864)
    ("base64    dec 16MiB w76"      "--base64"    "-d" nil  "random-16m.b64"  16777216)
    ("base64    dec 16MiB -w0"      "--base64"    "-d" nil  "random-16m.b64nw" 16777216)
    ("base64url enc 64MiB -w 76"    "--base64url" "-w" "76" "random-64m.bin"  67108864)
    ("base64url enc 64MiB -w 0"     "--base64url" "-w" "0"  "random-64m.bin"  67108864)
    ("base64url dec 16MiB w76"      "--base64url" "-d" nil  "random-16m.b64u" 16777216)
    ("base32    enc 64MiB -w 76"    "--base32"    "-w" "76" "random-64m.bin"  67108864)
    ("base32    enc 64MiB -w 0"     "--base32"    "-w" "0"  "random-64m.bin"  67108864)
    ("base32    dec 16MiB w76"      "--base32"    "-d" nil  "random-16m.b32"  16777216)
    ("base32    dec 16MiB -w0"      "--base32"    "-d" nil  "random-16m.b32nw" 16777216)
    ("base32hex enc 64MiB -w 76"    "--base32hex" "-w" "76" "random-64m.bin"  67108864)
    ("base32hex dec 16MiB w76"      "--base32hex" "-d" nil  "random-16m.b32h" 16777216)
    ("base16    enc 64MiB -w 76"    "--base16"    "-w" "76" "random-64m.bin"  67108864)
    ("base16    enc 64MiB -w 0"     "--base16"    "-w" "0"  "random-64m.bin"  67108864)
    ("base16    dec 16MiB w76"      "--base16"    "-d" nil  "random-16m.b16"  16777216)
    ("base16    dec 16MiB -w0"      "--base16"    "-d" nil  "random-16m.b16nw" 16777216)
    ("base2msbf enc 16MiB -w 76"    "--base2msbf" "-w" "76" "random-16m.bin"  16777216)
    ("base2msbf enc 16MiB -w 0"     "--base2msbf" "-w" "0"  "random-16m.bin"  16777216)
    ("base2msbf dec  8MiB w76"      "--base2msbf" "-d" nil  "random-8m.b2"    8388608)
    ("base2msbf dec  8MiB -w0"      "--base2msbf" "-d" nil  "random-8m.b2nw"  8388608)
    ("base2lsbf enc 16MiB -w 0"     "--base2lsbf" "-w" "0"  "random-16m.bin"  16777216)
    ("base2lsbf dec  8MiB w76"      "--base2lsbf" "-d" nil  "random-8m.b2l"   8388608)
    ("z85       enc 64MiB -w 76"    "--z85"       "-w" "76" "random-64m.bin"  67108864)
    ("z85       enc 64MiB -w 0"     "--z85"       "-w" "0"  "random-64m.bin"  67108864)
    ("z85       dec 16MiB w76"      "--z85"       "-d" nil  "random-16m.z85"  16777216)
    ("z85       dec 16MiB -w0"      "--z85"       "-d" nil  "random-16m.z85nw" 16777216)
    ("base58    enc 64KiB -w 0"     "--base58"    "-w" "0"  "random-64k.bin"  65536)
    ("base58    dec 64KiB w76"      "--base58"    "-d" nil  "random-64k.b58"  65536)))

(defun now ()
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ sec (/ usec 1d6))))

(defun impl-binary ()
  (cond
    ((string= *impl* "gnu") *gnu-basenc*)
    ((string= *impl* "generic") *generic-bin*)
    ((string= *impl* "avx512") *basenc-bin*)
    (t (error "Unknown IMPL: ~a" *impl*))))

(defun run-once (bin args output)
  (let ((proc (sb-ext:run-program bin args :search nil
                                           :output output
                                           :if-output-exists :supersede
                                           :error *error-output*)))
    (unless (zerop (sb-ext:process-exit-code proc))
      (error "~a ~{~a ~}failed with exit code ~d"
             bin args (sb-ext:process-exit-code proc)))))

(defun md5-of (path)
  (let ((out (with-output-to-string (s)
               (sb-ext:run-program "md5sum" (list path) :search t :output s))))
    (subseq out 0 32)))

(let ((only (or (sb-ext:posix-getenv "ONLY") ""))
      (bin (impl-binary))
      (tmp (format nil "/tmp/basenc-3x3-cli-~d.out" (sb-posix:getpid))))
  (unwind-protect
       (loop for (name enc-flag op-flag op-arg file bytes) in *cases*
             when (search only name)
               do (let* ((path (namestring (merge-pathnames file *data-dir*)))
                         (args (append (list enc-flag op-flag)
                                       (when op-arg (list op-arg))
                                       (list path)))
                         (sum (progn
                                (run-once bin args tmp)
                                (prog1 (md5-of tmp) (delete-file tmp))))
                         (best-elapsed most-positive-double-float))
                    (dotimes (k *rounds*)
                      (let ((t0 (now)))
                        (run-once bin args "/dev/null")
                        (let ((dt (- (now) t0)))
                          (when (< dt best-elapsed)
                            (setf best-elapsed dt)))))
                    (format t "~a~c~,2f~c~a~%"
                            name #\Tab (/ bytes 1d6 best-elapsed) #\Tab sum)
                    (finish-output)))
    (ignore-errors (delete-file tmp))))

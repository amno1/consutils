;;;; tests/bench/3x3-worker.lisp -- one process of 3x3.lisp: encodes the cases
;;;; with one implementation and prints "case<TAB>MB/s<TAB>checksum" lines.
;;;;
;;;; Environment:
;;;;   IMPL=lisp   encode with the basenc tree in DIR (an ASDF directory)
;;;;   IMPL=c      simdutf (libsimdutf.so) for the array cases, GNU base64 (the
;;;;               one on PATH, or $GNU_BASE64) for the command line cases
;;;;   ROUNDS, TARGET   rounds per case (best kept) and input bytes per round
;;;;   ONLY=text   only the cases whose name contains the text
;;;;
;;;; The kinds of case, speed in MB/s of input (of decoded output for decode):
;;;;   decode the same for decoding: BASENC:DECODE-BASE64 on the text of a byte
;;;;          array, and `base64 -d FILE > /dev/null' on 16 MiB of text, in
;;;;          lines of 76 and in one line; the C side is simdutf through shim.c
;;;;          (libb64shim.so, made by make-data.sh) and GNU base64 -d
;;;;   into   encode into an output array that exists already, which is what a
;;;;          caller that reuses its buffer sees: BASENC:ENCODE-BASE64-INTO, and
;;;;          for the old tree, which has no such function, ENCODE-BASE64 and a
;;;;          copy; simdutf for C
;;;;   array  ENCODE-BASE64 on a Lisp byte array, returning a fresh output array
;;;;          (so every implementation pays for the allocation)
;;;;   cli    what `base64 -w N FILE > /dev/null' does: BASENC:RUN in this
;;;;          process, stdout redirected to /dev/null, for the Lisp trees; the
;;;;          real program, started for each run, for C, less the time it takes
;;;;          to start and exit on an empty input, so that process start-up does
;;;;          not count against it (the Lisp trees are measured in-process)

(require :asdf)
(require :sb-posix)

(defvar *impl* (or (sb-ext:posix-getenv "IMPL") "lisp"))
(defvar *here* (directory-namestring *load-truename*))
(defvar *rounds* (parse-integer (or (sb-ext:posix-getenv "ROUNDS") "3")))
(defvar *target* (parse-integer (or (sb-ext:posix-getenv "TARGET") "60000000")))
(defvar *gnu-base64* (or (sb-ext:posix-getenv "GNU_BASE64") "base64"))

(defparameter *cases*
  '(("into 1KiB"         :into 1024)
    ("into 64KiB"        :into 65536)
    ("into 1MiB"         :into 1048576)
    ("array 1KiB"        :array 1024)
    ("array 64KiB"       :array 65536)
    ("array 1MiB"        :array 1048576)
    ("cli 64MiB -w 76"   :cli "random-64m.bin" 76)
    ("cli 64MiB -w 0"    :cli "random-64m.bin" 0)
    ("decode 1KiB"       :dec-array 1024)
    ("decode 64KiB"      :dec-array 65536)
    ("decode 1MiB"       :dec-array 1048576)
    ("decode cli 16MiB lines of 76" :dec-cli "random-16m.b64"   16777216)
    ("decode cli 16MiB one line"    :dec-cli "random-16m.b64nw" 16777216)))

(if (string= *impl* "lisp")
    (progn
      (asdf:load-asd
       (merge-pathnames "basenc.asd" (uiop:ensure-directory-pathname
                                      (sb-ext:posix-getenv "DIR"))))
      (let ((real-error *error-output*))
        (handler-bind ((warning #'muffle-warning)
                       (sb-ext:compiler-note #'muffle-warning)
                       (error (lambda (c)
                                (format real-error "~&load failed: ~a~%" c)
                                (sb-ext:exit :code 1 :abort t))))
          (let ((*error-output* (make-broadcast-stream))
                (*standard-output* (make-broadcast-stream)))
            (asdf:load-system "basenc/common")))))
    (progn
      (sb-alien:load-shared-object
       (or (sb-ext:posix-getenv "LIBSIMDUTF") "libsimdutf.so"))
      (sb-alien:load-shared-object (merge-pathnames "libb64shim.so" *here*))))

(defun now ()
  (multiple-value-bind (sec usec) (sb-ext:get-time-of-day)
    (+ sec (/ usec 1d6))))

(defun random-input (n)
  "N bytes from a fixed-seed generator."
  (let ((v (make-array n :element-type '(unsigned-byte 8)))
        (state (sb-ext:seed-random-state 12345)))
    (dotimes (i n v) (setf (aref v i) (random 256 state)))))

(defun checksum (out)
  (declare (type (simple-array (unsigned-byte 8) (*)) out) (optimize speed))
  (let ((h 0))
    (declare (type (unsigned-byte 32) h))
    (dotimes (i (length out) h)
      (setf h (logand (+ (* h 31) (aref out i)) #xffffffff)))))

(defun c-encode (in)
  (declare (type (simple-array (unsigned-byte 8) (*)) in))
  (let ((out (make-array (* 4 (ceiling (length in) 3))
                         :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (in out)
      (sb-alien:alien-funcall
       (sb-alien:extern-alien "simdutf_binary_to_base64"
                              (function sb-alien:unsigned-long
                                        sb-sys:system-area-pointer
                                        sb-alien:unsigned-long
                                        sb-sys:system-area-pointer
                                        sb-alien:int))
       (sb-sys:vector-sap in) (length in) (sb-sys:vector-sap out) 0))
    out))

(defun c-encode-into (in out)
  (declare (type (simple-array (unsigned-byte 8) (*)) in out))
  (sb-sys:with-pinned-objects (in out)
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "simdutf_binary_to_base64"
                            (function sb-alien:unsigned-long
                                      sb-sys:system-area-pointer
                                      sb-alien:unsigned-long
                                      sb-sys:system-area-pointer sb-alien:int))
     (sb-sys:vector-sap in) (length in) (sb-sys:vector-sap out) 0))
  out)

(defun reference-encode (bytes)
  "The base64 text of BYTES, in a plain loop that does not depend on any
implementation under test."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes))
  (let* ((alphabet
          "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
         (n (length bytes))
         (out (make-array (* 4 (ceiling n 3)) :element-type '(unsigned-byte 8)
                          :initial-element 61)))
    (loop for i from 0 below n by 3
          for o from 0 by 4
          do (let* ((b0 (aref bytes i))
                    (b1 (if (< (+ i 1) n) (aref bytes (+ i 1)) 0))
                    (b2 (if (< (+ i 2) n) (aref bytes (+ i 2)) 0))
                    (v (logior (ash b0 16) (ash b1 8) b2)))
               (setf (aref out o)
                     (char-code (char alphabet (ldb (byte 6 18) v)))
                     (aref out (+ o 1))
                     (char-code (char alphabet (ldb (byte 6 12) v))))
               (when (< (+ i 1) n)
                 (setf (aref out (+ o 2))
                       (char-code (char alphabet (ldb (byte 6 6) v)))))
               (when (< (+ i 2) n)
                 (setf (aref out (+ o 3))
                       (char-code (char alphabet (ldb (byte 6 0) v)))))))
    out))

(defun c-decode (text)
  (declare (type (simple-array (unsigned-byte 8) (*)) text))
  (let ((out (make-array (+ 3 (* 3 (floor (length text) 4)))
                         :element-type '(unsigned-byte 8)))
        (count 0))
    (sb-sys:with-pinned-objects (text out)
      (setf count (sb-alien:alien-funcall
                   (sb-alien:extern-alien "shim_base64_decode"
                                          (function sb-alien:unsigned-long
                                                    sb-sys:system-area-pointer
                                                    sb-alien:unsigned-long
                                                    sb-sys:system-area-pointer))
                   (sb-sys:vector-sap text) (length text)
                   (sb-sys:vector-sap out))))
    (when (= count (ldb (byte 64 0) -1)) (error "simdutf: invalid base64"))
    (if (= count (length out))
        out
        (sb-kernel:%shrink-vector out count))))

(defun basenc-sym (name)
  "Resolve implementation symbol NAME in BASENC.CLI (new) or BASENC (baseline)."
  (find-symbol name (if (find-package "BASENC.CLI") "BASENC.CLI" "BASENC")))

(defun dec-array-job (n)
  (let* ((raw (random-input n))
         (text (reference-encode raw))
         (fn (if (string= *impl* "c")
                 (lambda () (c-decode text))
                 (let ((decode (symbol-function (basenc-sym "DECODE-BASE64"))))
                   (lambda () (funcall decode text))))))
    (values fn n (lambda () (let ((out (funcall fn)))
                              (unless (equalp out raw)
                                (error "decoded bytes differ from the input"))
                              (format nil "~x" (checksum out)))))))

(defun call-with-stdout-to (path fn)
  "Call FN with file descriptor 1 pointing at PATH."
  (finish-output)
  (let ((saved (sb-posix:dup 1))
        (fd (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-creat
                                        sb-posix:o-trunc) #o644)))
    (unwind-protect
         (progn (sb-posix:dup2 fd 1) (sb-posix:close fd) (funcall fn))
      (sb-posix:dup2 saved 1)
      (sb-posix:close saved))))

(defun md5-of (path)
  (let ((out (with-output-to-string (s)
               (sb-ext:run-program "md5sum" (list path) :search t :output s))))
    (subseq out 0 32)))

(defun dec-cli-job (file decoded)
  (let* ((path
          (namestring (merge-pathnames file (merge-pathnames "data/" *here*))))
         (tmp (format nil "/tmp/basenc-3x3-~d.out" (sb-posix:getpid))))
    (flet ((verify-tmp (run-fn)
             (funcall run-fn tmp)
             (unwind-protect
                  (let ((actual (with-open-file (s tmp :element-type '(unsigned-byte 8))
                                  (file-length s))))
                    (unless (= actual decoded)
                      (error "decoded size mismatch on ~a: expected ~d, got ~d"
                             file decoded actual))
                    (md5-of tmp))
               (ignore-errors (delete-file tmp)))))
      (if (string= *impl* "c")
          (flet ((run (output &optional (file path))
                   (sb-ext:run-program *gnu-base64* (list "-d" file) :search t
                                       :output output :error nil)))
            (values (lambda () (run nil)) decoded
                    (lambda () (verify-tmp #'run))
                    (loop repeat 30
                          minimize (let ((t0 (now))) (run nil "/dev/null")
                                        (- (now) t0)))))
          (let* ((config (funcall (symbol-function
                                   (basenc-sym "MAKE-BASENC-CONFIG"))
                                  :mode :base64 :encoding-type :base64 :decode t
                                  :infile path))
                 (run (symbol-function (basenc-sym "RUN")))
                 (fn (lambda () (unless (eql 0 (funcall run config))
                                  (error "basenc failed")))))
            (values (lambda () (call-with-stdout-to "/dev/null" fn)) decoded
                    (lambda () (verify-tmp (lambda (p) (call-with-stdout-to p fn))))))))))

(defun array-job (n)
  "(values thunk bytes verify): THUNK encodes once, VERIFY returns a checksum."
  (let ((in (random-input n)))
    (let ((fn (if (string= *impl* "c")
                  (lambda () (c-encode in))
                  (let ((encode (symbol-function (basenc-sym "ENCODE-BASE64"))))
                    (lambda () (funcall encode in))))))
      (values fn n (lambda () (format nil "~x" (checksum (funcall fn))))))))

(defun into-job (n)
  (let* ((in (random-input n))
         (out (make-array (* 4 (ceiling n 3)) :element-type '(unsigned-byte 8)))
         (fn (if (string= *impl* "c")
                 (lambda () (c-encode-into in out))
                 (let ((into (basenc-sym "ENCODE-BASE64-INTO")))
                   (if (and into (fboundp into))
                       ;; compiled here, with the types known, as a caller would
                       ;; have it
                       (let ((f (compile nil `(lambda (in out)
                                                (declare
                                                 (type
                                                  (simple-array (unsigned-byte
                                                                 8) (*)) in out)
                                                 (optimize speed))
                                                (,into in out)
                                                out))))
                         (lambda () (funcall f in out)))
                       (let ((encode (symbol-function
                                      (basenc-sym "ENCODE-BASE64"))))
                         (lambda () (replace out (funcall encode in)))))))))
    (values fn n (lambda () (funcall fn) (format nil "~x" (checksum out))))))

(defun cli-job (file wrap)
  (let* ((path
          (namestring (merge-pathnames file (merge-pathnames "data/" *here*))))
         (n (with-open-file (s path :element-type '(unsigned-byte 8))
              (file-length s)))
         (tmp (format nil "/tmp/basenc-3x3-~d.out" (sb-posix:getpid))))
    (if (string= *impl* "c")
        (flet ((run (output &optional (file path))
                 (sb-ext:run-program *gnu-base64*
                                     (list "-w" (princ-to-string wrap) file)
                                     :search t :output output :error nil)))
          (values (lambda () (run nil))
                  n
                  (lambda ()
                    (run tmp)
                    (prog1 (md5-of tmp) (delete-file tmp)))
                  ;; seconds per run that are not encoding
                  (loop repeat 30
                        minimize (let ((t0 (now))) (run nil "/dev/null")
                                      (- (now) t0)))))
        (let* ((config (funcall (symbol-function
                                 (basenc-sym "MAKE-BASENC-CONFIG"))
                                :mode :base64 :encoding-type :base64
                                :wrap-column wrap :infile path))
               (run (symbol-function (basenc-sym "RUN")))
               (fn (lambda ()
                     (unless (eql 0 (funcall run config))
                       (error "basenc failed")))))
          (values (lambda () (call-with-stdout-to "/dev/null" fn))
                  n
                  (lambda ()
                    (call-with-stdout-to tmp fn)
                    (prog1 (md5-of tmp) (delete-file tmp))))))))

(let ((only (or (sb-ext:posix-getenv "ONLY") "")))
  (loop for (name kind . args) in *cases*
        when (search only name)
          do (multiple-value-bind (fn n verify overhead)
                 (ecase kind
                   (:array (array-job (first args)))
                   (:into (into-job (first args)))
                   (:dec-array (dec-array-job (first args)))
                   (:dec-cli (dec-cli-job (first args) (second args)))
                   (:cli (cli-job (first args) (second args))))
               (let* ((reps (max 1 (floor *target* n)))
                      (reps (if (member kind '(:array :into :dec-array))
                                (max 5 reps) reps))
                      (best 0d0)
                      (sum (funcall verify)))           ; warm-up and check
                 (dotimes (k *rounds*)
                   (let ((t0 (now)))
                     (dotimes (i reps) (funcall fn))
                     (setf best (max best (/ (* reps n) 1d6
                                             (- (now) t0
                                                (* reps (or overhead 0))))))))
                 (format t "~a~c~,2f~c~a~%" name #\Tab best #\Tab sum)
                 (finish-output)))))

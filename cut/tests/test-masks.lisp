;;; Checks the mask kernels and the scanner of cut against the scalar code.
;;;
;;;   sbcl --load tests/test-masks.lisp
;;;   sbcl --eval '(defvar cl-user::*backend-override* :avx2)' --load tests/test-masks.lisp
;;;
;;; The backend of cons-re is looked up when cut is compiled, so setting it
;;; before CUT/API is loaded with :force T tests the other width.

(require :asdf)
(asdf:load-asd (merge-pathnames "../cut.asd" *load-truename*))
(asdf:load-system "cons-re")
(when (boundp 'cl-user::*backend-override*)
  (setf cons-re::*regex-simd-backend* (symbol-value 'cl-user::*backend-override*)))
(asdf:load-system "cut/api" :force t)

(in-package :cut.api)

(defun random-octets (n alphabet)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v)
      (setf (aref v i) (aref alphabet (random (length alphabet)))))))

(defun vector-word-values (sap base nl-byte dl-byte &optional (tier (simd-tier)))
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum base)
           (type (unsigned-byte 8) nl-byte dl-byte))
  (case tier
    #+cut-avx512bw
    (:avx512
     (let ((cn (%broadcast-8/tier :avx512 nl-byte))
           (cd (%broadcast-8/tier :avx512 dl-byte)))
       (%with-loaded-word/tier :avx512 (v0 v1 sap base)
         (values (%loaded-mask/tier :avx512 v0 v1 cn)
                 (%loaded-mask/tier :avx512 v0 v1 cd)))))
    #+cut-avx2
    (:avx2
     (let ((cn (%broadcast-8/tier :avx2 nl-byte))
           (cd (%broadcast-8/tier :avx2 dl-byte)))
       (%with-loaded-word/tier :avx2 (v0 v1 sap base)
         (values (%loaded-mask/tier :avx2 v0 v1 cn)
                 (%loaded-mask/tier :avx2 v0 v1 cd)))))
    (:swar
     (let ((cn (%broadcast-8/tier :swar nl-byte))
           (cd (%broadcast-8/tier :swar dl-byte)))
       (%with-loaded-word/tier :swar (v0 v1 sap base)
         (values (%loaded-mask/tier :swar v0 v1 cn)
                 (%loaded-mask/tier :swar v0 v1 cd)))))
    (t (values 0 0))))

(defun check-masks (&optional (trials 3000))
  (when (simd-tier)
    (loop repeat trials
          do (let* ((n (+ 64 (random 400)))
                    (data (random-octets n #(10 44 97 98)))
                    (words (floor n 64)))
               (sb-sys:with-pinned-objects (data)
                 (let ((sap (sb-sys:vector-sap data)))
                   (dotimes (w words)
                     (let ((base (* w 64)))
                       (multiple-value-bind (vnl vdl)
                           (vector-word-values sap base 10 44)
                         (multiple-value-bind (snl sdl)
                             (%scalar-word-values sap base (+ base 64) 10 44)
                           (unless (and (= vnl snl) (= vdl sdl))
                             (error "masks differ at word ~d for n = ~d" w n)))))))))))
  t)

(defun cut-bytes (plan data &key (buf-size (+ 64 (random 200))))
  "What cutting DATA as PLAN writes, as bytes."
  (let ((in (format nil "/tmp/cut-masks-in-~d" (sb-posix:getpid)))
        (out (format nil "/tmp/cut-masks-out-~d" (sb-posix:getpid))))
    (with-open-file (s in :direction :output :if-exists :supersede
                          :element-type '(unsigned-byte 8))
      (write-sequence data s))
    (let ((ifd (sb-posix:open in sb-posix:o-rdonly))
          (ofd (sb-posix:open out (logior sb-posix:o-wronly sb-posix:o-creat
                                          sb-posix:o-trunc)
                              #o600)))
      (unwind-protect
           (with-outbuf (buf ofd)
             ;; A small buffer makes the walk stop for room, and grow it, often.
             (setf (outbuf-size buf) buf-size)
             (cut-fd plan ifd buf)
             (outbuf-flush buf))
        (sb-posix:close ifd)
        (sb-posix:close ofd)))
    (prog1 (with-open-file (s out :element-type '(unsigned-byte 8))
             (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
               (read-sequence v s)
               v))
      (delete-file in)
      (delete-file out))))

(defun check-scanner (&optional (trials 400))
  (loop for trial below trials
        do (let* ((size (if (zerop (mod trial 20))
                            (+ 16384 (random 40000))
                            (random 5000)))
                  (data (random-octets size #(10 44 44 97 98 99)))
                  (ranges (coerce (loop with x = 0
                                        repeat (1+ (random 3))
                                        collect (incf x (1+ (random 3)))
                                        collect (incf x (random 3)))
                                  '(simple-array fixnum (*))))
                  (ranges (if (zerop (random 4))
                              (progn (setf (aref ranges (1- (length ranges)))
                                           most-positive-fixnum)
                                     ranges)
                              ranges))
                  (suppress (zerop (random 2)))
                  (merge-p (zerop (random 2)))
                  (args (list :ranges ranges :fields-p t :delim 44
                              :out-delim (coerce (if merge-p '(44) '(124 124))
                                                 '(simple-array (unsigned-byte 8) (*)))
                              :suppress suppress))
                  (scanned (cut-bytes (apply #'make-cut-plan :scanner t
                                             :merge merge-p args)
                                      data))
                  (plain (cut-bytes (apply #'make-cut-plan :scanner nil args) data)))
             (unless (equalp scanned plain)
               (error "output differs for ranges ~a on ~a bytes" ranges (length data)))))
  t)

(defun check-ranges ()
  ;; Decreasing range above +open-end+ must signal list-error.
  (unless (handler-case
              (progn (parse-range-list
                      (conslib.common:cstr
                       "18446744073709551614-18446744073709551613")
                      nil)
                     nil)
            (list-error () t))
    (error "decreasing range above +open-end+ did not signal list-error"))
  ;; Embedded newline must signal list-error.
  (unless (handler-case
              (progn (parse-range-list
                      (conslib.common:cstr (format nil "1~%3"))
                      nil)
                     nil)
            (list-error () t))
    (error "newline separator in list did not signal list-error"))
  ;; Complement of 1..(1- +open-end+) must retain +open-end+.
  (let* ((r (make-array 2 :element-type 'fixnum
                          :initial-contents (list 1 (1- +open-end+))))
         (c (complement-ranges r)))
    (unless (equalp c (make-array 2 :element-type 'fixnum
                                    :initial-contents (list +open-end+ +open-end+)))
      (error "complement-ranges dropped +open-end+: ~a" c)))
  t)

(defun make-ranges (&rest bounds)
  (coerce bounds '(simple-array fixnum (*))))

(defun octets (&rest bytes)
  (coerce bytes '(simple-array (unsigned-byte 8) (*))))

(defun assert-scanner-parity (label data &key (buf-size 4096)
                                           (ranges (make-ranges 1 1))
                                           (delim 44)
                                           (out-delim (octets 44))
                                           (line-delim 10)
                                           (suppress nil)
                                           (merge nil))
  (let* ((args (list :ranges ranges :fields-p t :delim delim
                     :out-delim out-delim :line-delim line-delim
                     :suppress suppress :merge merge))
         (scanned (cut-bytes (apply #'make-cut-plan :scanner t args)
                             data :buf-size buf-size))
         (plain (cut-bytes (apply #'make-cut-plan :scanner nil args)
                           data :buf-size buf-size)))
    (unless (equalp scanned plain)
      (error "scanner mismatch on ~a" label))))

(defun make-long-line (total &key delim-every (trailing-nl t) (delim 44) (nl 10))
  (let* ((len (+ total (if trailing-nl 1 0)))
         (v (make-array len :element-type '(unsigned-byte 8)
                            :initial-element 97)))
    (when delim-every
      (loop for i from delim-every below total by delim-every
            do (setf (aref v i) delim)))
    (when trailing-nl
      (setf (aref v total) nl))
    v))

(defun check-long-lines ()
  (let ((big (+ (* 2 +input-size+) 90000)))
    ;; > 256 KiB delimited line, with and without trailing newline
    (dolist (nl-p '(t nil))
      (let ((data (make-long-line big :delim-every 17 :trailing-nl nl-p)))
        ;; walk-done (-f1)
        (assert-scanner-parity (list :long-done nl-p) data
                               :ranges (make-ranges 1 1) :merge t)
        ;; walk-open (-f2-) spanning multiple input + output buffers
        (assert-scanner-parity (list :long-open nl-p) data
                               :ranges (make-ranges 2 +open-end+) :merge t)
        ;; non-merging open (-f2- -O '||')
        (assert-scanner-parity (list :long-open-nomerge nl-p) data
                               :ranges (make-ranges 2 +open-end+)
                               :out-delim (octets 124 124) :merge nil)))
    ;; Undelimited > 256 KiB line, with/without -s and trailing newline
    (dolist (nl-p '(t nil))
      (let ((data (make-long-line big :delim-every nil :trailing-nl nl-p)))
        (dolist (suppress '(nil t))
          (assert-scanner-parity (list :long-nodelim nl-p suppress) data
                                 :ranges (make-ranges 1 1) :suppress suppress))))
    ;; Single field > 256 KiB followed by delimiter + tail (mid-field refill)
    (let* ((f1 (+ +input-size+ 50000))
           (data (make-array (+ f1 6) :element-type '(unsigned-byte 8)
                                      :initial-element 98)))
      (setf (aref data f1) 44
            (aref data (+ f1 1)) 120
            (aref data (+ f1 2)) 121
            (aref data (+ f1 3)) 44
            (aref data (+ f1 4)) 122
            (aref data (+ f1 5)) 10)
      (assert-scanner-parity :mid-field-f1 data :ranges (make-ranges 1 1))
      (assert-scanner-parity :mid-field-f2 data :ranges (make-ranges 2 2))
      (assert-scanner-parity :mid-field-f2- data
                             :ranges (make-ranges 2 +open-end+) :merge t))
    ;; >= 1 MiB output delimiter (exceeds old (unsigned-byte 20) cast in %block-need)
    (let ((huge-delim (make-array (+ (* 1024 1024) 16)
                                  :element-type '(unsigned-byte 8)
                                  :initial-element 45))
          (data (octets 97 44 98 44 99 10 100 44 101 10)))
      (assert-scanner-parity :huge-out-delim data
                             :buf-size 128
                             :ranges (make-ranges 1 2)
                             :out-delim huge-delim :merge nil)))
  t)

(defun check-boundaries ()
  ;; Delimiter and newline at exact 64B, 16 KiB, and input-buffer boundaries + tails
  (let ((tile (* 16 1024)))
    (dolist (pos (list 63 64 65
                       (1- tile) tile (1+ tile)
                       (1- +input-size+) +input-size+ (1+ +input-size+)))
      (dolist (tail '(0 1 17 63))
        (let ((data (make-array (+ pos 4 tail) :element-type '(unsigned-byte 8)
                                               :initial-element 97)))
          ;; Put delim at POS, second delim at POS+2, newline at POS+3
          (setf (aref data pos) 44
                (aref data (+ pos 2)) 44
                (aref data (+ pos 3)) 10)
          (assert-scanner-parity (list :bound-f2 pos tail) data
                                 :buf-size 256 :ranges (make-ranges 2 2))
          (assert-scanner-parity (list :bound-f2- pos tail) data
                                 :buf-size 256 :ranges (make-ranges 2 +open-end+)
                                 :merge t)
          (assert-scanner-parity (list :bound-f1-3 pos tail) data
                                 :buf-size 256 :ranges (make-ranges 1 1 3 3)
                                 :out-delim (octets 124) :merge nil)))))
  t)

(defun check-plan-variants ()
  (let ((data (random-octets 10000 #(10 44 97 98 99)))
        (zdata (random-octets 10000 #(0 10 58 97 98 99))))
    ;; Empty ranges (--complement of 1-)
    (dolist (suppress '(nil t))
      (assert-scanner-parity (list :empty-ranges suppress) data
                             :buf-size 128 :ranges (make-ranges) :suppress suppress))
    ;; -z (NUL line delimiter) with ':' field delimiter and embedded newlines
    (assert-scanner-parity :zero-terminated zdata
                           :buf-size 128 :ranges (make-ranges 2 2 4 +open-end+)
                           :delim 58 :out-delim (octets 58) :line-delim 0 :merge t)
    ;; Single-byte non-merging -O
    (assert-scanner-parity :single-byte-nomerge data
                           :buf-size 128 :ranges (make-ranges 1 3)
                           :out-delim (octets 124) :merge nil)
    ;; NUL -O ''
    (assert-scanner-parity :nul-out-delim data
                           :buf-size 128 :ranges (make-ranges 1 1 3 3)
                           :out-delim (octets 0) :merge nil))
  t)

#+sb-thread
(defun cut-bytes-pipe (plan data chunk-sizes)
  (let ((out (format nil "/tmp/cut-masks-pipe-~d" (sb-posix:getpid))))
    (multiple-value-bind (rfd wfd) (sb-posix:pipe)
      (let* ((ofd (sb-posix:open out (logior sb-posix:o-wronly sb-posix:o-creat
                                             sb-posix:o-trunc)
                                 #o600))
             (writer (sb-thread:make-thread
                      (lambda ()
                        (unwind-protect
                             (sb-sys:with-pinned-objects (data)
                               (loop with sap = (sb-sys:vector-sap data)
                                     with len = (length data)
                                     with sizes = chunk-sizes
                                     with pos = 0
                                     while (< pos len)
                                     do (let* ((step (min (first sizes) (- len pos)))
                                               (n (handler-case
                                                      (sb-posix:write
                                                       wfd (sb-sys:sap+ sap pos) step)
                                                    (sb-posix:syscall-error (e)
                                                      (if (= (sb-posix:syscall-errno e)
                                                             sb-posix:eintr)
                                                          0
                                                          (error e))))))
                                          (incf pos n)
                                          (setf sizes (or (rest sizes) chunk-sizes)))))
                          (sb-posix:close wfd))))))
        (unwind-protect
             (with-outbuf (buf ofd)
               (setf (outbuf-size buf) 128)
               (cut-fd plan rfd buf)
               (outbuf-flush buf))
          (sb-posix:close rfd)
          (sb-posix:close ofd)
          (sb-thread:join-thread writer))))
    (prog1 (with-open-file (s out :element-type '(unsigned-byte 8))
             (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
               (read-sequence v s)
               v))
      (delete-file out))))

(defun check-short-reads ()
  #+sb-thread
  (let ((chunks '(1 7 13 37 63 64 65 4097))
        (data (concatenate '(simple-array (unsigned-byte 8) (*))
                           (random-octets 8000 #(10 44 97 98 99))
                           (make-long-line (+ +input-size+ 5000)
                                           :delim-every 29 :trailing-nl nil))))
    ;; Scanned and plain fields over short pipe reads
    (dolist (spec (list (list (make-ranges 1 1) t)
                        (list (make-ranges 2 +open-end+) t)
                        (list (make-ranges 2 2 5 6) nil)))
      (let* ((ranges (first spec))
             (merge-p (second spec))
             (base (list :ranges ranges :fields-p t :delim 44
                         :out-delim (octets 44) :merge merge-p))
             (expected (cut-bytes (apply #'make-cut-plan :scanner nil base)
                                  data :buf-size 4096))
             (pipe-plain (cut-bytes-pipe (apply #'make-cut-plan :scanner nil base)
                                         data chunks))
             (pipe-scan (cut-bytes-pipe (apply #'make-cut-plan :scanner t base)
                                        data chunks)))
        (unless (and (equalp pipe-plain expected) (equalp pipe-scan expected))
          (error "short pipe read mismatch for ranges ~a" ranges))))
    ;; Bytes mode over short pipe reads (exercises reader-probe in %cut-plain-lines)
    (let* ((bplan (make-cut-plan :ranges (make-ranges 1 10 20 40)
                                 :fields-p nil :out-delim (octets 58)))
           (expected (cut-bytes bplan data :buf-size 4096))
           (got (cut-bytes-pipe bplan data chunks)))
      (unless (equalp got expected)
        (error "short pipe read mismatch in bytes mode"))))
  t)

(defun check-bytes-scanner (&optional (trials 200))
  (loop repeat trials
        do (let* ((data (random-octets (random 12000) #(10 97 98 99 100)))
                  (ranges (coerce (loop with x = 0
                                        repeat (1+ (random 3))
                                        collect (incf x (1+ (random 10)))
                                        collect (incf x (random 15)))
                                  '(simple-array fixnum (*))))
                  (ranges (if (zerop (random 4))
                              (progn (setf (aref ranges (1- (length ranges)))
                                           +open-end+)
                                     ranges)
                              ranges))
                  (out-delim (when (zerop (random 2))
                               (coerce '(58 58) '(simple-array (unsigned-byte 8) (*)))))
                  (args (list :ranges ranges :fields-p nil :out-delim out-delim))
                  (scanned (cut-bytes (apply #'make-cut-plan :scanner t args) data))
                  (plain (cut-bytes (apply #'make-cut-plan :scanner nil args) data)))
             (unless (equalp scanned plain)
               (error "bytes scanner differs for ranges ~a on ~d bytes"
                      ranges (length data)))))
  ;; Empty ranges + > 256 KiB line
  (let* ((long (make-array (+ +input-size+ 50000) :element-type '(unsigned-byte 8)
                                                 :initial-element 97)))
    (setf (aref long (+ +input-size+ 49999)) 10)
    (dolist (r (list (coerce '() '(simple-array fixnum (*)))
                     (coerce '(1 20) '(simple-array fixnum (*)))
                     (coerce `(10 ,+open-end+) '(simple-array fixnum (*)))))
      (let* ((args (list :ranges r :fields-p nil))
             (scanned (cut-bytes (apply #'make-cut-plan :scanner t args) long))
             (plain (cut-bytes (apply #'make-cut-plan :scanner nil args) long)))
        (unless (equalp scanned plain)
          (error "bytes scanner differs on long line for ranges ~a" r)))))
  t)

(defun cut-bytes-parallel (plan data &key (threads 4) (chunk 4096))
  "What cutting DATA with CUT-FD-PARALLEL writes, as bytes."
  (let ((in (format nil "/tmp/cut-par-in-~d" (sb-posix:getpid)))
        (out (format nil "/tmp/cut-par-out-~d" (sb-posix:getpid))))
    (with-open-file (s in :direction :output :if-exists :supersede
                          :element-type '(unsigned-byte 8))
      (write-sequence data s))
    (let ((ifd (sb-posix:open in sb-posix:o-rdonly))
          (ofd (sb-posix:open out (logior sb-posix:o-wronly sb-posix:o-creat
                                          sb-posix:o-trunc)
                              #o600)))
      (unwind-protect
           (multiple-value-bind (kind err)
               (cut-fd-parallel plan ifd ofd 0 (length data) threads
                                :chunk chunk)
             (when kind
               (error "cut-fd-parallel failed: ~a ~a" kind err)))
        (sb-posix:close ifd)
        (sb-posix:close ofd)))
    (prog1 (with-open-file (s out :element-type '(unsigned-byte 8))
             (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
               (read-sequence v s)
               v))
      (delete-file in)
      (delete-file out))))

(defun check-parallel ()
  (let* ((csv (random-octets 120000 #(10 44 44 97 98 99)))
         (ws (random-octets 60000 #(10 32 9 97 98 99)))
         (zero (random-octets 80000 #(0 58 97 98 99)))
         ;; Mix of empty lines, boundary newlines, and 20 KiB lines (> 4 KiB tail)
         (mixed (concatenate '(simple-array (unsigned-byte 8) (*))
                             (octets 10 10 97 44 98 10)
                             (make-long-line 20000 :delim-every 13 :trailing-nl t)
                             (random-octets 8000 #(10 44 97 98))
                             (make-long-line 20000 :delim-every nil :trailing-nl t)
                             (make-long-line 20000 :delim-every 19 :trailing-nl nil)))
         (plans
           (list
            (cons csv  (make-cut-plan :ranges (make-ranges 1 1) :fields-p t
                                      :delim 44 :out-delim (octets 44)
                                      :scanner t :merge t))
            (cons csv  (make-cut-plan :ranges (make-ranges 2 2 5 +open-end+) :fields-p t
                                      :delim 44 :out-delim (octets 44)
                                      :scanner t :merge t))
            (cons csv  (make-cut-plan :ranges (make-ranges 2 3 6 6) :fields-p t
                                      :delim 44 :out-delim (octets 124 124)
                                      :suppress t :scanner t :merge nil))
            (cons csv  (make-cut-plan :ranges (make-ranges 2 2 5 5) :fields-p t
                                      :delim 44 :out-delim (octets 44)
                                      :scanner nil :merge t))
            (cons csv  (make-cut-plan :ranges (make-ranges 1 10 20 35) :fields-p nil
                                      :out-delim (octets 58) :scanner t))
            (cons csv  (make-cut-plan :ranges (make-ranges 1 10 20 35) :fields-p nil
                                      :out-delim (octets 58) :scanner nil))
            (cons ws   (make-cut-plan :ranges (make-ranges 1 1 3 +open-end+) :fields-p t
                                      :delim 9 :out-delim (octets 32)
                                      :whitespace :trimmed :scanner nil))
            (cons zero (make-cut-plan :ranges (make-ranges 2 2 4 4) :fields-p t
                                      :delim 58 :out-delim (octets 58)
                                      :line-delim 0 :scanner t :merge t))
            (cons mixed (make-cut-plan :ranges (make-ranges 1 1) :fields-p t
                                       :delim 44 :out-delim (octets 44)
                                       :scanner t :merge t))
            (cons mixed (make-cut-plan :ranges (make-ranges 2 +open-end+) :fields-p t
                                       :delim 44 :out-delim (octets 44)
                                       :scanner t :merge t))
            (cons mixed (make-cut-plan :ranges (make-ranges 2 +open-end+) :fields-p t
                                       :delim 44 :out-delim (octets 124 124)
                                       :suppress t :scanner t :merge nil))
            (cons mixed (make-cut-plan :ranges (make-ranges 1 20) :fields-p nil
                                       :scanner t)))))
    (dolist (pair plans)
      (let* ((data (car pair))
             (plan (cdr pair))
             (expected (cut-bytes plan data :buf-size 4096))
             (got (cut-bytes-parallel plan data :threads 4 :chunk 4096)))
        (unless (equalp got expected)
          (error "parallel mismatch for plan ~a" plan)))))
  t)

(defun check-parallel-gc-stress ()
  "Verify parallel SIMD workers (with unpin-thread) survive concurrent full GCs."
  #+sb-thread
  (let* ((data (random-octets (* 2 1024 1024) #(10 44 97 98 99)))
         (plan (make-cut-plan :ranges (make-ranges 2 2 5 5) :fields-p t
                              :delim 44 :out-delim (octets 44)
                              :scanner t :merge t))
         (expected (cut-bytes plan data :buf-size 16384))
         (stop nil)
         (gc-thread (sb-thread:make-thread
                     (lambda ()
                       (loop until stop
                             do (sb-ext:gc :full t)
                                (sleep 0.005)))
                     :name "gc-stress")))
    (unwind-protect
         (dotimes (i 10)
           (let ((got (cut-bytes-parallel plan data :threads 4 :chunk 65536)))
             (unless (equalp got expected)
               (error "gc-stress mismatch on iter ~d" i))))
      (setf stop t)
      (sb-thread:join-thread gc-thread)))
  t)

(format t "tier ~a: masks ~a, scanner ~a, bytes ~a, ranges ~a, long ~a, bounds ~a, variants ~a, pipe ~a, par ~a, gc ~a~%"
        (simd-tier)
        (check-masks) (check-scanner) (check-bytes-scanner) (check-ranges)
        (check-long-lines) (check-boundaries) (check-plan-variants)
        (check-short-reads) (check-parallel) (check-parallel-gc-stress))

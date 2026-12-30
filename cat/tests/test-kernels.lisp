;;; test-kernels.lisp -- randomized check of the formatting engine
;;;
;;; The engine (src/kernels/format.cl) is compared with REF-CAT below, a
;;; deliberately naive byte-at-a-time model of cat's behaviour, for every
;;; combination of -n -b -s -E -v -T, every kernel this build has, and a
;;; range of input block sizes (which exercise the state carried across
;;; reads).  tests/test-gnu.sh does the same against the real cat.
;;;
;;; Run (after loading the system):  (cat-test:run-tests)

(defpackage #:cat-test
  (:use #:cl)
  (:export #:run-tests #:ref-cat))

(in-package #:cat-test)

(defun octets (&rest bytes)
  (make-array (length bytes) :element-type '(unsigned-byte 8)
              :initial-contents bytes))

(defun ref-cat (bytes &key number nonblank squeeze ends vmode tabs (line 0))
  "Reference model.  BYTES is the whole concatenated input."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t
                         :fill-pointer 0))
        (nls 0) (len (length bytes))
        (number (or number nonblank)))
    (labels ((emit (b) (vector-push-extend b out))
             (emit-string (s) (loop for c across s do (emit (char-code c))))
             (emit-number ()
               (incf line)
               (emit-string (format nil "~6d~c" line #\Tab)))
             (emit-visible (b)
               ;; the 7-bit form of B (0..127), excluding newline and, unless
               ;; -T, tab
               (cond ((= b 127) (emit-string "^?"))
                     ((< b 32) (emit 94) (emit (+ b 64)))
                     (t (emit b)))))
      (dotimes (idx len)
        (let ((b (aref bytes idx)))
          (if (= b 10)
              (block newline
                (incf nls)
                (when (> nls 0)
                  (when (>= nls 2)
                    (setf nls 2)
                    (when squeeze (return-from newline)))
                  (when (and number (not nonblank)) (emit-number)))
                (when ends (emit 36))
                (emit 10))
              (progn
                (when (>= nls 0)
                  (when number (emit-number))
                  (setf nls -1))
                (cond
                  (vmode
                   (cond ((and (= b 9) (not tabs)) (emit 9))
                         ((>= b 128) (emit-string "M-")
                          (emit-visible (- b 128)))
                         (t (emit-visible b))))
                  ((and (= b 9) tabs) (emit-string "^I"))
                  ((and (= b 13) ends (< (1+ idx) len)
                        (= (aref bytes (1+ idx)) 10))
                   (emit-string "^M"))
                  (t (emit b)))))))
      (coerce out '(simple-array (unsigned-byte 8) (*))))))

(defparameter *interesting*
  (concatenate 'vector
               (list 10 10 10 13 13 9 9 0 1 31 32 126 127 128 159 160 254 255)
               (loop for c across "abcxyz ABC012" collect (char-code c))))

(defun random-input (max-len)
  (let* ((len (random (1+ max-len)))
         (v (make-array len :element-type '(unsigned-byte 8)))
         (style (random 3)))
    (dotimes (i len v)
      (setf (aref v i)
            (ecase style
              (0 (random 256))
              (1 (aref *interesting* (random (length *interesting*))))
              (2 (if (< (random 10) 3) 10 (+ 97 (random 5)))))))))

(defun flag-combos ()
  (loop for bits from 0 below 64
        collect (list :number (logbitp 0 bits)
                      :nonblank (logbitp 1 bits)
                      :squeeze (logbitp 2 bits)
                      :ends (logbitp 3 bits)
                      :vmode (logbitp 4 bits)
                      :tabs (logbitp 5 bits))))

(defun show (v)
  (let ((*print-length* 80)) (format nil "~s" (coerce v 'list))))

(declaim (ftype (function () fixnum) run-regression-tests))

(defun run-tests (&key (rounds 200) (max-len 400) (seed 1))
  (let ((*random-state* (sb-ext:seed-random-state seed))
        (failures 0)
        (cases 0))
    (dolist (impl (cat.api::available-implementations))
      (format t "~&kernel ~(~a~): " impl)
      (dolist (flags (flag-combos))
        (dotimes (r rounds)
          (let* ((input
                  (random-input (if (zerop (mod r 20)) (* 4 max-len) max-len)))
                 (expected (apply #'ref-cat input flags))
                 (bs (aref #(nil 1 2 3 5 63 64 65 100 1000) (random 10)))
                 (got (apply #'cat.api:format-octets input :implementation impl
                                                       :block-size bs flags)))
            (incf cases)
            (unless (equalp expected got)
              (incf failures)
              (when (<= failures 5)
                (format t
                        "~&FAIL ~(~a~) ~s block-size ~s~%  input    ~a~%  ~
                         expected ~a~%  got      ~a~%"
                        impl flags bs (show input) (show expected)
                        (show got)))))))
      (format t "~d cases so far, ~d failures~%" cases failures))
    ;; Wide line numbers (6->7->8 digit transitions across counter-emit and
    ;; %counter-copy), exercising multi-word line counters and small blocks.
    (let ((input (octets 97 10 10 98 10 99 10)))
      (dolist (impl (cat.api::available-implementations))
        (dolist (start-line '(999998 9999998))
          (dolist (bs '(nil 1 2 3))
            (dolist (flags '((:number t) (:nonblank t) (:number t :squeeze t :ends t)))
              (incf cases)
              (let ((got (apply #'cat.api:format-octets input
                                :implementation impl
                                :block-size bs
                                :line start-line
                                flags))
                    (expected (apply #'ref-cat input :line start-line flags)))
                (unless (equalp expected got)
                  (incf failures)
                  (when (<= failures 5)
                    (format t "~&FAIL wide-line ~(~a~) line=~d bs=~s ~s~%"
                            impl start-line bs flags)))))))))
    (let ((reg-failures (run-regression-tests)))
      (incf failures reg-failures)
      (format t "~&~:[ALL PASSED~;FAILED~] (~d kernel cases, ~d total failures)~%"
              (plusp failures) cases failures)
      (zerop failures))))

(defmacro %expect-error (form &optional (condition 'error))
  `(handler-case (progn ,form nil)
     (,condition () t)))

(defun %temp-file (octets)
  (let ((path (format nil "/tmp/cat-test-~d-~d.tmp"
                      (sb-posix:getpid) (random 1000000))))
    (with-open-file (s path :direction :output :element-type '(unsigned-byte 8)
                            :if-exists :supersede)
      (write-sequence octets s))
    path))

(defun run-regression-tests ()
  (let ((failures 0))
    (flet ((check (name ok)
             (unless ok
               (incf failures)
               (format t "~&FAIL regression: ~a~%" name))))
      ;; 1. Exported free-line-counter + idempotence + 31-digit overflow guard.
      (check "free-line-counter exported"
             (eq (nth-value 1 (find-symbol "FREE-LINE-COUNTER" :cat.api)) :external))
      (let ((lc (cat.api:make-line-counter 42)))
        (check "line-counter value"
               (string= (cat.api:line-counter-next lc) (format nil "    43~c" #\Tab)))
        (cat.api:free-line-counter lc)
        (cat.api:free-line-counter lc)
        (check "free-line-counter idempotent"
               (zerop (sb-sys:sap-int (cat.api::line-counter-sap lc)))))
      (let ((lc (cat.api:make-line-counter 0)))
        (unwind-protect
             (let ((sap (cat.api::line-counter-sap lc)))
               (dotimes (i 31) (setf (sb-sys:sap-ref-8 sap i) 57))
               (setf (sb-sys:sap-ref-8 sap cat.api::+counter-first-slot+) 0)
               (check "counter-next 31-digit overflow errors"
                      (%expect-error (cat.api::counter-next sap))))
          (cat.api:free-line-counter lc)))

      ;; 2. format-octets validation, :implementation nil, bignum block-size, CAT_NO_SIMD="".
      (let* ((sample (octets 1 9 10 13 10 65))
             (expected (ref-cat sample :number t :ends t :vmode t :tabs t)))
        (check "format-octets :implementation nil"
               (equalp expected
                       (cat.api:format-octets sample :number t :ends t :vmode t :tabs t
                                          :implementation nil)))
        (check "format-octets invalid impl errors"
               (%expect-error (cat.api:format-octets sample :implementation :no-such-impl)))
        (check "format-octets bignum block-size errors"
               (%expect-error (cat.api:format-octets sample
                                                 :block-size (1+ most-positive-fixnum))
                              type-error))
        (check "format-octets huge fixnum block-size clamped"
               (equalp expected
                       (cat.api:format-octets sample :number t :ends t :vmode t :tabs t
                                          :block-size 100000000))))
      (let ((orig (sb-ext:posix-getenv "CAT_NO_SIMD")))
        (unwind-protect
             (progn
               (sb-posix:setenv "CAT_NO_SIMD" "" 1)
               (cat.api:reset-implementation-cache)
               (check "CAT_NO_SIMD=\"\" does not disable SIMD"
                      (equal (let ((before (cat.api:available-implementations)))
                               (sb-posix:unsetenv "CAT_NO_SIMD")
                               (cat.api:reset-implementation-cache)
                               (equal before (cat.api:available-implementations)))
                             t))
               (sb-posix:setenv "CAT_NO_SIMD" "1" 1)
               (cat.api:reset-implementation-cache)
               (check "CAT_NO_SIMD=1 disables SIMD"
                      (equal (cat.api:available-implementations) '(:generic)))
               (check "format-octets rejects :avx512 when disabled"
                      (%expect-error (cat.api:format-octets #(1 2 3) :implementation :avx512))))
          (if orig
              (sb-posix:setenv "CAT_NO_SIMD" orig 1)
              (sb-posix:unsetenv "CAT_NO_SIMD"))
          (cat.api:reset-implementation-cache)))

      ;; 3. count-numbered never reads past IN + N (guard-page check).
      (let* ((page 4096)
             (mem (sb-posix:mmap (sb-sys:int-sap 0) (* 2 page)
                                 (logior sb-posix:prot-read sb-posix:prot-write)
                                 (logior sb-posix:map-private sb-posix:map-anon)
                                 -1 0)))
        (unwind-protect
             (progn
               (sb-posix:mprotect (sb-sys:sap+ mem page) page sb-posix:prot-none)
               (dolist (impl (cons nil (cat.api:available-implementations)))
                 (dolist (n '(0 1 2 3 7 31 63 64 65 127 128 129))
                   (let ((ptr (sb-sys:sap+ mem (- page n)))
                         (buf (make-array n :element-type '(unsigned-byte 8))))
                     (dotimes (k n)
                       (let ((b (if (zerop (mod k 3)) 10 65)))
                         (setf (aref buf k) b
                               (sb-sys:sap-ref-8 ptr k) b)))
                     (dolist (prev1 '(0 1))
                       (dolist (prev2 '(0 1))
                         (dolist (sq '(nil t))
                           (dolist (nb '(nil t))
                             (let ((got (cat.api:count-numbered ptr n prev1 prev2
                                                            :squeeze sq :nonblank nb
                                                            :implementation impl))
                                   (exp (let ((c 0) (p1 prev1) (p2 prev2))
                                          (dotimes (k n c)
                                            (let ((nl (if (= (aref buf k) 10) 1 0)))
                                              (if (= nl 1)
                                                  (when (and (= p1 1) (not nb)
                                                             (not (and sq (= p2 1))))
                                                    (incf c))
                                                  (when (= p1 1) (incf c)))
                                              (setf p2 p1 p1 nl))))))
                               (unless (= got exp)
                                 (incf failures)
                                 (format t "~&FAIL count-numbered guard n=~d impl=~s~%"
                                         n impl)))))))))))
          (sb-posix:munmap mem (* 2 page))))

      ;; 4. cat :threads validation.
      (check "cat :threads 0 errors"
             (%expect-error (cat.api:cat '("x") :threads 0) type-error))
      (check "cat :threads -1 errors"
             (%expect-error (cat.api:cat '("x") :threads -1) type-error))
      (check "cat :threads > +max-threads+ errors"
             (%expect-error (cat.api:cat '("x") :threads (1+ cat.api::+max-threads+))
                            type-error))
      (check "cat :threads string errors"
             (%expect-error (cat.api:cat '("x") :threads "4") type-error))

      ;; 5. %input-is-output-p: 1<> self-redirection and O_APPEND offset preservation.
      (let ((path (%temp-file (octets 104 105 10)))
            (empty (%temp-file #())))
        (unwind-protect
             (let ((in-fd (sb-posix:open path sb-posix:o-rdonly))
                   (out-fd (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-append)))
                   (emp-fd (sb-posix:open empty sb-posix:o-rdwr)))
               (unwind-protect
                    (let ((in-st (cat.api::%stat in-fd))
                          (out-st (cat.api::%stat out-fd))
                          (emp-st (cat.api::%stat emp-fd)))
                      (check "%input-is-output-p detects non-empty same file"
                             (and (cat.api::%input-is-output-p in-fd in-st out-st) t))
                      (check "%input-is-output-p leaves O_APPEND out-fd offset at 0"
                             (zerop (sb-posix:lseek out-fd 0 sb-posix:seek-cur)))
                      (check "%input-is-output-p allows empty file"
                             (not (cat.api::%input-is-output-p emp-fd emp-st emp-st))))
                 (ignore-errors (sb-posix:close in-fd))
                 (ignore-errors (sb-posix:close out-fd))
                 (ignore-errors (sb-posix:close emp-fd))))
          (ignore-errors (delete-file path))
          (ignore-errors (delete-file empty))))

      ;; 6. drain-pipe / empty-pipe error reporting on premature EOF / EBADF.
      (multiple-value-bind (rd wr) (sb-posix:pipe)
        (unwind-protect
             (progn
               (sb-posix:close wr)
               (setf wr -1)
               (cat.api::with-shared
                 (multiple-value-bind (kind errno) (cat.api::drain-pipe rd 1 10)
                   (check "drain-pipe premature EOF returns :READ EIO"
                          (and (eq kind :read) (eql errno sb-posix:eio))))
                 (multiple-value-bind (state kind errno) (cat.api::empty-pipe rd 1 10)
                   (check "empty-pipe premature EOF returns :ERROR :READ EIO"
                          (and (eq state :error) (eq kind :read)
                               (eql errno sb-posix:eio))))))
          (ignore-errors (sb-posix:close rd))
          (when (>= wr 0) (ignore-errors (sb-posix:close wr)))))

      ;; 7. Parallel ring-buffer bases, spill buffering, and concurrent truncation states.
      (labels ((run-parallel-case (actual-octets end chunk init-nls init-cr)
                 (let ((in-path (%temp-file actual-octets))
                       (out-path (%temp-file #()))
                       (cfg (cat.api:make-cat-config :number t :show-ends t :squeeze-blank t)))
                   (unwind-protect
                        (let ((fd (sb-posix:open in-path sb-posix:o-rdonly))
                              (out-fd (sb-posix:open out-path
                                                     (logior sb-posix:o-wronly sb-posix:o-trunc)))
                              (fmt (cat.api::make-fmt cfg :implementation :generic)))
                          (unwind-protect
                               (progn
                                 (setf (cat.api::fmt-newlines fmt) init-nls
                                       (cat.api::fmt-pending-cr fmt) init-cr)
                                 (let ((err (cat.api::format-file-parallel
                                             fmt fd out-fd 0 end chunk 3)))
                                   (values err
                                           (cat.api::fmt-newlines fmt)
                                           (cat.api::fmt-pending-cr fmt)
                                           out-path)))
                            (cat.api::free-fmt fmt)
                            (sb-posix:close fd)
                            (sb-posix:close out-fd)))
                     (ignore-errors (delete-file in-path))
                     (ignore-errors (delete-file out-path))))))
        ;; 7a. Bounded ring buffer with chunk=1, 200 chunks, 3 threads.
        (let* ((data (coerce (loop for i below 200
                                   collect (if (zerop (mod i 4)) 10 (+ 97 (mod i 5))))
                             '(simple-array (unsigned-byte 8) (*))))
               (in-path (%temp-file data))
               (out-path (%temp-file #())))
          (unwind-protect
               (let ((out-fd (sb-posix:open out-path
                                            (logior sb-posix:o-wronly sb-posix:o-trunc))))
                 (unwind-protect
                      (cat.api:cat (list in-path) :number t :squeeze t :ends t
                                              :threads 3 :chunk-size 1 :out-fd out-fd)
                   (sb-posix:close out-fd))
                 (with-open-file (s out-path :element-type '(unsigned-byte 8))
                   (let ((got (make-array (file-length s) :element-type '(unsigned-byte 8))))
                     (read-sequence got s)
                     (check "parallel ring buffer chunk=1 matches ref-cat"
                            (equalp got (ref-cat data :number t :squeeze t :ends t))))))
            (ignore-errors (delete-file in-path))
            (ignore-errors (delete-file out-path))))
        ;; 7b. Truncated right after chunk 0 ending in CR: pending-cr preserved.
        (let ((bytes (make-array 100 :element-type '(unsigned-byte 8) :initial-element 97)))
          (setf (aref bytes 99) 13)
          (multiple-value-bind (err nls pcr) (run-parallel-case bytes 200 100 0 nil)
            (check "parallel truncation keeps trailing pending-cr from non-final chunk"
                   (and (null err) (= nls -1) (eq pcr t)))))
        ;; 7c. Truncated to 0 bytes with nchunks > 1 and incoming pending-cr: preserved.
        (multiple-value-bind (err nls pcr) (run-parallel-case #() 200 100 1 t)
          (check "parallel empty truncation preserves entry-cr and entry-newlines"
                 (and (null err) (= nls 1) (eq pcr t))))
        ;; 7d. Truncated inside chunk 1 lookbehind (got < nback): newlines from actual tail.
        (let ((bytes (make-array 99 :element-type '(unsigned-byte 8) :initial-element 97)))
          (multiple-value-bind (err nls pcr) (run-parallel-case bytes 200 100 0 nil)
            (check "parallel lookbehind truncation keeps -1 newlines instead of entry-newlines"
                   (and (null err) (= nls -1) (null pcr)))))
        ;; 7e. Narrow truncate-then-grow CR+LF race: pjob-last-cr = t before k = 1.
        (let ((out-path (%temp-file #()))
              (cfg (cat.api:make-cat-config :show-ends t)))
          (unwind-protect
               (let ((out-fd (sb-posix:open out-path
                                            (logior sb-posix:o-wronly sb-posix:o-trunc)))
                     (fmt (cat.api::make-fmt cfg :implementation :generic))
                     (in (cat.api::make-buffer 64)))
                 (unwind-protect
                      (let ((job (cat.api::make-pjob
                                  :out-fd out-fd :chunk 100 :nchunks 2
                                  :proto fmt :turn 1 :last-newlines -1 :last-cr t)))
                        (setf (sb-sys:sap-ref-8 in 0) 10
                              (cat.api::fmt-newlines fmt) 0
                              (cat.api::fmt-pending-cr fmt) nil)
                        (check "truncate-then-grow CR+LF reformats to ^M$"
                               (and (cat.api::%format-and-write job fmt in 1 -1 1 0)
                                    (cat.api::%pass-turn job fmt 1 1))))
                   (cat.api::free-buffer in)
                   (cat.api::free-fmt fmt)
                   (sb-posix:close out-fd))
                 (with-open-file (s out-path :element-type '(unsigned-byte 8))
                   (let ((got (make-array (file-length s) :element-type '(unsigned-byte 8))))
                     (read-sequence got s)
                     (check "truncate-then-grow CR+LF output bytes"
                            (equalp got #(94 77 36 10))))))
            (ignore-errors (delete-file out-path))))
        ;; 7f. Spill buffering when formatted chunk exceeds worker fmt-out-cap.
        (let* ((data (make-array 300000 :element-type '(unsigned-byte 8) :initial-element 10))
               (in-path (%temp-file data))
               (out-path (%temp-file #())))
          (unwind-protect
               (let ((out-fd (sb-posix:open out-path
                                            (logior sb-posix:o-wronly sb-posix:o-trunc))))
                 (unwind-protect
                      (cat.api:cat (list in-path) :number t :threads 3 :chunk-size 100000
                                              :out-fd out-fd)
                   (sb-posix:close out-fd))
                 (with-open-file (s out-path :element-type '(unsigned-byte 8))
                   (let ((got (make-array (file-length s) :element-type '(unsigned-byte 8))))
                     (read-sequence got s)
                     (check "parallel spill buffering matches ref-cat"
                            (equalp got (ref-cat data :number t))))))
            (ignore-errors (delete-file in-path))
            (ignore-errors (delete-file out-path))))))
    (format t "~&regression tests: ~d failures~%" failures)
    failures))

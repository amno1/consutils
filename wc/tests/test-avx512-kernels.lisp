;;; Standalone correctness test: base SWAR kernels vs.
;;; sb-simd-based "-AVX2" kernels and "-AVX512" kernels.
;;; Uses PARACHUTE (DEFINE-TEST/IS), one test per kernel.
;;; Does not need the full wordcount ASDF system (no lparallel etc).
;;; Invoke from the wordcount/ root (see makefile's TEST target), not
;;; from within tests/ -- every relative path below is root-relative.

(require :asdf)
(require :sb-simd)
(require :sb-posix)

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(ql:quickload :parachute :silent t)

;; packages.cl's AVX512BW/AVX512F local-nicknames are gated on :WC-AVX512
;; being pushed onto *FEATURES* normally done once by wordcount.asd's
;; own eval-when, which this standalone test never loads. Add it here
;; so packages.cl sees the same feature it would under the real build.
#+sbcl
(progn
  (when (member :avx2 (symbol-value 'sb-impl:+internal-features+))
    (unless (uiop:getenv "WC_NO_SIMD")
      (pushnew :wc-avx2 *features*)))
  (when (member :avx512 (symbol-value 'sb-impl:+internal-features+))
    (unless (uiop:getenv "WC_NO_SIMD")
      (pushnew :wc-avx512 *features*))))

;; packages.cl :uses with-user-abort just for a condition type we don't
;; need for these correctness checks; stub it so packages.cl loads.
(defpackage #:with-user-abort (:use #:cl) (:export #:user-abort))
(asdf:load-asd (merge-pathnames "../../conslib/conslib.asd" (uiop:getcwd)))
(asdf:load-system "conslib/common" :verbose nil)
(asdf:load-system "conslib/pool" :verbose nil)
(load (compile-file "src/packages-private.cl"))
(load (compile-file "src/common.cl"))
(load (compile-file "src/swar.cl"))
(load (compile-file "src/kernels/common.cl"))
(load (compile-file "src/kernels/lines.cl"))
(load (compile-file "src/kernels/words.cl"))
(load (compile-file "src/kernels/chars.cl"))
(load (compile-file "src/kernels/lines-and-words.cl"))
(load (compile-file "src/kernels/lines-and-chars.cl"))
(load (compile-file "src/kernels/words-and-chars.cl"))
(load (compile-file "src/kernels/lines-words-and-chars.cl"))
(load (compile-file "src/dispatch.cl"))
(load (compile-file "src/scheduler.cl"))
(load (compile-file "src/api.cl"))

(in-package :wordcount.api)

;; The base SWAR kernels, under their own clean names, are the
;; reference that the "-AVX2" and "-AVX512" siblings get checked against.

(defmacro with-sap-from-bytes ((sap-var bytes) &body body)
  (let ((v (gensym)))
    `(let ((,v (coerce ,bytes '(simple-array (unsigned-byte 8) (*)))))
       (sb-sys:with-pinned-objects (,v)
         (let ((,sap-var (sb-sys:vector-sap ,v)))
           ,@body)))))

;; PARACHUTE's report echoes every IS form verbatim, pass or fail,
;; fine for the small literal args gage3/src/format's tests use, but
;; our "arguments" are byte buffers up to megabytes long. REGISTER
;; stores a (BYTES . MORE-ARGS) case under a small integer id, so rows
;; below can reference it as e.g. "(count-words-ascii-agree-p 42)"
;; instead of dumping the buffer itself into the report.
(defvar *cases* (make-array 0 :adjustable t :fill-pointer 0))

(defun register (bytes &rest more-args)
  (vector-push-extend (cons bytes more-args) *cases*)
  (1- (fill-pointer *cases*)))

;; DEF-KERNEL-TEST: BASE-NAME is the clean base SWAR kernel name
;; (the reference). Defines <BASE-NAME>-AGREE-P, true iff its
;; "-AVX2" and "-AVX512" siblings both return exactly what the
;; reference does for the case-id given, mirroring KERNEL-CALL,
;; then a PARACHUTE test named BASE-NAME checking every id in CASE-IDS.
(defmacro def-kernel-test (base-name case-ids)
  (let* ((s (string base-name))
         (checker (intern (concatenate 'string s "-AGREE-P")))
         (avx2    (intern (concatenate 'string s "-AVX2")))
         (avx512  (intern (concatenate 'string s "-AVX512"))))
    `(progn
       (defun ,checker (case-id)
         (destructuring-bind (bytes . more-args) (aref *cases* case-id)
           (with-sap-from-bytes (sap bytes)
             (let ((expected (multiple-value-list
                              (apply #',base-name sap (length bytes)
                                     more-args))))
               (and (or (not (fboundp ',avx2))
                        (equal expected
                               (multiple-value-list
                                (apply (fdefinition ',avx2) sap (length bytes)
                                       more-args))))
                    (or (not (fboundp ',avx512))
                        (equal expected
                               (multiple-value-list
                                (apply (fdefinition ',avx512) sap (length bytes)
                                       more-args)))))))))
       (parachute:define-test ,base-name
         (dolist (id ,case-ids)
           (parachute:is eql t (,checker id)))))))

(defun random-buffer (n &key (seed 1))
  (let ((state (sb-ext:seed-random-state seed))
        (chars #(32 9 10 11 12 13 65 97 46 44 48 49 50 51 33 63 10 32 32 9
                 0 1 127 128 160 160 255)))
    (make-array n :element-type '(unsigned-byte 8)
                  :initial-contents (loop repeat n
                                          collect (aref chars
                                                        (random (length chars)
                                                                state))))))

(defun utf8-buffer (n &key (seed 2))
  ;; mix of ascii and 2/3-byte utf8 sequences (well-formed) plus some
  ;; whitespace, for the non-strict utf8 (continuation-byte) counters.
  (let ((state (sb-ext:seed-random-state seed))
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t
                         :fill-pointer 0)))
    (loop while (< (fill-pointer out) n)
          do (case (random 4 state)
               (0 (vector-push-extend 32 out))
               (1 (vector-push-extend (+ 65 (random 26 state)) out))
               ;; e-acute
               (2 (vector-push-extend #xC3 out) (vector-push-extend #xA9 out))
               ;; euro sign
               (3 (vector-push-extend #xE2 out) (vector-push-extend #x82 out)
                  (vector-push-extend #xAC out))))
    (subseq out 0 (min n (length out)))))

(defun utf8-strict-buffer (n &key (seed 3))
  ;; Same well-formed mix as UTF8-BUFFER, but also occasionally injects
  ;; exactly the byte patterns STRICT validation treats differently
  ;; from the lenient continuation-byte heuristic: an 0xED lead
  ;; followed by an A0-BF byte (the illegal UTF-8 encoding of a
  ;; surrogate half -- STRICT must not count it as a character start;
  ;; lenient counts it since A0-BF isn't a continuation byte), and
  ;; lead bytes outside the valid C2-F4 range (STRICT rejects; lenient
  ;; doesn't check lead-byte validity at all).
  (let ((state (sb-ext:seed-random-state seed))
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t
                         :fill-pointer 0)))
    (loop while (< (fill-pointer out) n)
          do (case (random 7 state)
               (0 (vector-push-extend 32 out))
               (1 (vector-push-extend (+ 65 (random 26 state)) out))
               (2 (vector-push-extend #xC3 out) (vector-push-extend #xA9 out))
               (3 (vector-push-extend #xE2 out) (vector-push-extend #x82 out)
                  (vector-push-extend #xAC out))
               ;; illegal surrogate
               (4 (vector-push-extend #xED out)
                  (vector-push-extend (+ #xA0 (random 32 state)) out))
               ;; C0/C1 or bare continuation: invalid lead
               (5 (vector-push-extend (+ #x80 (random 66 state)) out))
               ;; F5-FF: invalid lead
               (6 (vector-push-extend (+ #xF5 (random 11 state)) out))))
    (subseq out 0 (min n (length out)))))

(defun file-prefix (path &optional (limit 5000000))
  (when (probe-file path)
    (with-open-file (s path :element-type '(unsigned-byte 8))
      (let* ((len (min (file-length s) limit))
             (buf (make-array len :element-type '(unsigned-byte 8))))
        (read-sequence buf s)
        (format t "including ~A first bytes of ~A~%" len path)
        buf))))


;; row sources, shared by every kernel family below

;; BUFFERS is a list of (BYTES . WS-STATE) conses. IDS registers each
;; buffer alone (for kernels with no WS-INIT-STATE argument); WS-IDS
;; registers each buffer paired with its WS-STATE (for kernels that
;; take one).
(defun ids (buffers) (loop for entry in buffers collect (register (car entry))))
(defun ws-ids (buffers)
  (loop for (bytes . ws) in buffers collect (register bytes ws)))

(defparameter *ascii-buffers*
  (append
   (loop for n in (append
                   '(0 1 2 8 9 12 13 20 32 63 64 65 100 127 128 129 191 192 193
                     255 256 257 1000 4096 4097)
                   (loop for k from 1 to 40 collect k))
         nconc (loop for init-word in '(0 1)
                     collect (cons (random-buffer n :seed (+ n init-word 1))
                                   init-word)))
   (list (cons (make-array 0 :element-type '(unsigned-byte 8)) 0)
         (cons (make-array 200 :element-type '(unsigned-byte 8)
                           :initial-element 32) 0)
         (cons (make-array 200 :element-type '(unsigned-byte 8)
                           :initial-element 65) 0)
         (cons (make-array 200 :element-type '(unsigned-byte 8)
                           :initial-element 10) 0)
         (cons
          (coerce (loop for i from 0 below 300 collect (if (evenp i) 32 65))
                  '(vector (unsigned-byte 8))) 0)
         (cons
          (coerce (loop for i from 0 below 300 collect (if (evenp i) 32 65))
                  '(vector (unsigned-byte 8))) 1))
   ;; whitespace run straddling exactly the 64-byte chunk boundary
   (let ((buf (make-array 130 :element-type '(unsigned-byte 8)
                          :initial-element 65)))
     (loop for i from 60 below 68 do (setf (aref buf i) 32))
     (list (cons buf 0) (cons buf 1)))
   (let ((buf (file-prefix "tests/plato1g.txt")))
     (when buf (list (cons buf 0) (cons buf 1))))))

(defparameter *utf8-buffers*
  (append
   (loop for n in '(0 1 3 10 30 63 64 65 100 127 128 129 191 192 193 200 255 256
                    257 1000)
         nconc (loop for init-word in '(0 1)
                     collect (cons (utf8-buffer n :seed (+ n init-word 2))
                                   init-word)))
   ;; whitespace run straddling the 128-byte chunk boundary
   (let ((buf (make-array 260 :element-type '(unsigned-byte 8)
                          :initial-element 65)))
     (loop for i from 124 below 132 do (setf (aref buf i) 32))
     (list (cons buf 0) (cons buf 1)))
   (let ((buf (file-prefix "tests/plato1g.txt")))
     (when buf (list (cons buf 0) (cons buf 1))))))

(defparameter *utf8-strict-buffers*
  (append
   (loop for n in '(0 1 3 10 30 63 64 65 100 127 128 129 191 192 193 200 255 256
                    257 1000)
         nconc (loop for init-word in '(0 1)
                     collect (cons (utf8-strict-buffer n
                                                       :seed (+ n init-word 3))
                                   init-word)))
   ;; whitespace/surrogate runs straddling the 128-byte chunk boundary
   (let ((buf (make-array 260 :element-type '(unsigned-byte 8)
                          :initial-element 65)))
     (loop for i from 124 below 132 do (setf (aref buf i) 32))
     (list (cons buf 0) (cons buf 1)))
   (let ((buf (make-array 260 :element-type '(unsigned-byte 8)
                          :initial-element 65)))
     ;; illegal surrogate straddling the boundary
     (setf (aref buf 126) #xED (aref buf 127) #xA0)
     (list (cons buf 0)))
   (let ((buf (make-array 260 :element-type '(unsigned-byte 8)
                          :initial-element 65)))
     ;; the ED itself is the last byte of chunk 0
     (setf (aref buf 127) #xED (aref buf 128) #xA0)
     (list (cons buf 0)))
   (let ((buf (file-prefix "tests/plato1g.txt")))
     (when buf (list (cons buf 0) (cons buf 1))))))


;; one PARACHUTE test per kernel

(defparameter *ascii-ids* (ids *ascii-buffers*))
;; Each buffer once as it is and once under POSIXLY_CORRECT.
(defparameter *ascii-ws-ids*
  (append (ws-ids *ascii-buffers*)
          (loop for (bytes . ws) in *ascii-buffers*
                collect (register bytes ws t))))
(defparameter *utf8-ids* (ids *utf8-buffers*))
(defparameter *utf8-ws-ids* (ws-ids *utf8-buffers*))
(defparameter *utf8-strict-ids* (ids *utf8-strict-buffers*))
(defparameter *utf8-strict-ws-ids* (ws-ids *utf8-strict-buffers*))

(def-kernel-test count-lines-ascii *ascii-ids*)
(def-kernel-test count-words-ascii *ascii-ws-ids*)
(def-kernel-test count-chars-ascii *ascii-ids*)
(def-kernel-test count-lines-and-words-ascii *ascii-ws-ids*)
(def-kernel-test count-lines-and-chars-ascii *ascii-ids*)
(def-kernel-test count-words-and-chars-ascii *ascii-ws-ids*)
(def-kernel-test count-lines-words-and-chars-ascii *ascii-ws-ids*)

(def-kernel-test count-chars-utf8 *utf8-ids*)
(def-kernel-test count-words-utf8 *utf8-ws-ids*)
(def-kernel-test count-lines-and-words-utf8 *utf8-ws-ids*)
(def-kernel-test count-lines-and-chars-utf8 *utf8-ids*)
(def-kernel-test count-words-and-chars-utf8 *utf8-ws-ids*)
(def-kernel-test count-lines-words-and-chars-utf8 *utf8-ws-ids*)

(def-kernel-test count-chars-utf8-strict *utf8-strict-ids*)
(def-kernel-test count-lines-and-chars-utf8-strict *utf8-strict-ids*)
(def-kernel-test count-words-and-chars-utf8-strict *utf8-strict-ws-ids*)
(def-kernel-test count-lines-words-and-chars-utf8-strict *utf8-strict-ws-ids*)

(parachute:define-test strict-utf8-chunk-boundary-carry
  (let* ((prefix
          (make-array 63 :element-type '(unsigned-byte 8) :initial-element 65))
         (suffix
          (make-array 63 :element-type '(unsigned-byte 8) :initial-element 66))
         ;; [63 'A'] + [#xED #xA0] (illegal surrogate) + [63 'B']
         (full (coerce (append (coerce prefix 'list) '(#xED #xA0)
                               (coerce suffix 'list))
                       '(simple-array (unsigned-byte 8) (*))))
         (chunk1 (subseq full 0 64)) ; ends with #xED
         (chunk2 (subseq full 64))  ; begins with #xA0
         ;; [63 'A'] + [#xE2 #x82 #xAC] (valid U+20AC) + [63 'B']
         (valid3 (coerce (append (coerce prefix 'list) '(#xE2 #x82 #xAC)
                                 (coerce suffix 'list))
                         '(simple-array (unsigned-byte 8) (*))))
         (v3-c1 (subseq valid3 0 65)) ; ends with #xE2 #x82
         (v3-c2 (subseq valid3 65))  ; begins with #xAC
         ;; [62 'A'] + [#xF0 #x9F #x98 #x80] (valid U+1F600) + [62 'B']
         (valid4 (coerce (append (subseq (coerce prefix 'list) 0 62)
                                 '(#xF0 #x9F #x98 #x80)
                                 (subseq (coerce suffix 'list) 0 62))
                         '(simple-array (unsigned-byte 8) (*))))
         (v4-c1 (subseq valid4 0 64)) ; ends with #xF0 #x9F
         (v4-c2 (subseq valid4 64))) ; begins with #x98 #x80
    (with-sap-from-bytes (sap full)
      (let ((total-chars
             (nth-value 2 (count-chars-utf8-strict sap (length full) 0))))
        (parachute:is = 126 total-chars)
        (with-sap-from-bytes (c1-sap chunk1)
          (with-sap-from-bytes (c2-sap chunk2)
            (multiple-value-bind (_1 __1 c1-chars st1)
                (count-chars-utf8-strict c1-sap (length chunk1) 0)
              (declare (ignore _1 __1))
              (let ((c2-chars (nth-value 2 (count-chars-utf8-strict
                                            c2-sap (length chunk2) st1))))
                (parachute:is = total-chars (+ c1-chars c2-chars))
                #+wc-avx2
                (parachute:is eql t
                              (equal
                               (multiple-value-list (count-chars-utf8-strict
                                                     c2-sap (length chunk2) st1))
                               (multiple-value-list (count-chars-utf8-strict-avx2
                                                     c2-sap (length chunk2) st1))))
                #+wc-avx512
                (parachute:is eql t
                              (equal
                               (multiple-value-list (count-chars-utf8-strict
                                                     c2-sap (length chunk2) st1))
                               (multiple-value-list
                                (count-chars-utf8-strict-avx512
                                 c2-sap (length chunk2) st1))))))))))
    (dolist (pair (list (list valid3 v3-c1 v3-c2 127)
                        (list valid4 v4-c1 v4-c2 125)))
      (destructuring-bind (buf c1 c2 want) pair
        (with-sap-from-bytes (bsap buf)
          (parachute:is = want (nth-value 2 (count-chars-utf8-strict
                                             bsap (length buf) 0))))
        (with-sap-from-bytes (c1s c1)
          (with-sap-from-bytes (c2s c2)
            (multiple-value-bind (_1 __1 n1 st1)
                (count-chars-utf8-strict c1s (length c1) 0)
              (declare (ignore _1 __1))
              (let ((n2 (nth-value 2 (count-chars-utf8-strict
                                      c2s (length c2) st1))))
                (parachute:is = want (+ n1 n2))))))))))

(parachute:define-test public-api-smoke-test
  (let ((text (sb-ext:string-to-octets
               (format nil "hello world~%second line~%third line~%"))))
    (with-sap-from-bytes (sap text)
      (let ((len (length text)))
        ;; SAP tier
        (parachute:is = 3 (count-lines-sap sap len))
        (parachute:is = 1
                      (length (multiple-value-list (count-lines-sap sap len))))
        (parachute:is = 6 (count-words-sap sap len))
        (parachute:is = len (count-chars-ascii-sap sap len))
        (parachute:is = len (count-bytes-sap sap len :implementation :generic))
        (multiple-value-bind (l w) (count-lines-and-words-sap sap len)
          (parachute:is = 3 l)
          (parachute:is = 6 w))
        (multiple-value-bind (l w c)
            (count-lines-words-and-chars-ascii-sap sap len)
          (parachute:is = 3 l)
          (parachute:is = 6 w)
          (parachute:is = len c)))))
  ;; Path tier on wordcount.asd (standardized 5-value return: lines words chars
  ;; bytes err)
  (multiple-value-bind (lines words chars bytes err)
      (count-lines "wordcount.asd")
    (parachute:is eql t (null err))
    (parachute:is eql t (> lines 0))
    (parachute:is = 0 words)
    (parachute:is = 0 chars)
    (parachute:is eql t (> bytes 0)))
  (multiple-value-bind (lines words chars bytes err)
      (count-words "wordcount.asd")
    (parachute:is eql t (null err))
    (parachute:is = 0 lines)
    (parachute:is eql t (> words 0))
    (parachute:is = 0 chars)
    (parachute:is eql t (> bytes 0)))
  (multiple-value-bind (l w c b err)
      (count-lines-words-and-chars-utf8-path "wordcount.asd")
    (parachute:is eql t (null err))
    (parachute:is eql t (> l 0))
    (parachute:is eql t (> w 0))
    (parachute:is eql t (> c 0))
    (parachute:is = b (nth-value 3 (count-lines "wordcount.asd"))))
  ;; FD tier: count-bytes-fd must preserve file offset on seekable files
  (let ((fd (sb-posix:open "wordcount.asd" sb-posix:o-rdonly)))
    (unwind-protect
         (progn
           (parachute:is = 0 (sb-posix:lseek fd 0 sb-posix:seek-cur))
           (multiple-value-bind (l w c b err) (count-bytes-fd fd)
             (parachute:is eql t (null err))
             (parachute:is = 0 l)
             (parachute:is = 0 w)
             (parachute:is = 0 c)
             (parachute:is eql t (> b 0))
             ;; Crucial check: fd offset must not have been moved to EOF
             (parachute:is = 0 (sb-posix:lseek fd 0 sb-posix:seek-cur))))
      (sb-posix:close fd))))

(defconstant +test-mask-chars+ 1)
(defconstant +test-mask-words+ 2)
(defconstant +test-mask-lines+ 4)

(defun %merge-two-chunks (mask c1 c2)
  "Reference 3-state associative merge for chunk C1 followed by C2."
  (destructuring-bind (l1 w1 ch1 end1 any1 sv1 st1) c1
    (declare (ignore st1))
    (destructuring-bind (l2 w2 ch2 end2 any2 sv2 st2) c2
      (let* ((adj (+ w1 w2 (if (and (= end1 1) (= sv2 1)) -1 0)))
             (new-end (if (= any2 1) end2 end1))
             (new-any (if (or (= any1 1) (= any2 1)) 1 0))
             (new-sv (if (= any1 1) sv1 sv2)))
        (list (if (plusp (logand mask +test-mask-lines+)) (+ l1 l2) 0)
              (if (plusp (logand mask +test-mask-words+)) adj 0)
              (if (plusp (logand mask +test-mask-chars+)) (+ ch1 ch2) 0)
              new-end new-any new-sv st2)))))

(defun %utf8-bytes (codepoints)
  "Encode a sequence of integers/strings/byte-vectors into a UTF-8 octet vector."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (dolist (item codepoints)
      (etypecase item
        (string
         (loop for b across (sb-ext:string-to-octets item :external-format :utf-8)
               do (vector-push-extend b out)))
        (integer
         (if (< item #x80)
             (vector-push-extend item out)
             (loop for b across (sb-ext:string-to-octets
                                 (string (code-char item))
                                 :external-format :utf-8)
                   do (vector-push-extend b out))))
        (vector
         (loop for b across item do (vector-push-extend b out)))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun bytewise-words (bytes in-word posixly)
  "Count one byte at a time the words that start in BYTES, as the C locale
has them.  IN-WORD is 1 when the byte before BYTES is in a word."
  (loop with inside = (= in-word 1)
        for byte across bytes
        for space = (or (= byte 32)
                        (<= 9 byte 13)
                        (and (= byte #xA0) (not posixly)))
        count (not (or space inside))
        do (setf inside (not space))))

(parachute:define-test c-locale-words-match-a-bytewise-count
  (dolist (id *ascii-ws-ids*)
    (destructuring-bind (bytes in-word &optional posixly) (aref *cases* id)
      (with-sap-from-bytes (sap bytes)
        (dolist (impl '(:generic #+wc-avx2 :avx2 #+wc-avx512 :avx512))
          (dolist (mask (list +test-mask-words+
                              (logior +test-mask-lines+ +test-mask-words+)))
            (parachute:is = (bytewise-words bytes in-word posixly)
                          (nth-value 1 (dispatch-kernel
                                        impl mask nil sap (length bytes)
                                        in-word 0 nil posixly)))))))))

(parachute:define-test c-locale-word-engine
  ;; As in GNU wc, only white space ends a word in the C locale, so control
  ;; bytes and bytes over 127 are parts of words.  White space is 9 to 13, 32
  ;; and #xA0, which POSIXLY_CORRECT takes away.
  (dolist (impl '(:generic #+wc-avx2 :avx2 #+wc-avx512 :avx512))
    ;; bytes, POSIXLY_CORRECT, words, ends in a word, starts in a word
    (dolist (row (list (list #(#x61 #x00 #x62) nil 1 1 1)
                       (list #(#x00 #x01 #x7F) nil 1 1 1)
                       (list #(#x80 #xC0 #xFE #xFF) nil 1 1 1)
                       (list #(#x61 #x85 #x62) nil 1 1 1)
                       (list #(#x61 #xA0 #x62) nil 2 1 1)
                       (list #(#x61 #xA0 #x62) t 1 1 1)
                       (list #(#xA0 #x61) nil 1 1 0)
                       ;; a borrow between lanes would take ! for a space
                       (list #(#x61 #x20 #x21 #x20 #x62) nil 3 1 1)
                       (list #(#x20 #x00 #x62) nil 1 1 0)
                       (list #(#x61 #x00 #x20) nil 1 0 1)))
      (destructuring-bind (bytes posixly want-words want-end want-first) row
        (with-sap-from-bytes (sap bytes)
          (multiple-value-bind (l w c end any first)
              (dispatch-kernel impl +test-mask-words+ nil sap (length bytes)
                               0 0 nil posixly)
            (declare (ignore l c any))
            (parachute:is = want-words w)
            (parachute:is = want-end end)
            (parachute:is = want-first first)))))
    ;; Two parts put together count what the whole does.
    (let ((buf (random-buffer 1100 :seed 7)))
      (with-sap-from-bytes (sap buf)
        (let ((whole (multiple-value-list
                      (dispatch-kernel impl +test-mask-words+ nil sap 1100
                                       0 0 nil nil))))
          (dolist (split '(1 31 32 33 63 64 65 127 128 129 511 512 513 1099))
            (let ((merged (%merge-two-chunks
                           +test-mask-words+
                           (multiple-value-list
                            (dispatch-kernel impl +test-mask-words+ nil sap
                                             split 0 0 nil nil))
                           (multiple-value-list
                            (dispatch-kernel impl +test-mask-words+ nil
                                             (sb-sys:sap+ sap split)
                                             (- 1100 split) 0 0 nil nil)))))
              (parachute:is = (second whole) (second merged))
              (parachute:is = (fourth whole) (fourth merged)))))))))

(parachute:define-test utf8-word-classification-and-posixly-correct
  (let ((ws-separators '(#x00A0 #x1680 #x2000 #x2001 #x2002 #x2003 #x2004
                         #x2005 #x2006 #x2007 #x2008 #x2009 #x200A #x2028
                         #x2029 #x202F #x205F #x3000))
        (nbspaces '(#x00A0 #x2007 #x202F #x2060))
        (impls '(:generic #+wc-avx2 :avx2 #+wc-avx512 :avx512)))
    (dolist (impl impls)
      ;; All non-ASCII Unicode White_Space (except nbspace under POSIXLY_CORRECT)
      (dolist (cp ws-separators)
        (let ((buf (%utf8-bytes (list "alpha" cp "beta"))))
          (with-sap-from-bytes (sap buf)
            (parachute:is = 2
                          (nth-value 1 (dispatch-kernel impl +test-mask-words+
                                                        :chars-strict sap
                                                        (length buf)
                                                        0 0 t nil))))))
      ;; U+0085 (NEL) is transparent C1 control (GNU wc 9.12 / glibc parity)
      (dolist (posix '(nil t))
        (let ((joined (%utf8-bytes (list "alpha" #x0085 "beta")))
              (alone (%utf8-bytes (list #x0085))))
          (with-sap-from-bytes (sj joined)
            (parachute:is = 1
                          (nth-value 1 (dispatch-kernel impl +test-mask-words+
                                                        :chars-strict sj
                                                        (length joined)
                                                        0 0 t posix))))
          (with-sap-from-bytes (sa alone)
            (parachute:is = 0
                          (nth-value 1 (dispatch-kernel impl +test-mask-words+
                                                        :chars-strict sa
                                                        (length alone)
                                                        0 0 t posix))))))
      ;; nbspaces: word separators by default, visible under POSIXLY_CORRECT=1
      (dolist (cp nbspaces)
        (let ((joined (%utf8-bytes (list "alpha" cp "beta")))
              (alone (%utf8-bytes (list cp))))
          (with-sap-from-bytes (sj joined)
            (parachute:is = 2
                          (nth-value 1 (dispatch-kernel impl +test-mask-words+
                                                        :chars-strict sj
                                                        (length joined)
                                                        0 0 t nil)))
            (parachute:is = 1
                          (nth-value 1 (dispatch-kernel impl +test-mask-words+
                                                        :chars-strict sj
                                                        (length joined)
                                                        0 0 t t))))
          (with-sap-from-bytes (sa alone)
            (parachute:is = 0
                          (nth-value 1 (dispatch-kernel impl +test-mask-words+
                                                        :chars-strict sa
                                                        (length alone)
                                                        0 0 t nil)))
            (parachute:is = 1
                          (nth-value 1 (dispatch-kernel impl +test-mask-words+
                                                        :chars-strict sa
                                                        (length alone)
                                                        0 0 t t))))))
      ;; Cf format chars (U+200B, U+FEFF) are visible
      (dolist (cf '(#x200B #xFEFF))
        (let ((buf (%utf8-bytes (list "a " cf " b"))))
          (with-sap-from-bytes (sap buf)
            (parachute:is = 3
                          (nth-value 1 (dispatch-kernel impl +test-mask-words+
                                                        :chars-strict sap
                                                        (length buf)
                                                        0 0 t nil))))))
      ;; Emoji, CJK, Cyrillic, Arabic, and Tier-2 mixed pages (U+0378 Cn vs U+037A Lm)
      (let* ((buf (%utf8-bytes
                   (list "hi " #x1F600 " " #x4E2D #xAC00 " "
                         #x0416 " " #x0627 " " "x" #x0378 "y" " " #x037A
                         " " #x1FFFE "z")))
             (mask (logior +test-mask-lines+ +test-mask-words+ +test-mask-chars+)))
        (with-sap-from-bytes (sap buf)
          (multiple-value-bind (l w c)
              (dispatch-kernel impl mask :chars-strict sap (length buf)
                               0 0 t nil)
            (parachute:is = 0 l)
            ;; hi (1), emoji (2), CJK+Hangul (3), Cyrillic (4), Arabic (5),
            ;; x<Cn>y (6), <Lm> (7), <Cn>z (8)
            (parachute:is = 8 w)
            (parachute:is = 20 c)))))))

(parachute:define-test utf8-strict-rfc3629-edge-cases
  (let ((cases
          ;; (bytes expected-strict-chars expected-utf8-words)
          (list (list #(#xC0 #x80) 0 0)                   ; overlong 2B
                (list #(#xC1 #xBF) 0 0)                   ; overlong 2B
                (list #(#xE0 #x80 #x80) 0 0)              ; overlong 3B
                (list #(#xE0 #x9F #xBF) 0 0)              ; overlong 3B max
                (list #(#xE0 #xA0 #x80) 1 1)              ; U+0800 valid min 3B
                (list #(#xED #x9F #xBB) 1 1)              ; U+D7FB assigned max pre-surrogate
                (list #(#xED #x9F #xBF) 1 0)              ; U+D7FF valid UTF-8, Cn unassigned
                (list #(#xED #xA0 #x80) 0 0)              ; U+D800 surrogate invalid
                (list #(#xED #xBF #xBF) 0 0)              ; U+DFFF surrogate invalid
                (list #(#xF0 #x80 #x80 #x80) 0 0)         ; overlong 4B
                (list #(#xF0 #x8F #xBF #xBF) 0 0)         ; overlong 4B max
                (list #(#xF0 #x90 #x80 #x80) 1 1)         ; U+10000 valid min 4B
                (list #(#xF4 #x8F #xBF #xBD) 1 1)         ; U+10FFFD PUA visible
                (list #(#xF4 #x8F #xBF #xBF) 1 0)         ; U+10FFFF valid UTF-8, Cn nonchar
                (list #(#xF4 #x90 #x80 #x80) 0 0)         ; > U+10FFFF invalid
                (list #(#xF5 #x80 #x80 #x80) 0 0)         ; F5 invalid lead
                (list #(#x80 #xBF #xFF) 0 0)              ; stray continuations + FF
                (list #(#x61 #xE2 #x82 #x62) 2 1)         ; truncated 3B between a and b
                (list #(#x61 #xF0 #x9F #x98 #x62) 2 1)))) ; truncated 4B between a and b
    (dolist (impl '(:generic #+wc-avx2 :avx2 #+wc-avx512 :avx512))
      (dolist (c cases)
        (destructuring-bind (bytes want-c want-w) c
          (let ((vec (coerce bytes '(simple-array (unsigned-byte 8) (*)))))
            (with-sap-from-bytes (sap vec)
              (multiple-value-bind (l w ch)
                  (dispatch-kernel impl (logior +test-mask-words+ +test-mask-chars+)
                                   :chars-strict sap (length vec)
                                   0 0 t nil)
                (declare (ignore l))
                (parachute:is = want-c ch)
                (parachute:is = want-w w)))))))))

(parachute:define-test fd-scheduler-mt-offset-and-pipe-carry
  (let* ((tmp (format nil "/tmp/wc-phase6-~D-~D.txt"
                      (sb-posix:getpid) (get-universal-time)))
         ;; Build ~4.5 KiB buffer placing multi-byte UTF-8 right across 256B/512B/1024B cuts
         (parts '())
         (pattern (%utf8-bytes (list "abc " #x00E9 "def" #x20AC " " #x1F600
                                     #x00A0 "gh" #x2060 "ij" #x0085 "k" #x200B "m" #x0A))))
    (loop repeat 180 do (push pattern parts))
    (let* ((data (apply #'concatenate '(simple-array (unsigned-byte 8) (*)) parts))
           (total-len (length data))
           (mask (logior +test-mask-lines+ +test-mask-words+ +test-mask-chars+)))
      (unwind-protect
           (progn
             (with-open-file (out tmp :direction :output
                                      :if-exists :supersede
                                      :element-type '(unsigned-byte 8))
               (write-sequence data out))
             ;; Verify linear vs MT (4 threads) on chunk-size=256 from offset 0 and non-zero offsets
             (dolist (posix '(nil t))
               (dolist (utf8-w '(nil t))
                 (let ((cmode (if utf8-w :chars-strict :chars)))
                   (dolist (offset '(0 7 255 257))
                     (let ((tail-len (- total-len offset)))
                       (multiple-value-bind (exp-l exp-w exp-c)
                           (with-sap-from-bytes (sap data)
                             (dispatch-kernel :generic mask cmode
                                              (sb-sys:sap+ sap offset) tail-len
                                              0 0 utf8-w posix))
                         (let ((fd1 (sb-posix:open tmp sb-posix:o-rdonly))
                               (fd4 (sb-posix:open tmp sb-posix:o-rdonly)))
                           (unwind-protect
                                (progn
                                  (when (plusp offset)
                                    (sb-posix:lseek fd1 offset sb-posix:seek-set)
                                    (sb-posix:lseek fd4 offset sb-posix:seek-set))
                                  (let ((impl (or #+wc-avx512 :avx512 #+wc-avx2 :avx2
                                                  :generic)))
                                    (multiple-value-bind (l1 w1 c1 b1 e1)
                                        (process-fd fd1 mask cmode impl 1 256 utf8-w posix)
                                      (multiple-value-bind (l4 w4 c4 b4 e4)
                                          (process-fd fd4 mask cmode impl 4 256 utf8-w posix)
                                        (parachute:is eql nil e1)
                                        (parachute:is eql nil e4)
                                        (parachute:is = exp-l l1)
                                        (parachute:is = exp-w w1)
                                        (parachute:is = exp-c c1)
                                        (parachute:is = tail-len b1)
                                        (parachute:is = exp-l l4)
                                        (parachute:is = exp-w w4)
                                        (parachute:is = exp-c c4)
                                        (parachute:is = tail-len b4)))))
                             (sb-posix:close fd1)
                             (sb-posix:close fd4)))))))))
             ;; Pipe streaming with tiny 64-byte chunk reads across multi-byte boundaries
             (let ((pipe-slice (subseq data 0 2048)))
               (multiple-value-bind (exp-l exp-w exp-c)
                   (with-sap-from-bytes (sap pipe-slice)
                     (dispatch-kernel :generic mask :chars-strict sap (length pipe-slice)
                                      0 0 t nil))
                 (multiple-value-bind (rfd wfd) (sb-posix:pipe)
                   (unwind-protect
                        (progn
                          (sb-sys:with-pinned-objects (pipe-slice)
                            (let ((written 0)
                                  (len (length pipe-slice))
                                  (sap (sb-sys:vector-sap pipe-slice)))
                              (loop while (< written len)
                                    do (incf written
                                             (sb-posix:write wfd (sb-sys:sap+ sap written)
                                                             (- len written))))))
                          (sb-posix:close wfd)
                          (setf wfd -1)
                          (let ((impl (or #+wc-avx512 :avx512 #+wc-avx2 :avx2
                                          :generic)))
                            (multiple-value-bind (pl pw pc pb pe)
                                (process-fd-linear rfd mask :chars-strict impl 64 t nil)
                              (parachute:is eql nil pe)
                              (parachute:is = exp-l pl)
                              (parachute:is = exp-w pw)
                              (parachute:is = exp-c pc)
                              (parachute:is = (length pipe-slice) pb))))
                     (when (>= wfd 0) (ignore-errors (sb-posix:close wfd)))
                     (sb-posix:close rfd))))))
        (ignore-errors (delete-file tmp))))))

(parachute:define-test cross-backend-randomized-fuzz
  (let ((seed 123456789)
        (mask (logior +test-mask-lines+ +test-mask-words+ +test-mask-chars+))
        (palette (list (sb-ext:string-to-octets "a" :external-format :utf-8)
                       (sb-ext:string-to-octets " " :external-format :utf-8)
                       (sb-ext:string-to-octets (string #\Newline) :external-format :utf-8)
                       #(#x00) #(#x07) #(#x7F) #(#x80) #(#xC0 #x80)
                       #(#xED #xA0 #x80) #(#xF4 #x90 #x80 #x80)
                       (%utf8-bytes '(#x0085))
                       (%utf8-bytes '(#x00A0))
                       (%utf8-bytes '(#x2007))
                       (%utf8-bytes '(#x200B))
                       (%utf8-bytes '(#x2060))
                       (%utf8-bytes '(#x0378))
                       (%utf8-bytes '(#x0416))
                       (%utf8-bytes '(#x4E2D))
                       (%utf8-bytes '(#x1F600)))))
    (flet ((next-rand (n)
             (setf seed (logand (+ (* seed 1664525) 1013904223) #xFFFFFFFF))
             (mod seed n)))
      (let* ((npal (length palette))
             (stream-vec (make-array 0 :element-type '(unsigned-byte 8)
                                       :adjustable t :fill-pointer 0)))
        (loop repeat 600
              do (let ((tok (nth (next-rand npal) palette)))
                   (loop for b across tok do (vector-push-extend b stream-vec))))
        (let ((full (coerce stream-vec '(simple-array (unsigned-byte 8) (*)))))
          (dolist (len '(0 1 7 8 9 15 16 31 32 33 63 64 65 127 128 129 257 513 1025))
            (when (<= len (length full))
              (let ((sub (subseq full 0 len)))
                (with-sap-from-bytes (sap sub)
                  (dolist (utf8-w '(nil t))
                    (let ((cmode (if utf8-w :chars-strict :chars)))
                      (dolist (posix (if utf8-w '(nil t) '(nil)))
                        (let ((ref (multiple-value-list
                                    (dispatch-kernel :generic mask cmode sap len
                                                     0 0 utf8-w posix))))
                          ;; Cross-backend agreement
                          (dolist (impl '(#+wc-avx2 :avx2 #+wc-avx512 :avx512))
                            (let ((got (multiple-value-list
                                        (dispatch-kernel impl mask cmode sap len
                                                         0 0 utf8-w posix))))
                              (parachute:is eql t (equal ref got))))
                          ;; Associative split agreement at midpoint across all backends
                          (when (>= len 2)
                            (let ((split (ash len -1)))
                              (dolist (impl '(:generic #+wc-avx2 :avx2
                                              #+wc-avx512 :avx512))
                                (let* ((c1 (multiple-value-list
                                            (dispatch-kernel impl mask cmode sap split
                                                             0 0 utf8-w posix)))
                                       (c2 (multiple-value-list
                                            (dispatch-kernel impl mask cmode
                                                             (sb-sys:sap+ sap split)
                                                             (- len split)
                                                             0 (seventh c1) utf8-w posix)))
                                       (merged (%merge-two-chunks mask c1 c2)))
                                  (parachute:is eql t (equal ref merged)))))))))))))))))))

;;; Code point predicates and the UTF-8 lead byte mask

(parachute:define-test utf8-lead-mask-and-code-point-predicates
  (let ((mask (guaranteed-visible-utf8-lead-mask)))
    (parachute:is = #x00005BF00F0F9FFC mask)
    (parachute:false (logbitp (- #xC1 #xC0) mask))
    (parachute:true (logbitp (- #xC2 #xC0) mask))
    (parachute:true (logbitp (- #xE4 #xC0) mask))
    (parachute:false (logbitp (- #xF0 #xC0) mask)))
  (parachute:true (unicode-visible-code-p #x4E00))
  (parachute:true (unicode-visible-code-p #x1F600))
  (parachute:true (unicode-visible-code-p #x200B))
  (parachute:false (unicode-visible-code-p #x0378))
  (parachute:true (unicode-whitespace-code-p #x00A0))
  (parachute:true (unicode-whitespace-code-p #x3000))
  (parachute:false (unicode-whitespace-code-p #x200B)))

(let ((result (parachute:test :wordcount.api)))
  (sb-ext:exit :code (if (eq (parachute:status result) :passed) 0 1)))

;;; test-avx512-kernels.lisp ends here

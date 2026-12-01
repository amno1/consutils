;;; tests/test-kernels.lisp -- the base64 and line-wrap kernels against the
;;; original array encoder (ENCODE-BASE64-GENERIC) and a plain wrapper.
;;;
;;;   sbcl --non-interactive --load tests/test-kernels.lisp
;;;
;;; Run from the basenc/ directory.  Checks every implementation this build
;;; has (:generic, and :avx512 when the build and the CPU have it).

(require :asdf)
(asdf:load-asd
 (merge-pathnames "../basenc.asd"
                  (or *load-truename* *default-pathname-defaults*)))
(asdf:load-system :basenc-common)

(in-package :basenc.cli)

(defvar *failures* 0)
(defvar *checks* 0)

(defmacro check (form &rest message)
  `(progn (incf *checks*)
          (unless ,form
            (incf *failures*)
            (when (< *failures* 20)
              (format t "~&FAIL: ~a~@[ ~?~]~%" ',form
                      ,(when message `(first ',message)) ,@(rest message))))))

(defun random-bytes (n state)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (random 256 state)))))

(defun sap-encode (input impl url)
  (let* ((n (length input))
         (out (make-array (+ 64 (* 4 (ceiling n 3)))
                          :element-type '(unsigned-byte 8)
                          :initial-element #xAA))
         (written 0))
    (sb-sys:with-pinned-objects (input out)
      (setf written (encode-base64-sap (sb-sys:vector-sap input) n
                                       (sb-sys:vector-sap out)
                                       :url url :implementation impl)))
    ;; the 64 guard bytes after the output must be untouched
    (values (subseq out 0 written)
            (every (lambda (b) (= b #xAA)) (subseq out (* 4 (ceiling n 3)))))))

(defun reference-wrap (bytes width col)
  "Newline after every WIDTH bytes, lazily, as WRAP-WRITE does."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t
                         :fill-pointer 0)))
    (loop for b across bytes
          do (when (= col width) (vector-push-extend 10 out) (setf col 0))
             (vector-push-extend b out)
             (incf col))
    (values (coerce out '(simple-array (unsigned-byte 8) (*))) col)))

(defun sap-wrap (input width col impl)
  (let* ((n (length input))
         (out (make-array (+ 64 n (ceiling (+ n col) width) 1)
                          :element-type '(unsigned-byte 8)
                          :initial-element #xAA))
         (bound (+ n (ceiling (+ n col) width)))
         written new-col)
    (sb-sys:with-pinned-objects (input out)
      (multiple-value-setq (written new-col)
        (wrap-lines-sap (sb-sys:vector-sap input) n (sb-sys:vector-sap out)
                        width col
                        :implementation impl)))
    (values (subseq out 0 written) new-col
            (every (lambda (b) (= b #xAA)) (subseq out bound)))))

(let ((state (sb-ext:seed-random-state 42))
      (impls
       (remove-duplicates (list :generic (resolve-implementation :auto)))))
  (format t "implementations: ~{~(~a~)~^, ~}~%" impls)
  (dolist (impl impls)
    ;; Every length up to 700, so every phase of 48-byte blocks and of tails.
    (loop for n from 0 to 700
          do (let ((input (random-bytes n state)))
               (dolist (url '(nil t))
                 (multiple-value-bind (out guard-ok) (sap-encode input impl url)
                   (let ((expected (encode-base64-generic
                                    input (if url +base64url-alphabet-bytes+
                                              +base64-alphabet-bytes+))))
                     (check (equalp out expected) "~(~a~) n=~d url=~a" impl n
                            url)
                     (check guard-ok "wrote past the output: ~(~a~) n=~d" impl
                            n))))))
    ;; Large and awkward sizes.
    (dolist (n '(4093 4096 65535 65536 1000003 3145728))
      (let ((input (random-bytes n state)))
        (check (equalp (sap-encode input impl nil)
                       (encode-base64-generic input +base64-alphabet-bytes+))
               "~(~a~) n=~d" impl n)))
    ;; All 256 byte values in every position of a group.
    (let ((input (make-array 768 :element-type '(unsigned-byte 8))))
      (dotimes (i 768) (setf (aref input i) (mod (* i 7) 256)))
      (check (equalp (sap-encode input impl nil)
                     (encode-base64-generic input +base64-alphabet-bytes+))))
    ;; Wrapping: widths around the vector size, columns before the first line.
    (dolist (width '(1 2 3 4 5 63 64 65 76 77 100 127 128 129 130 255 1000))
      (dolist
          (col (remove-duplicates (list 0 1 (floor width 2) (1- width) width)))
        (when (<= 0 col width)
          (dolist (n '(0 1 2 5 63 64 65 75 76 77 78 152 153 500 4096))
            (let ((input (random-bytes n state)))
              (multiple-value-bind (out new-col guard-ok)
                  (sap-wrap input width col impl)
                (multiple-value-bind (expected expected-col)
                    (reference-wrap input width col)
                  (check (and (equalp out expected) (= new-col expected-col))
                         "wrap ~(~a~) width=~d col=~d n=~d" impl width col n)
                  (check guard-ok
                         "wrap wrote past the output: ~(~a~) width=~d col=~d ~
                          n=~d"
                         impl width col n))))))))))

;;; Encoding and wrapping in one go, against the two steps done separately.
(defun sap-encode-lines (input url width col impl)
  (let* ((n (length input))
         (m (* 4 (ceiling n 3)))
         (bound (+ m (ceiling (+ m col) width)))
         (out (make-array (+ 128 bound) :element-type '(unsigned-byte 8)
                          :initial-element #xAA))
         (scratch (make-array (+ 128 m) :element-type '(unsigned-byte 8)))
         written new-col)
    (sb-sys:with-pinned-objects (input out scratch)
      (multiple-value-setq (written new-col)
        (encode-base64-lines-sap (sb-sys:vector-sap input) n
                                 (sb-sys:vector-sap out)
                                 (sb-sys:vector-sap scratch) url width col
                                 :implementation impl)))
    (values (subseq out 0 written) new-col
            (every (lambda (b) (= b #xAA)) (subseq out bound)))))

(let ((state (sb-ext:seed-random-state 7))
      (impls
       (remove-duplicates (list :generic (resolve-implementation :auto)))))
  (dolist (impl impls)
    (dolist (url '(nil t))
      (dolist (width '(1 7 63 64 65 76 77 100 127 128 129 200 1000 100000))
        (dolist (col (remove-duplicates
                      (list 0 1 (floor width 2) (1- width) width)))
          (when (<= 0 col width)
            (dolist (n (append '(0 1 2 3 47 48 49 95 96 97 191 192 193 208 209
                                 240 255 256 1000 4096 196608 196609)
                               (list (random 5000 state) (random 5000 state))))
              (let ((input (random-bytes n state)))
                (multiple-value-bind (out new-col guard-ok)
                    (sap-encode-lines input url width col impl)
                  (multiple-value-bind (expected expected-col)
                      (reference-wrap (encode-base64-generic
                                       input (if url +base64url-alphabet-bytes+
                                                 +base64-alphabet-bytes+))
                                      width col)
                    (check (and (equalp out expected) (= new-col expected-col))
                           "lines ~(~a~) url=~a width=~d col=~d n=~d" impl url
                           width col n)
                    (check guard-ok
                           "lines wrote past the output: ~(~a~) width=~d ~
                            col=~d n=~d"
                           impl width col n)))))))))))

;;; ENCODE-BASE64-INTO: sub-ranges, output offsets, nothing written outside.
(let ((state (sb-ext:seed-random-state 99)))
  (dotimes (k 3000)
    (let* ((len (random 400 state))
           (input (random-bytes len state))
           (start (random (1+ len) state))
           (end (+ start (random (1+ (- len start)) state)))
           (ostart (random 70 state))
           (size (* 4 (ceiling (- end start) 3)))
           (output
            (make-array (+ ostart size 70) :element-type '(unsigned-byte 8)
                        :initial-element #xAA))
           (url (evenp k))
           (expected (encode-base64-generic (subseq input start end)
                                            (if url +base64url-alphabet-bytes+
                                                +base64-alphabet-bytes+))))
      (check (= size (encode-base64-into input output url start end ostart)))
      (check (equalp (subseq output ostart (+ ostart size)) expected)
             "into start=~d end=~d ostart=~d" start end ostart)
      (check (and (every (lambda (b) (= b #xAA)) (subseq output 0 ostart))
                  (every (lambda (b) (= b #xAA))
                         (subseq output (+ ostart size))))
             "into wrote outside its range: start=~d end=~d ostart=~d" start end
             ostart))))
(check (handler-case (progn (encode-base64-into
                             (random-bytes 10 (sb-ext:seed-random-state 1))
                             (make-array 15 :element-type '(unsigned-byte 8)))
                            nil)
         (error () t))
       "a too short output is an error")

;;; The inline expansion of ENCODE-BASE64-INTO in code of another package.
(let ((f (let ((*package* (find-package :cl-user)))
           (compile nil '(lambda (in out url)
                          (declare
                           (type (simple-array (unsigned-byte 8) (*)) in out))
                          (basenc.cli:encode-base64-into in out url))))))
  (let* ((input (random-bytes 1000 (sb-ext:seed-random-state 5)))
         (out (make-array 1336 :element-type '(unsigned-byte 8))))
    (check (= 1336 (funcall f input out t)))
    (check (equalp out (encode-base64-generic input +base64url-alphabet-bytes+))
           "inline ENCODE-BASE64-INTO called from CL-USER")))

;;; The vector base64 decoder against the portable one, on text with every kind
;;; of damage: bad bytes, `=', newlines at all places, short lines, long lines.
(when (eq (resolve-implementation :auto) :avx512)
  (let ((state (sb-ext:seed-random-state 31337))
        (odd '(10 10 10 61 43 47 45 95 32 0 13 127 128 255 65 122)))
    (flet ((decode-both (encoding text ignore)
             (let ((*simd-decode* nil))
               (multiple-value-bind (a ok-a)
                   (decode-octets encoding text :ignore-garbage ignore
                                  :buffer-size 4096)
                 (let ((*simd-decode* t))
                   (multiple-value-bind (b ok-b)
                       (decode-octets encoding text :ignore-garbage ignore
                                      :buffer-size 4096)
                     (values (and (eq ok-a ok-b) (equalp a b)) a b ok-a
                             ok-b)))))))
      (dotimes (k 12000)
        (let* ((encoding (if (evenp k) :base64 :base64url))
               (data
                (random-bytes (random (case (mod k 4) (0 40) (1 300) (2 3000)
                                            (t 20000)) state) state))
               (text (funcall (encoder-for encoding) data))
               (width (nth (random 14 state)
                          '(1 2 3 4 8 60 61 63 64 65 75 76 77 1000)))
               (wrapped (let ((r (make-array 0 :element-type '(unsigned-byte 8)
                                             :adjustable t :fill-pointer 0)))
                          (loop for i from 0 below (length text) by width
                                do (loop for j from i below (min (length text)
                                                                 (+ i width))
                                         do (vector-push-extend (aref text j)
                                                                r))
                                   (vector-push-extend 10 r))
                          (coerce r '(simple-array (unsigned-byte 8) (*))))))
          (dotimes (hits (random 4 state))
            (when (plusp (length wrapped))
              (let ((pos (random (length wrapped) state)))
                (case (random 3 state)
                  (0 (setf (aref wrapped pos)
                           (nth (random (length odd) state) odd)))
                  (1 (setf wrapped
                           (concatenate '(simple-array (unsigned-byte 8) (*))
                                        (subseq wrapped 0 pos)
                                        (vector
                                         (nth (random (length odd) state) odd))
                                        (subseq wrapped pos))))
                  (t (setf wrapped
                           (concatenate '(simple-array (unsigned-byte 8) (*))
                                        (subseq wrapped 0 pos)
                                        (subseq wrapped (min (length wrapped)
                                                             (1+ pos))))))))))
          (dolist (ignore '(nil t))
            (multiple-value-bind (same a b ok-a ok-b)
                (decode-both encoding wrapped ignore)
              (check same
                     "vector decoder differs: ~(~a~) width=~d length=~d ~
                      ignore=~a  portable ~a/~d vector ~a/~d"
                     encoding width (length wrapped) ignore ok-a (length a) ok-b
                     (length b)))))))))

;;; Base2 against its digits written out one at a time.
(let ((state (sb-ext:seed-random-state 2)))
  (dolist (msb '(t nil))
    (dolist (n '(0 1 7 8 9 15 16 63 64 65 1000 4099))
      (let ((input (random-bytes n state))
            (expected (make-array (* 8 n) :element-type '(unsigned-byte 8))))
        (dotimes (i (* 8 n))
          (multiple-value-bind (byte k) (floor i 8)
            (setf (aref expected i)
                  (if (logbitp (if msb (- 7 k) k) (aref input byte)) 49 48))))
        (check (equalp (funcall (encoder-for (if msb :base2msbf :base2lsbf))
                                input)
                       expected)
               "base2 msb-first=~a n=~d" msb n)))))

;;; Base58 there and back, and libgmp against the conversion in Lisp, at sizes
;;; around the splits of the number.
(let ((state (sb-ext:seed-random-state 58)))
  (dolist (n '(0 1 8 116 117 118 233 234 235 468 469 470 3000))
    (dolist (zeros '(0 1 5))
      (let* ((input (concatenate '(simple-array (unsigned-byte 8) (*))
                                 (make-list zeros :initial-element 0)
                                 (random-bytes n state)))
             (text (funcall (encoder-for :base58) input))
             (lisp-text (let ((sb-gmp:*gmp-disabled* t))
                          (funcall (encoder-for :base58) input))))
        (check (equalp text lisp-text)
               "base58 libgmp and Lisp differ: zeros=~d n=~d" zeros n)
        (check (equalp (decode-octets :base58 text) input)
               "base58 round trip zeros=~d n=~d" zeros n)
        (check (equalp (let ((sb-gmp:*gmp-disabled* t))
                         (decode-octets :base58 text))
                       input)
               "base58 decoding in Lisp zeros=~d n=~d" zeros n)))))

(format t "~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (zerop *failures*) 0 1))

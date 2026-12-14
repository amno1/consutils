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
(asdf:load-system :basenc/common)

(in-package :basenc.api)

(defvar *failures* 0)
(defvar *checks* 0)

(defmacro check (form &rest message)
  `(progn (incf *checks*)
          (unless ,form
            (incf *failures*)
            (when (< *failures* 20)
              (format t "~&FAIL: ~a~@[ ~?~]~%" ',form
                      ,(when message `(first ',message))
                      ,(when message `(list ,@(rest message))))))))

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

;;; All remaining non-base64 encoders & vector decoders:
;;; 1) Base32 / Base32hex encode SAP + fused line-wrap SAP against GENERIC.
(let ((state (sb-ext:seed-random-state 32))
      (impls (remove-duplicates (list :generic (resolve-implementation :auto)))))
  (dolist (impl impls)
    (dolist (hex '(nil t))
      (loop for n from 0 to 400
            do (let* ((input (random-bytes n state))
                      (out-len (* 8 (ceiling n 5)))
                      (out (make-array (+ 64 out-len)
                                       :element-type '(unsigned-byte 8)
                                       :initial-element #xAA))
                      (written (sb-sys:with-pinned-objects (input out)
                                 (encode-base32-sap (sb-sys:vector-sap input) n
                                                    (sb-sys:vector-sap out)
                                                    :hex hex
                                                    :implementation impl)))
                      (expected (encode-base32-generic
                                 input (if hex +base32hex-alphabet-bytes+
                                           +base32-alphabet-bytes+))))
                 (check (equalp (subseq out 0 written) expected)
                        "base32 sap ~(~a~) hex=~a n=~d" impl hex n)
                 (check (every (lambda (b) (= b #xAA)) (subseq out out-len))
                        "base32 guard ~(~a~) hex=~a n=~d" impl hex n)))
      (dolist (width '(1 7 63 64 65 76 128 200))
        (dolist (col (remove-duplicates
                      (list 0 1 (floor width 2) (1- width) width)))
          (when (<= 0 col width)
            (dolist (n '(0 1 5 39 40 41 159 160 161 184 185 1000))
              (let* ((input (random-bytes n state))
                     (m (* 8 (ceiling n 5)))
                     (bound (+ m (ceiling (+ m col) width)))
                     (out (make-array (+ 128 bound)
                                      :element-type '(unsigned-byte 8)
                                      :initial-element #xAA))
                     (scratch (make-array (+ 128 m)
                                          :element-type '(unsigned-byte 8)))
                     written new-col)
                (sb-sys:with-pinned-objects (input out scratch)
                  (multiple-value-setq (written new-col)
                    (encode-base32-lines-sap
                     (sb-sys:vector-sap input) n (sb-sys:vector-sap out)
                     (sb-sys:vector-sap scratch) hex width col
                     :implementation impl)))
                (multiple-value-bind (expected expected-col)
                    (reference-wrap
                     (encode-base32-generic
                      input (if hex +base32hex-alphabet-bytes+
                                +base32-alphabet-bytes+))
                     width col)
                  (check (and (equalp (subseq out 0 written) expected)
                              (= new-col expected-col))
                         "base32 lines ~(~a~) hex=~a w=~d c=~d n=~d"
                         impl hex width col n)
                  (check (every (lambda (b) (= b #xAA)) (subseq out bound))
                         "base32 lines guard ~(~a~) w=~d c=~d n=~d"
                         impl width col n))))))))))

;;; 2) Base16 & Z85 SAP encoders against portable references.
(defun ref-encode-base16 (input)
  (let* ((n (length input))
         (out (make-array (* 2 n) :element-type '(unsigned-byte 8))))
    (dotimes (i n out)
      (let ((b (aref input i)))
        (setf (aref out (* 2 i)) (aref +base16-alphabet-bytes+ (ash b -4))
              (aref out (1+ (* 2 i))) (aref +base16-alphabet-bytes+ (logand b 15)))))))

(defun ref-encode-z85 (input)
  (let* ((n (length input))
         (out (make-array (* 5 (floor n 4)) :element-type '(unsigned-byte 8))))
    (loop for i from 0 below n by 4
          for p from 0 by 5
          do (let ((v (logior (ash (aref input i) 24)
                              (ash (aref input (+ i 1)) 16)
                              (ash (aref input (+ i 2)) 8)
                              (aref input (+ i 3)))))
               (loop for j from 4 downto 0
                     do (multiple-value-bind (q r) (floor v 85)
                          (setf (aref out (+ p j))
                                (aref +z85-alphabet-bytes+ r)
                                v q)))))
    out))

(let ((state (sb-ext:seed-random-state 1685))
      (impls (remove-duplicates (list :generic (resolve-implementation :auto)))))
  (dolist (impl impls)
    (dolist (n '(0 1 2 15 31 32 33 63 64 65 127 128 129 1000))
      (let* ((input (random-bytes n state))
             (out (make-array (+ 64 (* 2 n)) :element-type '(unsigned-byte 8)
                              :initial-element #xAA))
             (written (sb-sys:with-pinned-objects (input out)
                        (encode-base16-sap (sb-sys:vector-sap input) n
                                           (sb-sys:vector-sap out)
                                           :implementation impl))))
        (check (equalp (subseq out 0 written) (ref-encode-base16 input))
               "base16 sap ~(~a~) n=~d" impl n)
        (check (every (lambda (b) (= b #xAA)) (subseq out (* 2 n)))
               "base16 guard ~(~a~) n=~d" impl n)))
    (dolist (n '(0 4 8 28 32 36 64 68 96 100 1024))
      (let* ((input (random-bytes n state))
             (out-len (* 5 (floor n 4)))
             (out (make-array (+ 64 out-len) :element-type '(unsigned-byte 8)
                              :initial-element #xAA))
             (written (sb-sys:with-pinned-objects (input out)
                        (encode-z85-sap (sb-sys:vector-sap input) n
                                        (sb-sys:vector-sap out)
                                        :implementation impl))))
        (check (equalp (subseq out 0 written) (ref-encode-z85 input))
               "z85 sap ~(~a~) n=~d" impl n)
        (check (every (lambda (b) (= b #xAA)) (subseq out out-len))
               "z85 guard ~(~a~) n=~d" impl n)))))

;;; Boundary values for Z85 (0x00000000, 0xFFFFFFFF, overflow > 0xFFFFFFFF).
(let ((v0 (coerce #(0 0 0 0 #xff #xff #xff #xff) '(simple-array (unsigned-byte 8) (*)))))
  (check (equalp (encode-z85 v0)
                 (map '(simple-array (unsigned-byte 8) (*)) #'char-code
                      "00000%nSc0"))
         "z85 0 and 0xFFFFFFFF")
  (check (equalp (decode-z85 (encode-z85 v0)) v0) "z85 boundary roundtrip")
  (let ((bad (map '(simple-array (unsigned-byte 8) (*)) #'char-code
                  "0000000000000000000000000000000000000000########################################")))
    (multiple-value-bind (dec ok) (decode-octets :z85 bad)
      (declare (ignore dec))
      (check (not ok) "z85 SIMD overflow rejected"))))

;;; 3) Fuzz all new SIMD decoders against portable decoders on wrapped/damaged text.
(when (eq (resolve-implementation :auto) :avx512)
  (let ((state (sb-ext:seed-random-state 9999))
        (odd '(10 10 10 61 48 49 70 102 35 32 0 13 127 128 255)))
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
      (dolist (encoding '(:base32 :base32hex :base16 :base2msbf :base2lsbf :z85 :base58))
        (dotimes (k 400)
          (let* ((raw-len (random (case (mod k 4) (0 40) (1 200) (2 800) (t 3000))
                                  state))
                 (len (if (eq encoding :z85) (logandc2 raw-len 3) raw-len))
                 (data (random-bytes len state))
                 (text (funcall (encoder-for encoding) data))
                 (width (nth (random 10 state) '(1 4 7 40 41 64 65 76 77 1000)))
                 (wrapped (first (multiple-value-list (reference-wrap text width 0)))))
            (when (and (plusp (length wrapped)) (zerop (mod k 3)))
              (dotimes (hits (random 3 state))
                (let ((pos (random (length wrapped) state)))
                  (setf (aref wrapped pos)
                        (nth (random (length odd) state) odd)))))
            (dolist (ignore '(nil t))
              (multiple-value-bind (same a b ok-a ok-b)
                  (decode-both encoding wrapped ignore)
                (check same
                       "vector decoder differs: ~(~a~) width=~d length=~d ~
                        ignore=~a portable ~a/~d vector ~a/~d"
                       encoding width (length wrapped) ignore ok-a (length a) ok-b
                       (length b))))))))))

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

;;; Base58 against an exact bignum reference and round-trip decode across splits.
(defun ref-encode-base58 (input)
  (let* ((n (length input))
         (zeros (or (position-if-not #'zerop input) n)))
    (if (= zeros n)
        (make-array n :element-type '(unsigned-byte 8)
                      :initial-element (char-code #\1))
        (let ((val 0)
              (digits '()))
          (loop for i from zeros below n
                do (setf val (+ (ash val 8) (aref input i))))
          (loop while (plusp val)
                do (multiple-value-bind (q r) (floor val 58)
                     (push (aref +base58-alphabet-bytes+ r) digits)
                     (setf val q)))
          (let ((out (make-array (+ zeros (length digits))
                                 :element-type '(unsigned-byte 8)
                                 :initial-element (char-code #\1))))
            (loop for d in digits
                  for pos from zeros
                  do (setf (aref out pos) d))
            out)))))

(let ((state (sb-ext:seed-random-state 58)))
  (dolist (n '(0 1 8 64 116 117 118 233 234 235 468 469 470 3000))
    (dolist (zeros '(0 1 5))
      (let* ((input (concatenate '(simple-array (unsigned-byte 8) (*))
                                 (make-list zeros :initial-element 0)
                                 (random-bytes n state)))
             (text (funcall (encoder-for :base58) input))
             (ref (ref-encode-base58 input)))
        (check (equalp text ref)
               "base58 MPN and reference differ: zeros=~d n=~d" zeros n)
        (check (equalp (decode-octets :base58 text) input)
               "base58 round trip zeros=~d n=~d" zeros n))))
  ;; Multi-Toom/DC size round-trip (portable vs SIMD decode).
  (let* ((big (random-bytes 20000 state))
         (text (encode-base58 big)))
    (check (equalp (let ((*simd-decode* nil)) (decode-octets :base58 text)) big)
           "base58 20KB portable decode")
    (check (equalp (let ((*simd-decode* t)) (decode-octets :base58 text)) big)
           "base58 20KB SIMD decode"))
  ;; Explicit mpn-div-qr-unnorm & mpn-lshift checks for cnt = 0 (bit 63 already set).
  (flet ((limbs->int (a n)
           (let ((v 0))
             (loop for i from (1- n) downto 0
                   do (setf v (logior (ash v 64) (aref a i))))
             v))
         (int->limbs (v a n)
           (dotimes (i n a)
             (setf (aref a i) (ldb (byte 64 (* 64 i)) v)))))
    (dolist (dn '(1 2 10 40))
      (let* ((nn (+ dn 35))
             (np (make-array (+ nn 2) :element-type '(unsigned-byte 64)
                                      :initial-element 0))
             (dp (make-array dn :element-type '(unsigned-byte 64)
                                :initial-element 0))
             (qp (make-array (+ nn 2) :element-type '(unsigned-byte 64)
                                      :initial-element 0))
             (sc (make-array (+ (* 16 nn) 512) :element-type '(unsigned-byte 64)
                                                :initial-element 0))
             (a 0)
             (b 0))
        (dotimes (i nn)
          (let ((l (random (ash 1 64) state)))
            (setf (aref np i) l a (logior a (ash l (* 64 i))))))
        (dotimes (i dn)
          (let ((l (if (= i (1- dn))
                       (logior (ash 1 63) (random (ash 1 63) state))
                       (random (ash 1 64) state))))
            (setf (aref dp i) l b (logior b (ash l (* 64 i))))))
        (int->limbs a np nn)
        (multiple-value-bind (qn rn)
            (mpn-div-qr-unnorm qp 0 np 0 nn dp 0
                               (if (= dn 1)
                                   (mpn-invert-limb (aref dp 0))
                                   (mpn-invert-pi1 (aref dp (1- dn))
                                                   (aref dp (- dn 2))))
                               dn sc 0)
          (multiple-value-bind (eq er) (floor a b)
            (check (= (limbs->int qp qn) eq) "mpn-div cnt=0 q dn=~d" dn)
            (check (= (limbs->int np rn) er) "mpn-div cnt=0 r dn=~d" dn))))
    ;; Adversarial Burnikel-Ziegler carry / double-borrow stress cases:
    ;; top dp_hi near 2^63 while lower dp_lo limbs are all #xFF..FF, and np
    ;; near D*B^k so sub-calls overflow into qh=1 / q0h=1 / cy=1 with b=2.
    (dolist (spec '((17 . 17) (32 . 32) (33 . 33) (40 . 25) (64 . 37) (75 . 50)))
      (let* ((dn (car spec))
             (qn-target (cdr spec))
             (nn (+ dn qn-target))
             (np (make-array (+ nn 2) :element-type '(unsigned-byte 64)
                                      :initial-element 0))
             (dp (make-array dn :element-type '(unsigned-byte 64)
                                :initial-element 0))
             (qp (make-array (+ nn 2) :element-type '(unsigned-byte 64)
                                      :initial-element 0))
             (sc (make-array (+ (* 16 nn) 512) :element-type '(unsigned-byte 64)
                                                :initial-element 0))
             (split (floor dn 2)))
        (dotimes (i dn)
          (setf (aref dp i)
                (cond ((= i (1- dn)) (ash 1 63))
                      ((< i split) #xFFFFFFFFFFFFFFFF)
                      (t 0))))
        (let ((b (limbs->int dp dn)))
          (dolist (mode '(0 1 2 3))
            (dotimes (i nn)
              (setf (aref np i)
                    (case mode
                      (0 (if (= i (1- nn)) (logior (ash 1 62) #x123) #xFFFFFFFFFFFFFFFF))
                      (1 (if (= i (1- nn)) (ash 1 63) #xFFFFFFFFFFFFFFFE))
                      (2 (if (>= i (- nn split)) 0 #xFFFFFFFFFFFFFFFF))
                      (t (if (= i (1- nn)) #x7FFFFFFFFFFFFFFF
                             (logior #x8000000000000000 (random (ash 1 63) state)))))))
            (let ((a (limbs->int np nn)))
              (multiple-value-bind (qn rn)
                  (mpn-div-qr-unnorm qp 0 np 0 nn dp 0
                                     (mpn-invert-pi1 (aref dp (1- dn))
                                                     (aref dp (- dn 2)))
                                     dn sc 0)
                (multiple-value-bind (eq er) (floor a b)
                  (check (= (limbs->int qp qn) eq)
                         "mpn-div adv q spec=~a mode=~d" spec mode)
                  (check (= (limbs->int np rn) er)
                         "mpn-div adv r spec=~a mode=~d" spec mode)))))))
    ;; mpn-invertappr & mpn-mu-div-qr checks (normal, skew, and boundary).
    (dolist (spec '((200 . 192) (450 . 225) (600 . 300) (700 . 120) (1100 . 500)))
      (let* ((dn (car spec))
             (qn-target (cdr spec))
             (nn (+ dn qn-target))
             (np (make-array nn :element-type '(unsigned-byte 64) :initial-element 0))
             (np-dc (make-array nn :element-type '(unsigned-byte 64) :initial-element 0))
             (dp (make-array dn :element-type '(unsigned-byte 64) :initial-element 0))
             (qp1 (make-array (1+ qn-target) :element-type '(unsigned-byte 64) :initial-element 0))
             (qp2 (make-array (1+ qn-target) :element-type '(unsigned-byte 64) :initial-element 0))
             (rp (make-array dn :element-type '(unsigned-byte 64) :initial-element 0))
             (sc (make-array (+ (* 16 nn) 1024) :element-type '(unsigned-byte 64)
                                                :initial-element 0)))
        (dotimes (i nn) (setf (aref np i) (random (ash 1 64) state)))
        (dotimes (i dn) (setf (aref dp i) (random (ash 1 64) state)))
        (setf (aref dp (1- dn)) (logior (ash 1 63) (aref dp (1- dn))))
        (replace np-dc np)
        (let* ((dinv (basenc.api::mpn-invert-pi1 (aref dp (1- dn)) (aref dp (- dn 2))))
               (qh1 (basenc.api::mpn-dcpi1-div-qr qp1 0 np-dc 0 nn dp 0 dn dinv sc 0))
               (qh2 (basenc.api::mpn-mu-div-qr qp2 0 rp 0 np 0 nn dp 0 dn sc 0)))
          (setf (aref qp1 qn-target) qh1
                (aref qp2 qn-target) qh2)
          (check (equalp qp1 qp2) "mpn-mu-div-qr quotient ~a" spec)
          (check (equalp (subseq np-dc 0 dn) rp) "mpn-mu-div-qr remainder ~a" spec))))
    #+(and avx512ifma avx512vbmi avx512dq)
    (when (and basenc.api::+has-avx512ifma+ basenc.api::+has-avx512dq+
               (eq basenc.api::+best-implementation+ :avx512))
      (dolist (pair '((384 384) (768 512) (1024 1024) (2048 1500)))
        (destructuring-bind (an bn) pair
          (let* ((a (make-array an :element-type '(unsigned-byte 64)))
                 (b (make-array bn :element-type '(unsigned-byte 64)))
                 (r1 (make-array (+ an bn) :element-type '(unsigned-byte 64) :initial-element 0))
                 (r2 (make-array (+ an bn) :element-type '(unsigned-byte 64) :initial-element 0))
                 (sc (make-array (+ (* 16 an) 4096) :element-type '(unsigned-byte 64) :initial-element 0)))
            (dotimes (i an) (setf (aref a i) (random (ash 1 64) state)))
            (dotimes (i bn) (setf (aref b i) (random (ash 1 64) state)))
            (basenc.api::mpn-toom33-mul r1 0 a 0 an b 0 bn sc 0)
            (basenc.api::mpn-mul-ntt r2 0 a 0 an b 0 bn sc 0)
            (check (equalp r1 r2) "mpn-mul-ntt exact ~a x ~a" an bn)))))
    ;; Large base58 roundtrip exercising mu_div_qr + pow58 cached inverse + NTT.
    (dolist (sz '(65536 131072))
      (let* ((big (random-bytes sz state))
             (enc (encode-base58 big))
             (dec (decode-octets :base58 enc)))
        (check (equalp dec big) "base58 large roundtrip ~d B" sz)))))))

(format t "~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (zerop *failures*) 0 1))

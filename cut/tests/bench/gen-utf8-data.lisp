;;;; cut/tests/bench/gen-utf8-data.lisp -- generate 32 MiB UTF-8 and -w fixtures.

(defvar *here* (directory-namestring *load-truename*))
(defvar *data-dir* (merge-pathnames "data/" *here*))
(defconstant +size-32m+ (* 32 1024 1024))

(declaim (optimize (speed 3) (safety 1)))

(defstruct (rng (:copier nil))
  (state #x9e3779b97f4a7c15 :type (unsigned-byte 64)))

(declaim (inline next-u64 next-below))
(defun next-u64 (rng)
  (declare (type rng rng))
  (let ((x (rng-state rng)))
    (declare (type (unsigned-byte 64) x))
    (setf x (logxor x (ldb (byte 64 0) (ash x 13))))
    (setf x (logxor x (ash x -7)))
    (setf x (logxor x (ldb (byte 64 0) (ash x 17))))
    (setf (rng-state rng) x)
    x))

(defun next-below (rng n)
  (declare (type rng rng) (type (unsigned-byte 32) n))
  (mod (the (unsigned-byte 32) (ldb (byte 32 0) (next-u64 rng))) n))

(defun u8 (&rest bytes)
  (make-array (length bytes) :element-type '(unsigned-byte 8)
                             :initial-contents bytes))

(defun write-fixture (name target-bytes line-fn)
  (let ((path (merge-pathnames name *data-dir*))
        (buf (make-array (* 1024 1024) :element-type '(unsigned-byte 8)))
        (fill 0)
        (written 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) buf)
             (type fixnum fill written target-bytes))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede
                              :element-type '(unsigned-byte 8))
      (labels ((flush ()
               (when (plusp fill)
                 (write-sequence buf out :end fill)
                 (incf written fill)
                 (setf fill 0)))
             (emit (bytes)
               (declare (type (simple-array (unsigned-byte 8) (*)) bytes))
               (let ((n (length bytes)))
                 (when (> (+ fill n) (length buf))
                   (flush))
                 (replace buf bytes :start1 fill)
                 (incf fill n)))
             (emit-byte (b)
               (declare (type (unsigned-byte 8) b))
               (when (= fill (length buf))
                 (flush))
               (setf (aref buf fill) b)
               (incf fill)))
        (loop while (< (+ written fill) target-bytes)
              do (funcall line-fn #'emit #'emit-byte))
        (flush)))
    (format t "wrote ~a (~:d bytes)~%" path written)))

(defun gen-ws ()
  (let ((rng (make-rng :state 101))
        (blanks (vector (u8 32) (u8 32 32) (u8 9) (u8 32 9 32)))
        (words (vector (u8 97 108 112 104 97)        ; alpha
                       (u8 98 101 116 97 49 50)      ; beta12
                       (u8 103 97 109 109 97 51)     ; gamma3
                       (u8 100 101 108 116 97)       ; delta
                       (u8 111 109 101 103 97 57 57) ; omega99
                       (u8 120 121 122))))           ; xyz
    (write-fixture "ws-32m.txt" +size-32m+
      (lambda (emit emit-byte)
        (when (zerop (next-below rng 2))
          (funcall emit (svref blanks (next-below rng 4))))
        (let ((nfields (+ 6 (next-below rng 4))))
          (dotimes (i nfields)
            (when (plusp i)
              (funcall emit (svref blanks (next-below rng 4))))
            (funcall emit (svref words (next-below rng 6)))))
        (when (zerop (next-below rng 2))
          (funcall emit (svref blanks (next-below rng 4))))
        (funcall emit-byte 10)))))

(defun gen-utf8 ()
  ;; Mix of 1-byte ASCII (~55%), 2-byte å/ä/ö/é (~25%), 3-byte 中 (~12%), 4-byte 😀 (~8%)
  (let ((rng (make-rng :state 202))
        (tokens (vector (u8 97) (u8 98) (u8 99) (u8 100) (u8 101) (u8 102)
                        (u8 103) (u8 104) (u8 105) (u8 106) (u8 48) (u8 49)
                        (u8 50) (u8 32)
                        (u8 #xc3 #xa5) (u8 #xc3 #xa4) (u8 #xc3 #xb6) (u8 #xc3 #xa9)
                        (u8 #xc3 #xa5) (u8 #xc3 #xa4)
                        (u8 #xe4 #xb8 #xad) (u8 #xe4 #xb8 #xad) (u8 #xe2 #x80 #x94)
                        (u8 #xf0 #x9f #x98 #x80) (u8 #xf0 #x9f #x98 #x80))))
    (write-fixture "utf8-32m.txt" +size-32m+
      (lambda (emit emit-byte)
        (let ((nchars (+ 45 (next-below rng 25))))
          (dotimes (_ nchars)
            (funcall emit (svref tokens (next-below rng (length tokens))))))
        (funcall emit-byte 10)))))

(defun gen-utf8-delim ()
  ;; 8 fields delimited by 3-byte UTF-8 em-dash (U+2014), 2% undelimited lines
  (let ((rng (make-rng :state 303))
        (delim (u8 #xe2 #x80 #x94))
        (fields (vector (u8 102 105 101 108 100 49)              ; field1
                        (u8 #xc3 #xa5 #xc3 #xa4 #xc3 #xb6 49 50) ; åäö12
                        (u8 97 98 99 100 101 102 103 104)        ; abcdefgh
                        (u8 #xe4 #xb8 #xad #xe4 #xb8 #xad 57)    ; 中中9
                        (u8 118 97 108 95 #xc3 #xa9 52 50)       ; val_é42
                        (u8 #xf0 #x9f #x98 #x80 111 107))))      ; 😀ok
    (write-fixture "utf8-delim-32m.txt" +size-32m+
      (lambda (emit emit-byte)
        (if (zerop (next-below rng 50))
            (dotimes (_ 4) (funcall emit (svref fields (next-below rng 6))))
            (dotimes (i 8)
              (when (plusp i) (funcall emit delim))
              (funcall emit (svref fields (next-below rng 6)))))
        (funcall emit-byte 10)))))

(defun gen-utf8-ws ()
  ;; Unicode blanks (U+3000, U+2003) + ASCII space/tab; U+00A0 inside tokens (non-blank in glibc)
  (let ((rng (make-rng :state 404))
        (blanks (vector (u8 32)
                        (u8 9)
                        (u8 #xe3 #x80 #x80)           ; U+3000 ideographic space
                        (u8 #xe2 #x80 #x83)           ; U+2003 em space
                        (u8 32 #xe3 #x80 #x80 9)))
        (words (vector (u8 97 #xc2 #xa0 98 99)        ; a<NBSP>bc
                       (u8 #xc3 #xa5 #xc3 #xa4 49 50) ; åä12
                       (u8 107 101 121 51 52)         ; key34
                       (u8 #xe4 #xb8 #xad 118 97 108) ; 中val
                       (u8 120 121 #xc2 #xa0 122)     ; xy<NBSP>z
                       (u8 116 111 107 101 110))))    ; token
    (write-fixture "utf8-ws-32m.txt" +size-32m+
      (lambda (emit emit-byte)
        (when (zerop (next-below rng 2))
          (funcall emit (svref blanks (next-below rng 5))))
        (let ((nfields (+ 6 (next-below rng 3))))
          (dotimes (i nfields)
            (when (plusp i)
              (funcall emit (svref blanks (next-below rng 5))))
            (funcall emit (svref words (next-below rng 6)))))
        (when (zerop (next-below rng 2))
          (funcall emit (svref blanks (next-below rng 5))))
        (funcall emit-byte 10)))))

(compile 'write-fixture)
(compile 'gen-ws)
(compile 'gen-utf8)
(compile 'gen-utf8-delim)
(compile 'gen-utf8-ws)

(gen-ws)
(gen-utf8)
(gen-utf8-delim)
(gen-utf8-ws)

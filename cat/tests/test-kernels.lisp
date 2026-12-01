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

(defun ref-cat (bytes &key number nonblank squeeze ends vmode tabs)
  "Reference model.  BYTES is the whole concatenated input."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t
                         :fill-pointer 0))
        (nls 0) (line 0) (len (length bytes))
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

(defun run-tests (&key (rounds 200) (max-len 400) (seed 1))
  (let ((*random-state* (sb-ext:seed-random-state seed))
        (failures 0)
        (cases 0))
    (dolist (impl (cat::available-implementations))
      (format t "~&kernel ~(~a~): " impl)
      (dolist (flags (flag-combos))
        (dotimes (r rounds)
          (let* ((input
                  (random-input (if (zerop (mod r 20)) (* 4 max-len) max-len)))
                 (expected (apply #'ref-cat input flags))
                 (bs (aref #(nil 1 2 3 5 63 64 65 100 1000) (random 10)))
                 (got (apply #'cat:format-octets input :implementation impl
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
    (format t "~&~:[ALL PASSED~;FAILED~] (~d cases, ~d failures)~%"
            (plusp failures) cases failures)
    (zerop failures)))

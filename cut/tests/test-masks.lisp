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

(defun check-masks (&optional (trials 3000))
  (loop repeat trials
        do (let* ((n (random 400))
                  (data (random-octets (max n 1) #(10 44 97 98)))
                  (words (ceiling n 64))
                  (nl (make-array (max words 1) :element-type '(unsigned-byte 64)
                                               :initial-element 0))
                  (dl (make-array (max words 1) :element-type '(unsigned-byte 64)
                                               :initial-element 0))
                  (rnl (make-array (max words 1) :element-type '(unsigned-byte 64)))
                  (rdl (make-array (max words 1) :element-type '(unsigned-byte 64))))
             (sb-sys:with-pinned-objects (data)
               (let ((sap (sb-sys:vector-sap data)))
                 (fill-masks sap n 10 44 nl dl)
                 (dotimes (w words)
                   (%scalar-word sap (* w 64) (min n (* (1+ w) 64)) 10 44
                                 rnl rdl w))))
             (unless (and (equalp nl rnl) (equalp dl rdl))
               (error "masks differ for n = ~d" n))))
  t)

(defun cut-bytes (plan data)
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
      (let ((buf (make-outbuf ofd)))
        ;; A small buffer makes the walk stop for room, and grow it, often.
        (setf (outbuf-size buf) (+ 64 (random 200)))
        (cut-fd plan ifd buf)
        (outbuf-flush buf))
      (sb-posix:close ifd)
      (sb-posix:close ofd))
    (prog1 (with-open-file (s out :element-type '(unsigned-byte 8))
             (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
               (read-sequence v s)
               v))
      (delete-file in)
      (delete-file out))))

(defun check-scanner (&optional (trials 400))
  (loop repeat trials
        do (let* ((data (random-octets (random 5000) #(10 44 44 97 98 99)))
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

(format t "width ~d: masks ~a, scanner ~a~%" (%simd-width)
        (check-masks) (check-scanner))

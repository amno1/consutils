;;; make-inputs.cl — Generate input files for cat/tests/test-gnu.sh.
;;; Usage: run-sbcl.sh --noinform --no-userinit --non-interactive --load make-inputs.cl -- OUT-DIR

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.cat-inputs
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.cat-inputs)

(defun repeat-bytes (octets count)
  (let* ((chunk (bytes octets))
         (len (length chunk))
         (out (make-array (* len count) :element-type '(unsigned-byte 8))))
    (dotimes (i count out)
      (replace out chunk :start1 (* i len)))))

(defun all-bytes-vector (&optional (repeats 1) (tail nil))
  (let* ((tail-vec (if tail (bytes tail) #()))
         (out (make-array (+ (* 256 repeats) (length tail-vec))
                          :element-type '(unsigned-byte 8))))
    (dotimes (r repeats)
      (dotimes (b 256)
        (setf (aref out (+ (* r 256) b)) b)))
    (replace out tail-vec :start1 (* 256 repeats))
    out))

(defun make-char-repeat (ch count &optional tail)
  (let* ((tail-vec (if tail (bytes tail) #()))
         (code (char-code ch))
         (out (make-array (+ count (length tail-vec))
                          :element-type '(unsigned-byte 8)
                          :initial-element code)))
    (replace out tail-vec :start1 count)
    out))

(defun generate-inputs (out)
  (let ((rng (make-rng 12345))
        (fixed
          (list
           (cons "empty" #())
           (cons "nl" (bytes #\Newline))
           (cons "nl3" (bytes (make-string 3 :initial-element #\Newline)))
           (cons "nl3x" (bytes (format nil "~%~%~%x")))
           (cons "a" (bytes "a"))
           (cons "a-nl" (bytes (format nil "a~%")))
           (cons "cr" (bytes #\Return))
           (cons "a-cr" (bytes (format nil "a~C" #\Return)))
           (cons "a-crlf" (bytes (format nil "a~C~%" #\Return)))
           (cons "crlf2" (repeat-bytes (format nil "~C~%" #\Return) 2))
           (cons "crcrlf" (bytes (format nil "~C~C~%" #\Return #\Return)))
           (cons "mixed" (bytes (format nil "one~C~%two~C~%~C~%~C~%~C~%three~C"
                                        #\Return #\Return #\Return #\Return #\Return #\Return)))
           (cons "blank-runs" (bytes (format nil "a~%~%~%b~%~%~%~%~%c~%~%d")))
           (cons "tabs" (bytes (format nil "~C~Cx~C~%~C~%"
                                       #\Tab #\Tab #\Tab #\Tab)))
           (cons "ctrl" (all-bytes-vector 1))
           (cons "ctrl-nl" (all-bytes-vector 3 #\Newline))
           (cons "high" (bytes #x80 #x9f #xa0 #xfe #xff " caf" #xc3 #xa9 #\Newline))
           (cons "dos" (repeat-bytes (format nil "line~C~%" #\Return) 200))
           (cons "longline" (bytes (make-char-repeat #\x 5000 #\Newline)
                                   (make-char-repeat #\y 70 #\Newline)))
           (cons "exact64" (make-char-repeat #\a 63 #\Newline))
           (cons "exact64b" (make-char-repeat #\a 64))
           (cons "exact128" (repeat-bytes (make-char-repeat #\b 127 #\Newline) 3))
           (cons "million" (repeat-bytes (format nil "The quick brown fox jumps over the lazy dog~%")
                                         25000)))))
    (dolist (entry fixed)
      (write-bytes-file (path-join out (car entry)) (cdr entry)))

    (let* ((all256 (coerce (loop for b below 256 collect b) 'vector))
           (palettes
             (vector
              all256
              (concatenate 'vector
                           #(10 10 10 13 13 9 9 0 1 31 32 126 127 128 159 160 254 255)
                           (bytes "abc xyz"))
              (bytes 10 10 10 "abcd ")
              #(10 13 10 13 10 13 10 13 97)
              (bytes 10 (make-char-repeat #\a 40))))
           (sizes #(1 2 3 5 63 64 65 127 129 500 4096 10000 70000)))
      (dotimes (i 40)
        (let* ((pal (aref palettes (mod i (length palettes))))
               (n (rng-choice rng sizes))
               (data (make-array n :element-type '(unsigned-byte 8))))
          (dotimes (j n)
            (setf (aref data j) (rng-choice rng pal)))
          (write-bytes-file (path-join out (format nil "rand~2,'0d" i)) data))))

    (let ((big (make-array 0 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0))
          (target (* 6 1024 1024))
          (print-bytes (bytes "abcdefghij klmnop"))
          (ctrl-bytes #(0 1 9 13 27 127 200 255))
          (nl-counts #(1 1 1 2 3)))
      (loop while (< (length big) target)
            do (dotimes (step 1000)
                 (let ((r (rng-float rng)))
                   (cond
                     ((< r 0.5d0)
                      (dotimes (k (rng-range rng 0 90))
                        (vector-push-extend (rng-choice rng print-bytes) big)))
                     ((< r 0.6d0)
                      (dotimes (k (rng-range rng 1 6))
                        (vector-push-extend (rng-choice rng ctrl-bytes) big)))))
                 (dotimes (k (rng-choice rng nl-counts))
                   (vector-push-extend 10 big))))
      (write-bytes-file (path-join out "big")
                        (coerce big '(simple-array (unsigned-byte 8) (*)))))))

(let ((out (first (cli-positional-args))))
  (unless out
    (format *error-output* "Usage: make-inputs.cl OUT-DIR~%")
    (sb-ext:exit :code 1))
  (generate-inputs out))

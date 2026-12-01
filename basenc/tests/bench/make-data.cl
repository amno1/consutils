;;; make-data.cl — Generate deterministic random inputs for basenc 3x3 benchmarks.
;;; Usage: run-sbcl.sh --noinform --no-userinit --non-interactive --load make-data.cl -- DATA-DIR

(require :asdf)
(load (merge-pathnames "../../../tests/common/gnu-test.cl" *load-truename*))
(asdf:load-asd (merge-pathnames "../../basenc.asd" *load-truename*))
(asdf:load-system :basenc/api :verbose nil)

(defpackage #:consutils.bench.basenc-data
  (:use #:cl #:consutils.gnu-test))

(in-package #:consutils.bench.basenc-data)

(defun fill-random-bytes (n seed)
  (let ((rng (make-rng seed))
        (buf (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n buf)
      (setf (aref buf i) (rng-int rng 256)))))

(defun wrap-lines (octets width)
  (let* ((len (length octets))
         (lines (ceiling (max 1 len) width))
         (out (make-array (+ len lines) :element-type '(unsigned-byte 8)))
         (pos 0))
    (loop for i from 0 below len by width
          for chunk = (min width (- len i))
          do (replace out octets :start1 pos :start2 i :end2 (+ i chunk))
             (incf pos chunk)
             (setf (aref out pos) 10)
             (incf pos))
    (if (= pos (length out)) out (subseq out 0 pos))))

(let ((data-dir (first (cli-positional-args))))
  (unless data-dir
    (format *error-output* "Usage: make-data.cl DATA-DIR~%")
    (sb-ext:exit :code 1))
  (write-bytes-file (path-join data-dir "random-1m.bin")
                    (fill-random-bytes (ash 1 20) 42))
  (write-bytes-file (path-join data-dir "random-64m.bin")
                    (fill-random-bytes (ash 64 20) 42))
  (let* ((raw (fill-random-bytes (ash 16 20) 43))
         (encoded (basenc.api:encode-base64 raw)))
    (write-bytes-file (path-join data-dir "random-16m.b64nw") encoded)
    (write-bytes-file (path-join data-dir "random-16m.b64")
                      (wrap-lines encoded 76))))

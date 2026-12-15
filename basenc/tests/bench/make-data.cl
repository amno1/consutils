;;; make-data.cl — Generate deterministic random inputs for basenc 3x3 benchmarks.
;;; Usage: run-sbcl.sh --noinform --no-userinit --non-interactive --load make-data.cl -- DATA-DIR

(require :asdf)
(load (merge-pathnames "../../../../conslib/tests/gnu-test.cl" *load-truename*))
(asdf:load-asd (merge-pathnames "../../basenc.asd" *load-truename*))
(asdf:load-system :basenc/api :verbose nil)

(defpackage #:consutils.bench.basenc-data
  (:use #:cl #:conslib.gnu-test))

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

(defun write-pair (data-dir stem encoded)
  (write-bytes-file (path-join data-dir (concatenate 'string stem "nw")) encoded)
  (write-bytes-file (path-join data-dir stem) (wrap-lines encoded 76)))

(let ((data-dir (first (cli-positional-args))))
  (unless data-dir
    (format *error-output* "Usage: make-data.cl DATA-DIR~%")
    (sb-ext:exit :code 1))
  (write-bytes-file (path-join data-dir "random-1m.bin")
                    (fill-random-bytes (ash 1 20) 42))
  (write-bytes-file (path-join data-dir "random-16m.bin")
                    (fill-random-bytes (ash 16 20) 42))
  (write-bytes-file (path-join data-dir "random-64m.bin")
                    (fill-random-bytes (ash 64 20) 42))
  (let ((raw64k (fill-random-bytes (ash 64 10) 44)))
    (write-bytes-file (path-join data-dir "random-64k.bin") raw64k)
    (write-pair data-dir "random-64k.b58" (basenc.api:encode-base58 raw64k)))
  (let ((raw8m (fill-random-bytes (ash 8 20) 45)))
    (write-pair data-dir "random-8m.b2" (basenc.api:encode-base2msbf raw8m))
    (write-pair data-dir "random-8m.b2l" (basenc.api:encode-base2lsbf raw8m)))
  (let ((raw16m (fill-random-bytes (ash 16 20) 43)))
    (write-pair data-dir "random-16m.b64" (basenc.api:encode-base64 raw16m))
    (write-pair data-dir "random-16m.b64u" (basenc.api:encode-base64url raw16m))
    (write-pair data-dir "random-16m.b32" (basenc.api:encode-base32 raw16m))
    (write-pair data-dir "random-16m.b32h" (basenc.api:encode-base32hex raw16m))
    (write-pair data-dir "random-16m.b16" (basenc.api:encode-base16 raw16m))
    (write-pair data-dir "random-16m.z85" (basenc.api:encode-z85 raw16m))))

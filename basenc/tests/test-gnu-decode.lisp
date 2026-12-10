;;; tests/test-gnu-decode.lisp -- DECODE-OCTETS against GNU basenc -d.
;;;
;;;   sbcl --non-interactive --load tests/test-gnu-decode.lisp
;;;
;;; Needs GNU basenc on the PATH (GNU_BASENC overrides). Encodes random data,
;;; damages the text in the ways people damage it (a changed, removed or added
;;; byte, padding in the wrong place, a cut, two texts glued together, line
;;; breaks, long input that fails in a late block), and compares what is written
;;; and the exit status of GNU basenc with those of our decoder, with and
;;; without --ignore-garbage. CASES=n sets the number of cases per encoding.

(require :asdf)
(asdf:load-asd
 (merge-pathnames "../basenc.asd"
                  (or *load-truename* *default-pathname-defaults*)))
(asdf:load-system :basenc/api)

(in-package :basenc.api)

(defvar *gnu* (or (sb-ext:posix-getenv "GNU_BASENC") "basenc"))
(defvar *cases* (parse-integer (or (sb-ext:posix-getenv "CASES") "400")))
(defvar *failures* 0)
(defvar *checks* 0)
(defvar *tmp* (format nil "/tmp/basenc-gnu-decode-~d.in" (sb-posix:getpid)))
(defvar *state* (sb-ext:seed-random-state 2026))

(defun write-file (bytes)
  (with-open-file (s *tmp* :direction :output :if-exists :supersede
                     :element-type '(unsigned-byte 8))
    (write-sequence bytes s)))

(defun gnu-decode (encoding bytes ignore-garbage)
  "(values output-bytes ok) of GNU basenc."
  (write-file bytes)
  (let* ((process (sb-ext:run-program
                   *gnu* (append (list (format nil "--~(~a~)" encoding) "-d")
                                 (when ignore-garbage '("-i")))
                   :search t :input *tmp* :output :stream :error nil
                   :wait nil :external-format :latin-1))
         (out (sb-ext:process-output process))
         (chars (make-array 0 :element-type '(unsigned-byte 8) :adjustable t
                            :fill-pointer 0)))
    (loop for c = (read-char out nil) while c
          do (vector-push-extend (char-code c) chars))
    (sb-ext:process-wait process)
    (multiple-value-prog1
        (values (coerce chars '(simple-array (unsigned-byte 8) (*)))
                (zerop (sb-ext:process-exit-code process)))
      (sb-ext:process-close process))))

(defun random-bytes (n)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (random 256 *state*)))))

(defun bytes (&rest parts)
  (let ((r (make-array 0 :element-type '(unsigned-byte 8) :adjustable t
                       :fill-pointer 0)))
    (dolist (p parts) (map nil (lambda (b) (vector-push-extend b r)) p))
    (coerce r '(simple-array (unsigned-byte 8) (*)))))

(defun wrap-text (text width)
  (let ((r '()))
    (loop for i from 0 below (length text) by width
          do (push (subseq text i (min (length text) (+ i width))) r)
             (push #(10) r))
    (apply #'bytes (nreverse r))))

(defparameter *odd-bytes*
  (concatenate 'vector (map 'vector #'char-code "=+/-_ \t\r*.:#aZ09@")
               #(0 10 10 13 127 128 200 255)))

(defun damage (text alphabet-bytes)
  (let* ((n (length text))
         (pos (if (zerop n) 0 (random n *state*))))
    (flet ((pick () (if (zerop (random 2 *state*))
                        (aref alphabet-bytes
                              (random (length alphabet-bytes) *state*))
                        (aref *odd-bytes*
                              (random (length *odd-bytes*) *state*)))))
      (case (random 12 *state*)
        (0 (if (zerop n) text
               (let ((c (copy-seq text))) (setf (aref c pos) (pick)) c)))
        (1
         (if (zerop n) text (bytes (subseq text 0 pos) (subseq text (1+ pos)))))
        (2 (bytes (subseq text 0 pos) (vector (pick)) (subseq text pos)))
        (3 (subseq text 0 pos))
        (4 (bytes text #(61)))
        (5 (bytes text #(61 61)))
        (6 (bytes text #(10)))
        (7 (wrap-text text (1+ (random 80 *state*))))
        (8 (bytes (subseq text 0 pos) #(61) (subseq text pos)))
        (9 (bytes text text))
        (10 (bytes text (subseq text 0 (min n (random 12 *state*)))))
        (t text)))))

(defun text-for (encoding data)
  (funcall (encoder-for encoding) data))

(defun check-case (encoding input)
  (dolist (ignore '(nil t))
    (multiple-value-bind (gnu-out gnu-ok) (gnu-decode encoding input ignore)
      ;; Small blocks, which puts the boundaries of the stream decoder in the
      ;; way, and the default, which is the direct path for an array if not -i.
      (dolist (buffer-size '(1024 2048 4096 nil))
        (multiple-value-bind (our-out our-ok)
            (decode-octets encoding input :ignore-garbage ignore
                           :buffer-size buffer-size)
          (incf *checks*)
          (unless (and (eq gnu-ok our-ok) (equalp gnu-out our-out))
            (incf *failures*)
            (when (< *failures* 25)
              (format t
                      "~&FAIL ~(~a~)~:[~; -i~] ~:[direct/default~;buffer ~
                       ~:*~d~] input ~s~%     gnu ~:[invalid~;ok~] ~s~%    ~
                       ours ~:[invalid~;ok~] ~s~%"
                      encoding ignore buffer-size
                      (if (< (length input) 90) (map 'string #'code-char input)
                          (length input))
                      gnu-ok
                      (if (< (length gnu-out) 40) gnu-out (length gnu-out))
                      our-ok (if (< (length our-out) 40) our-out
                                 (length our-out))))))))))

(dolist (encoding +all-encodings+)
  (let ((alphabet (ecase encoding
                    (:base64 +base64-alphabet-bytes+)
                    (:base64url +base64url-alphabet-bytes+)
                    (:base32 +base32-alphabet-bytes+)
                    (:base32hex +base32hex-alphabet-bytes+)
                    (:base16 +base16-alphabet-bytes+)
                    (:z85 +z85-alphabet-bytes+)
                    (:base58 +base58-alphabet-bytes+)
                    ((:base2msbf :base2lsbf)
                     (map '(vector (unsigned-byte 8)) #'char-code "01"))))
        (before *failures*))
    (dotimes (k *cases*)
      (let*
          ((size (case (mod k 5) (0 (random 4 *state*)) (1 (random 20 *state*))
                       (2 (random 200 *state*)) (3 (random 2000 *state*))
                       (t (random 12000 *state*))))
           (size (if (eq encoding :z85) (* 4 (floor size 4)) size))
           (data (random-bytes size))
           (text (text-for encoding data)))
        ;; the clean text, then the damaged
        (check-case encoding text)
        (check-case encoding (damage text alphabet))
        (when (zerop (mod k 4))
          (check-case encoding (damage (damage text alphabet) alphabet)))))
    ;; Long input that goes wrong deep inside, and wrapped as `base64 -w 76'
    ;; does.
    (dolist (size '(30000 100000))
      (let* ((size (if (eq encoding :z85) (* 4 (floor size 4)) size))
             (text (wrap-text (text-for encoding (random-bytes size)) 76))
             (bad (copy-seq text)))
        (check-case encoding text)
        (dolist (at (list 5599 5600 5601 11200 (floor (length text) 2)
                          (- (length text) 3)))
          (when (< at (length bad))
            (let ((c (copy-seq text)))
              (setf (aref c at) (if (member encoding '(:base64url)) 43 36))
              (check-case encoding c))))))
    (format t "~(~a~): ~d failures~%" encoding (- *failures* before))))

(ignore-errors (delete-file *tmp*))
(format t "~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (zerop *failures*) 0 1))

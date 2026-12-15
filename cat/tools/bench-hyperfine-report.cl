;;; bench-hyperfine-report.cl — Format hyperfine --export-json output as Markdown.
;;; Usage:
;;;   run-sbcl.sh --noinform --no-userinit --non-interactive --load bench-hyperfine-report.cl -- table JSON-PATH TITLE
;;;   run-sbcl.sh --noinform --no-userinit --non-interactive --load bench-hyperfine-report.cl -- kernels JSON-PATH

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.bench.hyperfine-report
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.bench.hyperfine-report)

;;; Minimal JSON reader for hyperfine --export-json files.
(defun parse-json-string (s idx)
  (incf idx) ; skip opening #\"
  (values
   (with-output-to-string (out)
     (loop for ch = (char s idx)
           do (incf idx)
              (cond
                ((char= ch #\") (return))
                ((char= ch #\\)
                 (let ((esc (char s idx)))
                   (incf idx)
                   (case esc
                     (#\" (write-char #\" out))
                     (#\\ (write-char #\\ out))
                     (#\/ (write-char #\/ out))
                     (#\b (write-char #\Backspace out))
                     (#\f (write-char #\Page out))
                     (#\n (write-char #\Newline out))
                     (#\r (write-char #\Return out))
                     (#\t (write-char #\Tab out))
                     (#\u (let ((code (parse-integer s :start idx :end (+ idx 4) :radix 16)))
                            (incf idx 4)
                            (write-char (code-char code) out)))
                     (t (write-char esc out)))))
                (t (write-char ch out)))))
   idx))

(defun skip-ws (s idx)
  (loop while (and (< idx (length s))
                   (member (char s idx) '(#\Space #\Tab #\Newline #\Return)))
        do (incf idx))
  idx)

(defun parse-json-value (s idx)
  (setf idx (skip-ws s idx))
  (let ((ch (char s idx)))
    (cond
      ((char= ch #\{)
       (let ((ht (make-hash-table :test #'equal)))
         (setf idx (skip-ws s (1+ idx)))
         (unless (char= (char s idx) #\})
           (loop
             (multiple-value-bind (k next) (parse-json-string s idx)
               (setf idx (skip-ws s next))
               (assert (char= (char s idx) #\:))
               (multiple-value-bind (v next2) (parse-json-value s (1+ idx))
                 (setf (gethash k ht) v)
                 (setf idx (skip-ws s next2))
                 (cond
                   ((char= (char s idx) #\,) (setf idx (skip-ws s (1+ idx))))
                   ((char= (char s idx) #\}) (return))
                   (t (error "Expected , or } at ~d" idx)))))))
         (values ht (1+ idx))))
      ((char= ch #\[)
       (let ((items nil))
         (setf idx (skip-ws s (1+ idx)))
         (unless (char= (char s idx) #\])
           (loop
             (multiple-value-bind (v next) (parse-json-value s idx)
               (push v items)
               (setf idx (skip-ws s next))
               (cond
                 ((char= (char s idx) #\,) (setf idx (skip-ws s (1+ idx))))
                 ((char= (char s idx) #\]) (return))
                 (t (error "Expected , or ] at ~d" idx))))))
         (values (nreverse items) (1+ idx))))
      ((char= ch #\") (parse-json-string s idx))
      ((and (<= (+ idx 4) (length s)) (string= s "true" :start1 idx :end1 (+ idx 4)))
       (values t (+ idx 4)))
      ((and (<= (+ idx 5) (length s)) (string= s "false" :start1 idx :end1 (+ idx 5)))
       (values nil (+ idx 5)))
      ((and (<= (+ idx 4) (length s)) (string= s "null" :start1 idx :end1 (+ idx 4)))
       (values nil (+ idx 4)))
      (t
       (let ((end (or (position-if (lambda (c)
                                     (member c '(#\Space #\Tab #\Newline #\Return #\, #\] #\})))
                                   s :start idx)
                      (length s)))
             (*read-default-float-format* 'double-float))
         (values (read-from-string (subseq s idx end)) end))))))

(defun load-hyperfine-results (path)
  (let* ((text (bytes->latin1 (read-bytes-file path)))
         (obj (parse-json-value text 0)))
    (gethash "results" obj)))

(defun ms-values (entry)
  (loop for m in (gethash "measurements" entry)
        for wc = (gethash "time_wall_clock" m)
        collect (* (float (gethash "value" wc) 1.0d0) 1000.0d0)))

(defun stat-ms (entry kind)
  (let ((vals (ms-values entry)))
    (ecase kind
      (:mean (/ (reduce #'+ vals) (length vals)))
      (:min (reduce #'min vals)))))

(defun entry-name (entry)
  (or (gethash "name" entry) (gethash "command" entry)))

(defun print-mode-table (json-path title)
  (let ((results (load-hyperfine-results json-path))
        (by-name (make-hash-table :test #'equal)))
    (dolist (r results)
      (setf (gethash (entry-name r) by-name) r))
    (format t "~%## ~a~%~%" title)
    (format t "| mode | GNU mean | ours mean | ours / GNU | GNU min | ours min |~%")
    (format t "|:---|---:|---:|---:|---:|---:|~%")
    (dolist (r results)
      (let ((n (entry-name r)))
        (when (starts-with-p n "gnu ")
          (let* ((mode (subseq n 4))
                 (o (gethash (concatenate 'string "ours " mode) by-name))
                 (gm (stat-ms r :mean))
                 (om (stat-ms o :mean)))
            (format t "| ~a | ~d ms | ~d ms | ~,2fx | ~d ms | ~d ms |~%"
                    mode (round gm) (round om) (/ gm om)
                    (round (stat-ms r :min)) (round (stat-ms o :min))))))))

(defun print-kernels-table (json-path)
  (let ((results (load-hyperfine-results json-path))
        (ms (make-hash-table :test #'equal)))
    (dolist (r results)
      (setf (gethash (gethash "name" r) ms) (stat-ms r :mean)))
    (format t "| mode | GNU | generic | avx2 | avx512 |~%")
    (format t "|:---|---:|---:|---:|---:|~%")
    (dolist (o '("-n" "-A" "-v"))
      (let ((g (gethash (concatenate 'string "gnu " o) ms)))
        (format t "| ~a | ~d ms | ~{~a~^ | ~} |~%"
                o (round g)
                (loop for k in '("generic" "avx2" "avx512")
                      for v = (gethash (format nil "~a ~a" k o) ms)
                      collect (format nil "~d ms (~,2fx)" (round v) (/ g v))))))))

(let ((args (cli-positional-args)))
  (cond
    ((and (string= (first args) "table") (= (length args) 3))
     (print-mode-table (second args) (third args)))
    ((and (string= (first args) "kernels") (= (length args) 2))
     (print-kernels-table (second args)))
    (t
     (format *error-output* "Usage: bench-hyperfine-report.cl table|kernels JSON [TITLE]~%")
     (sb-ext:exit :code 1))))

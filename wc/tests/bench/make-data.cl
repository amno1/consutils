;;;; wc/tests/bench/make-data.cl -- Generate natural-size correctness corpora
;;;; and >=64 MiB UTF-8 benchmark files in DATA-DIR using pure Common Lisp.
;;;;
;;;; Usage:
;;;;   run-sbcl.sh --noinform --no-userinit --non-interactive \
;;;;       --load make-data.cl -- DATA-DIR [TARGET-BYTES]

(defparameter *here* (directory-namestring *load-truename*))
(defparameter *wc-dir* (truename (merge-pathnames "../../" *here*)))
(defparameter *src-data* (merge-pathnames "data/" *wc-dir*))
(defparameter *src-tests* (merge-pathnames "tests/" *wc-dir*))
(defparameter *default-target* (* 64 1024 1024))

(defun slurp-bytes (path &optional (external-format :default) text-p)
  "Read PATH cleanly; if TEXT-P is true, read characters under EXTERNAL-FORMAT."
  (if text-p
      (with-open-file (s path :direction :input :external-format external-format)
        (let ((buf (make-string 8192)))
          (with-output-to-string (out)
            (loop for n = (read-sequence buf s)
                  while (plusp n)
                  do (write-string buf out :end n)))))
      (with-open-file (s path :direction :input :element-type '(unsigned-byte 8))
        (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
          (read-sequence v s)
          v))))

(defun ensure-trailing-lf (bytes)
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes))
  (let ((n (length bytes)))
    (if (and (plusp n) (/= (aref bytes (1- n)) 10))
        (let ((out (make-array (1+ n) :element-type '(unsigned-byte 8))))
          (replace out bytes)
          (setf (aref out n) 10)
          out)
        bytes)))

(defun read-nl-bytes (path)
  (ensure-trailing-lf (slurp-bytes path)))

(defun ensure-dir-pathname (dir)
  (let ((s (namestring dir)))
    (pathname (if (and (plusp (length s)) (char= (char s (1- (length s))) #\/))
                  s
                  (concatenate 'string s "/")))))

(defun write-bytes-file (dir name bytes)
  (let ((path (merge-pathnames name (ensure-dir-pathname dir))))
    (ensure-directories-exist path)
    (with-open-file (s path :direction :output
                            :element-type '(unsigned-byte 8)
                            :if-exists :supersede)
      (write-sequence bytes s))
    path))

(defun concat-bytes (&rest chunks)
  (let* ((total (reduce #'+ chunks :key #'length))
         (out (make-array total :element-type '(unsigned-byte 8)))
         (pos 0))
    (dolist (c chunks out)
      (replace out c :start1 pos)
      (incf pos (length c)))))

(defun repeat-to-size (chunk min-bytes)
  (let ((len (length chunk)))
    (if (>= len min-bytes)
        chunk
        (let* ((reps (ceiling min-bytes len))
               (out (make-array (* reps len) :element-type '(unsigned-byte 8))))
          (dotimes (i reps out)
            (replace out chunk :start1 (* i len)))))))

(defun decode-xml-entity (text start end)
  "Decode XML entity at START..END (without & and ;) in TEXT."
  (let ((name (subseq text start end)))
    (cond
      ((string= name "amp") #\&)
      ((string= name "lt") #\<)
      ((string= name "gt") #\>)
      ((string= name "quot") #\")
      ((string= name "apos") #\')
      ((and (>= (length name) 2) (char= (char name 0) #\#))
       (let ((code (if (member (char name 1) '(#\x #\X))
                       (parse-integer name :start 2 :radix 16)
                       (parse-integer name :start 1 :radix 10))))
         (code-char code)))
      (t nil))))

(defun extract-udhr-xml (path)
  "Extract plain text and :CYRL-P from a UDHR XML file."
  (let* ((xml (slurp-bytes path '(:utf-8 :newline :lf) t))
         (len (length xml))
         (cyrl-p (and (search "iso15924='Cyrl'" xml) t))
         (i 0)
         (saw-text nil))
    (values
     (with-output-to-string (out)
       (loop while (< i len) do
         (let ((ch (char xml i)))
           (cond
             ((char= ch #\<)
              (when saw-text
                (write-char #\Newline out)
                (setf saw-text nil))
              (cond
                ((and (<= (+ i 4) len) (string= xml "<!--" :start1 i :end1 (+ i 4)))
                 (let ((end (search "-->" xml :start2 (+ i 4))))
                   (setf i (if end (+ end 3) len))))
                (t
                 (let ((end (position #\> xml :start (1+ i))))
                   (setf i (if end (1+ end) len))))))
             ((char= ch #\&)
              (let ((semi (position #\; xml :start (1+ i)
                                            :end (min len (+ i 16)))))
                (if semi
                    (let ((decoded (decode-xml-entity xml (1+ i) semi)))
                      (if decoded
                          (progn (write-char decoded out)
                                 (setf saw-text t
                                       i (1+ semi)))
                          (progn (write-char ch out)
                                 (setf saw-text t)
                                 (incf i))))
                    (progn (write-char ch out)
                           (setf saw-text t)
                           (incf i)))))
             (t
              (write-char ch out)
              (setf saw-text t)
              (incf i)))))
       (write-char #\Newline out))
     cyrl-p)))

(defun ws-char-p (ch)
  (member ch '(#\Space #\Tab #\Newline #\Return #\Page #\Vt)))

(defun apply-french-typo (text)
  "Insert U+202F before ; ! ? and U+00A0 before : and inside « »."
  (let ((nnbsp (code-char #x202F))
        (nbsp (code-char #x00A0))
        (guil-l (code-char #x00AB))
        (guil-r (code-char #x00BB))
        (len (length text)))
    (with-output-to-string (out)
      (loop for i below len
            for ch = (char text i)
            for prev = (if (plusp i) (char text (1- i)) #\Space)
            do (cond
                 ((and (not (ws-char-p prev))
                       (member ch '(#\; #\! #\?)))
                  (write-char nnbsp out)
                  (write-char ch out))
                 ((and (not (ws-char-p prev)) (char= ch #\:))
                  (write-char nbsp out)
                  (write-char ch out))
                 ((char= ch guil-l)
                  (write-char ch out)
                  (write-char nbsp out))
                 ((char= ch guil-r)
                  (write-char nbsp out)
                  (write-char ch out))
                 (t (write-char ch out)))))))

(defun collect-udhr ()
  "Return (VALUES UDHR-ALL-BYTES CYRILLIC-BYTES)."
  (let* ((glob (merge-pathnames "udhr/data/udhr/udhr_*.xml" *src-data*))
         (paths (sort (directory glob) #'string< :key #'namestring))
         (all-parts '())
         (cyrl-parts '()))
    (dolist (p paths)
      (multiple-value-bind (txt cyrl-p) (extract-udhr-xml p)
        (push txt all-parts)
        (when cyrl-p (push txt cyrl-parts))))
    (values
     (sb-ext:string-to-octets (apply #'concatenate 'string (nreverse all-parts))
                              :external-format :utf-8)
     (sb-ext:string-to-octets (apply #'concatenate 'string (nreverse cyrl-parts))
                              :external-format :utf-8))))

(defun build-data (out-dir target-bytes)
  (let* ((plato-en (read-nl-bytes (merge-pathnames "plato.org" *src-tests*)))
         (plato-el (concat-bytes
                    (read-nl-bytes (merge-pathnames "pg39524.txt" *src-data*))
                    (read-nl-bytes (merge-pathnames "pg39530.txt" *src-data*))))
         (ell-poly (multiple-value-bind (txt cyrl-p)
                       (extract-udhr-xml
                        (merge-pathnames "udhr/data/udhr/udhr_ell_polytonic.xml"
                                         *src-data*))
                     (declare (ignore cyrl-p))
                     (sb-ext:string-to-octets txt :external-format :utf-8)))
         (hugo-fr (concat-bytes
                   (read-nl-bytes (merge-pathnames "pg17489.txt" *src-data*))
                   (read-nl-bytes (merge-pathnames "pg17518.txt" *src-data*))))
         (hugo-typo (sb-ext:string-to-octets
                     (apply-french-typo
                      (sb-ext:octets-to-string hugo-fr :external-format :utf-8))
                     :external-format :utf-8))
         (hongloumeng (read-nl-bytes (merge-pathnames "pg24264.txt" *src-data*)))
         (wagahai-jp (ensure-trailing-lf
                      (sb-ext:string-to-octets
                       (slurp-bytes (merge-pathnames "wagahaiwa_nekodearu.txt" *src-data*)
                                    '(:cp932 :newline :lf) t)
                       :external-format :utf-8)))
         (rashomon-jp (read-nl-bytes (merge-pathnames "pg1982.txt" *src-data*)))
         (emoji-test (read-nl-bytes (merge-pathnames "emoji-test.txt" *src-data*))))
    (multiple-value-bind (udhr-all cyrillic) (collect-udhr)
      (let* ((stress-all (concat-bytes udhr-all emoji-test))
             (natural `(("plato-en.txt"      ,plato-en)
                        ("plato-el.txt"      ,plato-el)
                        ("ell-polytonic.txt" ,ell-poly)
                        ("hugo-fr.txt"       ,hugo-fr)
                        ("hugo-fr-typo.txt"  ,hugo-typo)
                        ("cyrillic.txt"      ,cyrillic)
                        ("hongloumeng.txt"   ,hongloumeng)
                        ("wagahai-jp.txt"    ,wagahai-jp)
                        ("rashomon-jp.txt"   ,rashomon-jp)
                        ("udhr-all.txt"      ,udhr-all)
                        ("emoji-test.txt"    ,emoji-test)
                        ("stress-all.txt"    ,stress-all)))
             (bench `(("bench-plato-en-64m.txt"     ,plato-en)
                      ("bench-plato-el-64m.txt"     ,plato-el)
                      ("bench-ell-poly-64m.txt"     ,ell-poly)
                      ("bench-hugo-fr-typo-64m.txt" ,hugo-typo)
                      ("bench-cyrillic-64m.txt"     ,cyrillic)
                      ("bench-hongloumeng-64m.txt"  ,hongloumeng)
                      ("bench-wagahai-jp-64m.txt"   ,wagahai-jp)
                      ("bench-udhr-all-64m.txt"     ,udhr-all)
                      ("bench-emoji-64m.txt"        ,emoji-test)
                      ("bench-stress-all-64m.txt"   ,stress-all))))
        (dolist (pair natural)
          (write-bytes-file out-dir (first pair) (second pair)))
        (dolist (pair bench)
          (write-bytes-file out-dir (first pair)
                            (repeat-to-size (second pair) target-bytes)))
        (format t "Generated ~D natural corpora and ~D >=64MiB bench corpora in ~a~%"
                (length natural) (length bench) out-dir)))))

(let* ((sep (position "--" sb-ext:*posix-argv* :test #'string=))
       (args (if sep (subseq sb-ext:*posix-argv* (1+ sep)) (cdr sb-ext:*posix-argv*)))
       (out-dir (first args))
       (target (if (second args) (parse-integer (second args)) *default-target*)))
  (unless out-dir
    (format *error-output* "Usage: make-data.cl DATA-DIR [TARGET-BYTES]~%")
    (sb-ext:exit :code 1))
  (build-data out-dir target))

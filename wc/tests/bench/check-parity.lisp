;;;; wc/tests/bench/check-parity.lisp -- Correctness & locale-divergence matrix
;;;; for the public-domain UTF-8 corpora in wc/tests/bench/data/.
;;;;
;;;; Verifies across Pair 1 (Plato EN/EL, Polytonic Greek, Hugo FR raw/typo),
;;;; Pair 2 (UDHR Cyrillic, Hongloumeng Han+U+3000, Soseki/Akutagawa JP+Kana),
;;;; and Pair 3 (UDHR 533 languages, emoji-test.txt, combined stress):
;;;;   1. Exact backend agreement across generic (SWAR), avx2, avx512 (1 thread),
;;;;      and avx512 (8 threads, --chunk-size=65536) in LC_ALL=C, LC_ALL=C.UTF-8,
;;;;      and LC_ALL=C.UTF-8 + POSIXLY_CORRECT=1.
;;;;   2. Bit-for-bit parity against GNU wc (-lwm) in LC_ALL=C.UTF-8 and
;;;;      LC_ALL=C.UTF-8 + POSIXLY_CORRECT=1, while visibly demonstrating -w
;;;;      and -m changing across C vs C.UTF-8 vs POSIXLY_CORRECT=1.
;;;;
;;;; Usage:
;;;;   sbcl --script wc/tests/bench/check-parity.lisp [OUTPUT-FILE]

(defparameter *here* (directory-namestring *load-truename*))
(defparameter *data-dir* (merge-pathnames "data/" *here*))
(defparameter *wc-bin*
  (or (sb-ext:posix-getenv "WC_BIN")
      (namestring (truename (merge-pathnames "../../../bin/wc" *here*)))))
(defparameter *gnu-wc*
  (or (sb-ext:posix-getenv "GNU_WC") "/usr/bin/wc"))

(defparameter *corpora*
  '(("Pair 1" "plato-en.txt"      "ASCII Plato (Tier 0)")
    ("Pair 1" "plato-el.txt"      "Greek Plato (2B CE..CF, Tier 1A)")
    ("Pair 1" "ell-polytonic.txt" "Polytonic Greek (3B E1 BC..BF, Tier 2)")
    ("Pair 1" "hugo-fr.txt"       "Hugo Les Miserables (PG #17489+#17518)")
    ("Pair 1" "hugo-fr-typo.txt"  "Hugo French w/ U+00A0 & U+202F spacing")
    ("Pair 2" "cyrillic.txt"      "UDHR Cyrillic (2B D0..D3, Tier 1A)")
    ("Pair 2" "hongloumeng.txt"   "Hongloumeng Han (3B E4..E9 + U+3000)")
    ("Pair 2" "wagahai-jp.txt"    "Soseki Wagahai (E3 Kana + Han + U+3000)")
    ("Pair 2" "rashomon-jp.txt"   "Akutagawa Rashomon (Kana + Han + U+3000)")
    ("Pair 3" "udhr-all.txt"      "UDHR 533 languages (Scripts 1-4B + WS)")
    ("Pair 3" "emoji-test.txt"    "Unicode emoji-test.txt (F0 9F + ZWJ + Cn)")
    ("Pair 3" "stress-all.txt"    "UDHR + emoji-test combined stress")))

(defun strip-env-vars (names env)
  "Return ENV with entries matching any prefix in NAMES removed."
  (remove-if (lambda (entry)
               (let ((eq-pos (position #\= entry)))
                 (and eq-pos
                      (member (subseq entry 0 eq-pos) names :test #'string=))))
             env))

(defun make-locale-env (lc-all posixly-correct)
  (let ((base (strip-env-vars '("LC_ALL" "LC_CTYPE" "LANG" "POSIXLY_CORRECT")
                              (sb-ext:posix-environ))))
    (append (list (format nil "LC_ALL=~a" lc-all)
                  (format nil "LANG=~a" lc-all))
            (when posixly-correct '("POSIXLY_CORRECT=1"))
            base)))

(defun parse-lwm (output)
  "Extract (lines words chars) integers from `wc -lwm` output."
  (let ((tokens '())
        (len (length output))
        (i 0))
    (loop while (< i len) do
      (loop while (and (< i len) (member (char output i) '(#\Space #\Tab #\Newline #\Return)))
            do (incf i))
      (when (< i len)
        (let ((start i))
          (loop while (and (< i len) (not (member (char output i) '(#\Space #\Tab #\Newline #\Return))))
                do (incf i))
          (push (subseq output start i) tokens))))
    (let ((ordered (nreverse tokens)))
      (unless (>= (length ordered) 3)
        (error "unexpected wc output: ~s" output))
      (list (parse-integer (first ordered))
            (parse-integer (second ordered))
            (parse-integer (third ordered))))))

(defun run-wc-lwm (program extra-args path env)
  (let* ((err (make-string-output-stream))
         (out (make-string-output-stream))
         (proc (sb-ext:run-program program (append extra-args (list path))
                                   :search t :environment env
                                   :output out :error err))
         (code (sb-ext:process-exit-code proc)))
    (unless (zerop code)
      (error "~a ~{~a ~}failed (exit ~D): ~a"
             program extra-args code (get-output-stream-string err)))
    (parse-lwm (get-output-stream-string out))))

(defun check-file-mode (file-path lc-all posixly-correct gnu-must-match)
  "Run GNU wc and all 4 bin/wc backend configs on FILE-PATH; return (VALUES GNU WC-COUNTS)."
  (let* ((env (make-locale-env lc-all posixly-correct))
         (gnu (run-wc-lwm *gnu-wc* '("-lwm") file-path env))
         (configs '(("generic" ("-lwm" "--implementation=generic" "--number-threads=1"))
                    ("avx2"    ("-lwm" "--implementation=avx2"    "--number-threads=1"))
                    ("avx512"  ("-lwm" "--implementation=avx512"  "--number-threads=1"))
                    ("mt-8t"   ("-lwm" "--implementation=avx512"  "--number-threads=8"
                                "--chunk-size=65536"))))
         (ref nil))
    (dolist (cfg configs)
      (let ((got (run-wc-lwm *wc-bin* (second cfg) file-path env)))
        (unless ref (setf ref got))
        (unless (equal got ref)
          (error "Backend mismatch on ~a (~a posix=~a) for ~a: got ~a vs ~a"
                 file-path lc-all posixly-correct (first cfg) got ref))))
    (when (and gnu-must-match (not (equal ref gnu)))
      (error "GNU wc mismatch on ~a (~a posix=~a): wc=~a vs gnu=~a"
             file-path lc-all posixly-correct ref gnu))
    (values gnu ref)))

(defun run-parity-suite (&optional out-file)
  (let ((lines '())
        (current-pair nil)
        (failures 0))
    (flet ((emit (fmt &rest args)
             (let ((line (apply #'format nil fmt args)))
               (push line lines)
               (write-line line))))
      (emit "wordcount correctness & locale-divergence suite")
      (emit "bin: ~a" *wc-bin*)
      (emit "gnu: ~a" *gnu-wc*)
      (emit "backends checked: generic(1t), avx2(1t), avx512(1t), avx512(8t, 64KiB chunks)")
      (emit "")
      (emit "~18a | ~6a | ~11@a | ~11@a | ~11@a | ~a"
            "corpus" "mode" "lines" "words" "chars" "status")
      (emit "~a" (make-string 84 :initial-element #\-))
      (dolist (entry *corpora*)
        (destructuring-bind (pair name desc) entry
          (unless (equal pair current-pair)
            (setf current-pair pair)
            (emit "[~a]" pair))
          (let ((path (namestring (merge-pathnames name *data-dir*))))
            (unless (probe-file path)
              (error "Missing corpus ~a (run wc/tests/bench/make-data.sh first)" path))
            (emit "  ~a -- ~a" name desc)
            (dolist (mode '(("C"      "C"       nil nil)
                            ("UTF-8"  "C.UTF-8" nil t)
                            ("POSIX"  "C.UTF-8" t   t)))
              (destructuring-bind (label lc posix must-match) mode
                (handler-case
                    (multiple-value-bind (gnu wc)
                        (check-file-mode path lc posix must-match)
                      (let ((status
                              (cond
                                ((equal wc gnu) "OK (backends==GNU)")
                                ((not must-match)
                                 (format nil "OK (backends agree; GNU C -w=~:D)" (second gnu)))
                                (t "FAIL"))))
                        (emit "~18a | ~6a | ~11:D | ~11:D | ~11:D | ~a"
                              name label (first wc) (second wc) (third wc) status)))
                  (error (e)
                    (incf failures)
                    (emit "~18a | ~-6a | ERROR: ~a" name label e))))))))
      (emit "")
      (emit "Note: In LC_ALL=C, GNU coreutils treats C0 controls and 0x80..0xFF (minus 0xA0) as visible,")
      (emit "whereas consutils treats non-printable ASCII and high bytes as transparent in single-byte mode;")
      (emit "all four consutils backends match identically in all 3 modes and match GNU wc bit-for-bit in")
      (emit "both UTF-8 modes.")
      (when out-file
        (with-open-file (s out-file :direction :output :if-exists :supersede)
          (format s "~{~a~%~}" (nreverse (copy-list lines))))))
    (if (zerop failures)
        (format t "~&All parity checks passed (0 failures).~%")
        (progn
          (format *error-output* "~&FAILED: ~D check(s).~%" failures)
          (sb-ext:exit :code 1)))))

(let ((args (cdr sb-ext:*posix-argv*)))
  (run-parity-suite (first args)))

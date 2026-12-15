;;; test-gnu.cl — Compare stty (argv[1]) with GNU /usr/bin/stty.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.stty-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.stty-gnu)

(defun no-pty-flag-p ()
  (let* ((tail (member "--" sb-ext:*posix-argv* :test #'string=))
         (args (if tail (rest tail) (rest sb-ext:*posix-argv*))))
    (member "--no-pty" args :test #'string=)))

(defun split-ws (str)
  (loop with n = (length str)
        with i = 0
        while (< i n)
        do (loop while (and (< i n) (member (char str i) '(#\Space #\Tab #\Newline #\Return)))
                 do (incf i))
        when (< i n)
          collect (let ((start i))
                    (loop while (and (< i n) (not (member (char str i) '(#\Space #\Tab #\Newline #\Return))))
                          do (incf i))
                    (subseq str start i))))

(defun split-char (str ch)
  (loop with start = 0
        for pos = (position ch str :start start)
        collect (subseq str start (or pos (length str)))
        while pos
        do (setf start (1+ pos))))

(defun join-char (parts ch)
  (with-output-to-string (out)
    (loop for p in parts
          for first = t then nil
          do (unless first (write-char ch out))
             (write-string p out))))

(defun relpath (target base)
  "Compute relative path from absolute directory BASE to absolute TARGET."
  (let ((tparts (remove "" (split-char target #\/) :test #'string=))
        (bparts (remove "" (split-char base #\/) :test #'string=)))
    (loop while (and tparts bparts (string= (first tparts) (first bparts)))
          do (pop tparts) (pop bparts))
    (let ((rel (append (make-list (length bparts) :initial-element "..") tparts)))
      (if rel (join-char rel #\/) "."))))

(let* ((no-pty (no-pty-flag-p))
       (pos-args (cli-positional-args))
       (ours (resolve-ours "stty" "../../bin/stty" *load-truename* (first pos-args)))
       (gnu "/usr/bin/stty"))
  (labels ((check-stty (argv &key extra-env stdin-fd stdout-path label setup)
             (if stdin-fd
                 (progn
                   (when setup (funcall setup))
                   (multiple-value-bind (g-out g-err g-rc)
                       (run-prog gnu argv
                                 :canonical "stty" :minimal-env t :extra-env extra-env
                                 :stdin-fd (sb-posix:dup stdin-fd) :stdout-path stdout-path
                                 :strip-report-bugs t)
                     (when setup (funcall setup))
                     (multiple-value-bind (o-out o-err o-rc)
                         (run-prog ours argv
                                   :canonical "stty" :minimal-env t :extra-env extra-env
                                   :stdin-fd (sb-posix:dup stdin-fd) :stdout-path stdout-path
                                   :strip-report-bugs t)
                       (check-cond (and (string= g-out o-out) (string= g-err o-err) (eql g-rc o-rc))
                                   label
                                   "~s gnu=(~s ~s ~a) ours=(~s ~s ~a)"
                                   argv g-out g-err g-rc o-out o-err o-rc))))
                 (check-gnu gnu ours argv
                            :canonical "stty"
                            :minimal-env t
                            :extra-env extra-env
                            :stdout-path stdout-path
                            :strip-report-bugs t
                            :setup setup
                            :label label)))
           (must-run (prog argv)
             (multiple-value-bind (out err rc)
                 (run-prog prog argv :minimal-env t :canonical "stty" :strip-report-bugs t)
               (unless (eql rc 0)
                 (error "command ~s ~s failed rc=~a err=~s" prog argv rc err))
               out))
           (check-state-mut (tty saved-state args &optional (label ""))
             (flet ((restore ()
                      (must-run gnu (list "-F" tty saved-state "38400"))
                      (must-run gnu (list "-F" tty "rows" "24" "columns" "80"))))
               (restore)
               (multiple-value-bind (g-out g-err g-rc)
                   (run-prog gnu (cons "-F" (cons tty args))
                             :minimal-env t :canonical "stty" :strip-report-bugs t)
                 (let ((g-state (must-run gnu (list "-F" tty "-g")))
                       (g-size (must-run gnu (list "-F" tty "size"))))
                   (restore)
                   (multiple-value-bind (o-out o-err o-rc)
                       (run-prog ours (cons "-F" (cons tty args))
                                 :minimal-env t :canonical "stty" :strip-report-bugs t)
                     (let ((o-state (must-run gnu (list "-F" tty "-g")))
                           (o-size (must-run gnu (list "-F" tty "size"))))
                       (if (and (string= g-out o-out)
                                (string= g-err o-err)
                                (eql g-rc o-rc)
                                (string= g-state o-state)
                                (string= g-size o-size))
                           (record-pass)
                           (progn
                             (incf *failed*)
                             (when (<= *failed* *max-fail-prints*)
                               (format t "FAIL [~a]: ~s~%" label args)
                               (unless (string= g-out o-out)
                                 (format t "  stdout gnu : ~s~%  stdout ours: ~s~%" g-out o-out))
                               (unless (string= g-err o-err)
                                 (format t "  stderr gnu : ~s~%  stderr ours: ~s~%" g-err o-err))
                               (unless (eql g-rc o-rc)
                                 (format t "  rc     gnu : ~s~%  rc     ours: ~s~%" g-rc o-rc))
                               (unless (string= g-state o-state)
                                 (format t "  state  gnu : ~s~%  state  ours: ~s~%" g-state o-state))
                               (unless (string= g-size o-size)
                                 (format t "  size   gnu : ~s~%  size   ours: ~s~%" g-size o-size))
                               (finish-output)))))))))))
    ;; 1. Non-TTY CLI / help / version / invalid option tests
    (dolist (argv '(("--help")
                    ("--version")
                    ()
                    ("--bad")
                    ("-blahblah")
                    ("-F")
                    ("-a" "-g")
                    ("-raw" "-a")
                    ("-raw" "-g")
                    ("-raw" "-F" "/no/such/stty/dev")
                    ("-F" "/no/such/stty/dev")
                    ("--file=/no/such/stty/dev" "sane")
                    ("-F" "/dev/null" "-F" "/dev/tty")))
      (check-stty argv :label "cli"))

    (when (probe-file "/dev/full")
      (check-stty '("--help") :stdout-path "/dev/full" :label "dev-full"))

    ;; 2. Live PTY tests
    (unless no-pty
      (with-pty (master-fd slave-fd tty)
        master-fd
        (let* ((bname (subseq tty (1+ (position #\/ tty :from-end t))))
               (tty-dotdot (concatenate 'string "/dev/pts/../pts/" bname))
               (tty-rel (relpath tty (sb-posix:getcwd))))
          (must-run gnu (list "-F" tty "rows" "24" "columns" "80"))
          (let ((saved-state (string-trim '(#\Space #\Newline #\Return #\Tab)
                                          (must-run gnu (list "-F" tty "-g")))))
            ;; Read-only displays & state pair queries
            (flet ((setup-saved ()
                     (must-run gnu (list "-F" tty saved-state))))
              (dolist (argv (list (list "-F" tty)
                                  (list "-F" tty-dotdot "-g")
                                  (list "-F" tty-rel "size")
                                  (list "-F" tty "-a")
                                  (list "-F" tty "--all")
                                  (list "-F" tty "-g")
                                  (list "-F" tty "--save")
                                  (list "-F" tty "size")
                                  (list "-F" tty "speed")
                                  (list "-F" tty "drain")
                                  (list "-F" tty "-drain")
                                  (list "-F" tty "drain" "-a")
                                  (list "-F" tty "--" "-raw")
                                  (list "-F" tty "-F" tty)
                                  (list "-F" tty "eol" "-F" tty)
                                  (list "-F" tty "eol")
                                  (list "-F" tty "raw" "-a")
                                  (list "-F" tty "raw" "-g")
                                  (list "-F" tty "-raw" "-a")
                                  (list "-F" tty "---debug" "raw")))
                (check-stty argv :setup #'setup-saved :label "pty-ro")))

            ;; Direct stdin PTY (no -F)
            (check-stty '() :stdin-fd slave-fd :label "stdin-pty")
            (check-stty '("-a") :stdin-fd slave-fd :label "stdin-pty-a")
            (check-stty '("-g") :stdin-fd slave-fd :label "stdin-pty-g")
            (check-stty '("size") :stdin-fd slave-fd :label "stdin-pty-size")

            ;; Wrapping across COLUMNS=40..90
            (dolist (cols '(40 55 80 81 85 90))
              (check-stty (list "-F" tty "-a")
                          :extra-env (list (cons "COLUMNS" (write-to-string cols)))
                          :label (format nil "cols-~d" cols)))

            ;; Window size & integer_arg variations
            (dolist (argv '(("rows" "40" "columns" "80" "size")
                            ("rows" "1" "cols" "1" "size")
                            ("rows" "0x1e" "cols" "036" "size")
                            ("rows" "1b" "cols" "1B" "size")
                            ("rows" "100k")
                            ("rows" "-1")
                            ("rows" "2147483648")
                            ("rows" "99999999999999999999999999")
                            ("cols")
                            ("rows")
                            ("line" "0")
                            ("line" "256")))
              (check-state-mut tty saved-state argv "winsize"))

            ;; Speed variations & invalid speeds
            (dolist (argv '(("9600" "speed")
                            ("ispeed" "9600" "speed")
                            ("ospeed" "19200" "speed")
                            ("ispeed" "12345" "ospeed" "38400" "speed")
                            ("ispeed" "  +9600" "speed")
                            ("ispeed" "9600.49" "speed")
                            ("ispeed" "9600.50" "speed")
                            ("ispeed" "9601.50" "speed")
                            ("ispeed" "9599.51" "speed")
                            ("ispeed" "  9600." "speed")
                            ("ispeed" ".5" "speed")
                            ("ispeed" "exta" "speed")
                            ("ispeed" "extb" "speed")
                            ("ispeed" "9599..")
                            ("ispeed" "9600..")
                            ("ispeed" "9600.5.")
                            ("ispeed" "9600.50.")
                            ("ispeed" "9600.0.")
                            ("ispeed" "++9600")
                            ("ispeed" "-9600")
                            ("ispeed" "0x2580")
                            ("ispeed" "96E2")
                            ("ispeed" "9600,0")
                            ("ispeed" "9600.0 ")))
              (check-state-mut tty saved-state argv "speed"))

            ;; Empty / whitespace ispeed
            (dolist (sp '("" " "))
              (multiple-value-bind (o-out o-err o-rc)
                  (run-prog ours (list "-F" tty "ispeed" sp)
                            :minimal-env t :canonical "stty" :strip-report-bugs t)
                (declare (ignore o-out))
                (let ((needle (format nil "invalid ispeed '~a'" sp)))
                  (check-cond (and (eql o-rc 1) (search needle o-err))
                              "speed-empty"
                              "~s rc=~a err=~s" sp o-rc o-err))))

            ;; Control characters & min/time
            (dolist (argv '(("erase" "-")
                            ("erase" "^-")
                            ("erase" "undef")
                            ("erase" "^?")
                            ("intr" "^c")
                            ("eol" "0x37")
                            ("eol" "0177")
                            ("eol" "127")
                            ("eol" "")
                            ("min" "5" "time" "2")
                            ("min" "256")
                            ("eol" "256")))
              (check-state-mut tty saved-state argv "cc"))

            ;; Combination settings + recoverable save/restore
            (dolist (argv (list '("raw")
                                '("-raw")
                                '("cooked")
                                '("-cooked")
                                '("sane")
                                '("cbreak")
                                '("-cbreak")
                                '("nl")
                                '("-nl")
                                '("ek")
                                '("pass8")
                                '("-pass8")
                                '("litout")
                                '("-litout")
                                '("decctlq")
                                '("-decctlq")
                                '("tabs")
                                '("-tabs")
                                '("crt")
                                '("dec")
                                '("lcase")
                                '("-lcase")
                                '("LCASE")
                                '("-LCASE")
                                '("evenp")
                                '("-evenp")
                                '("oddp")
                                '("-oddp")
                                '("parity")
                                '("-parity")
                                '("-drain" "echo")
                                '("drain" "-echo")
                                (list saved-state)))
              (check-state-mut tty saved-state argv "combo"))

            ;; Individual boolean modes reported by stty -a
            (let* ((skip-opts '("parenb" "parodd" "cmspar" "cstopb" "crtscts" "cdtrdsr" "icanon" "extproc"))
                   (all-out (must-run gnu (list "-F" tty "-a")))
                   (mode-lines (nthcdr 4 (split-lines all-out)))
                   (tokens (loop for ln in mode-lines
                                 nconc (loop for tok in (split-ws ln)
                                             for base = (string-left-trim '(#\-) tok)
                                             for last-ch = (char tok (1- (length tok)))
                                             unless (or (member base skip-opts :test #'string=)
                                                        (member last-ch '(#\0 #\1 #\2 #\3 #\5 #\6 #\7 #\8)))
                                               collect base))))
              (dolist (opt tokens)
                (check-state-mut tty saved-state (list opt) (concatenate 'string "opt-" opt))
                (unless (string= opt "cread")
                  (check-state-mut tty saved-state (list (concatenate 'string "-" opt))
                                   (concatenate 'string "opt--" opt)))))

            ;; Multi-value & numeric modes
            (dolist (m '("cs5" "cs6" "cs7" "cs8" "nl0" "nl1" "cr0" "cr1" "cr2" "cr3"
                         "tab0" "tab1" "tab2" "tab3" "bs0" "bs1" "vt0" "vt1" "ff0" "ff1"
                         "-cs8" "-nl0"))
              (check-state-mut tty saved-state (list m) (concatenate 'string "enum-" m)))

            ;; Invalid recoverable strings
            (let* ((hex-2-64 "10000000000000000")
                   (parts (split-char saved-state #\:))
                   (bad-flag (join-char (list* (first parts) hex-2-64 (nthcdr 2 parts)) #\:))
                   (bad-cc (join-char (append (butlast parts) (list hex-2-64)) #\:)))
              (check-stty (list "-F" tty bad-flag) :label "bad-recover-flag")
              (check-stty (list "-F" tty bad-cc) :label "bad-recover-cc"))

            ;; ---debug byte-layout comparison
            (check-state-mut tty saved-state '("---debug" "crtscts") "debug-crtscts")
            (check-state-mut tty saved-state '("---debug" "cs7") "debug-cs7")))))

    (report-and-exit)))

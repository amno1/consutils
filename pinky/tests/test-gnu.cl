;;; test-gnu.cl — Compare pinky (argv[1]) with GNU /usr/bin/pinky.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.pinky-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.pinky-gnu)

(defun current-user ()
  "Return the current user name, mirroring Python getpass.getuser()."
  (or (loop for var in '("LOGNAME" "USER" "LNAME" "USERNAME")
            for val = (sb-ext:posix-getenv var)
            when (and val (plusp (length val)))
              return val)
      (sb-posix:passwd-name (sb-posix:getpwuid (sb-posix:getuid)))))

(let* ((args (cli-positional-args))
       (ours (resolve-ours "pinky" "../../bin/pinky" *load-truename* (first args)))
       (gnu "/usr/bin/pinky")
       (me (current-user)))
  (flet ((check-pinky (argv &key extra-env label)
           (check-gnu gnu ours argv
                      :canonical "pinky"
                      :strip-report-bugs t
                      :minimal-env t
                      :extra-env extra-env
                      :label label)))
    ;; 1. CLI & option errors
    (dolist (opt (list '("--help")
                       '("--version")
                       '("--unknown")
                       '("-x")
                       '("-l")
                       (list "-l" "--" me)
                       (list me "-b")))
      (check-pinky opt :label "cli"))

    (check-pinky (list me "-l")
                 :extra-env '(("POSIXLY_CORRECT" . "1"))
                 :label "posixly")

    ;; 2. Short format variations (live /var/run/utmp)
    (let ((short-cases (list nil
                             '("-s")
                             '("-f")
                             '("-w")
                             '("-i")
                             '("-q")
                             '("-f" "-w")
                             '("-f" "-i")
                             '("-f" "-q")
                             '("--lookup")
                             (list me)
                             '("no_such_user_xyz_123")
                             (list me "root" "no_such_user_xyz_123")
                             (list "-l" "-s" me))))
      (dolist (c short-cases)
        (check-pinky c :label "short-C")
        (check-pinky c :extra-env '(("LC_ALL" . "C.UTF-8")) :label "short-CUTF8")))

    ;; Non-C LC_TIME locale (%Y-%m-%d %H:%M), if available
    (multiple-value-bind (loc-out loc-err loc-rc)
        (run-prog "locale" '("-a") :search t)
      (declare (ignore loc-err))
      (when (eql loc-rc 0)
        (dolist (loc (split-lines loc-out))
          (when (and (or (ends-with-p loc ".utf8") (ends-with-p loc ".UTF-8"))
                     (not (or (starts-with-p loc "C.") (starts-with-p loc "POSIX"))))
            (let ((env (list (cons "LC_TIME" loc) '("LC_MESSAGES" . "C") '("LC_ALL" . ""))))
              (check-pinky nil :extra-env env
                           :label (concatenate 'string "short-" loc))
              (check-pinky (list "-q" me) :extra-env env
                           :label (concatenate 'string "short-q-" loc)))
            (return)))))

    ;; 3. Long format variations
    (dolist (c (list (list "-l" me)
                     '("-l" "root")
                     '("-l" "no_such_user_xyz_123")
                     (list "-l" me "root" "no_such_user_xyz_123")
                     (list "-l" "-b" me)
                     (list "-l" "-h" me)
                     (list "-l" "-p" me)
                     (list "-l" "-b" "-h" "-p" me)
                     (list "-s" "-l" me)))
      (check-pinky c :label "long"))

    (report-and-exit)))

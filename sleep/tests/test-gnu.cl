;;; test-gnu.cl — Compare sleep (argv[1]) with GNU /usr/bin/sleep.

(load (merge-pathnames "../../../conslib/tests/gnu-test.cl" *load-truename*))

(defpackage #:consutils.tests.sleep-gnu
  (:use #:cl #:conslib.gnu-test))

(in-package #:consutils.tests.sleep-gnu)

(let* ((args (cli-positional-args))
       (ours (resolve-ours "sleep" "../../bin/sleep" *load-truename* (first args)))
       (gnu "/usr/bin/sleep"))
  (flet ((check-sleep (argv &key extra-env (locale "C") label)
           (check-gnu gnu ours argv
                      :canonical "sleep"
                      :minimal-env t
                      :locale locale
                      :extra-env extra-env
                      :timeout 10
                      :label label))
         (assert-timeout (argv &key label)
           (let ((ok t))
             (dolist (pair (list (cons "gnu" gnu) (cons "ours" ours)))
               (destructuring-bind (tag . prog) pair
                 (multiple-value-bind (out err rc)
                     (run-prog prog argv :minimal-env t :locale "C" :timeout 0.12d0)
                   (declare (ignore out err))
                   (unless (eql rc (- sb-posix:sigkill))
                     (record-fail (format nil "~a-~a" label tag)
                                  "returned early without sleeping (rc=~s)" rc)
                     (setf ok nil)
                     (return)))))
             (when ok
               (record-pass)))))

    ;; 1. CLI & validation errors
    (dolist (opt '(()
                   ("--help")
                   ("--version")
                   ("--unknown")
                   ("-1")
                   ("--" "-1")
                   ("invalid")
                   ("42D")
                   ("42d" "42day")
                   ("bad1" "bad2")
                   ("nan")
                   ("NaN")
                   ("")
                   ("0x")
                   ("0" "--unknown")))
      (check-sleep opt :label "cli"))

    ;; POSIXLY_CORRECT stops option permutation
    (check-sleep '("0" "--help")
                 :extra-env '(("POSIXLY_CORRECT" . "1"))
                 :label "posixly")

    ;; 2. Zero & subsecond intervals (direct comparison)
    (dolist (dur '(("0")
                   ("-0")
                   ("0.001")
                   ("0.001s" "0.0001m")
                   ("0x.002p1")
                   ("0x0.01d")
                   ("1e-500")
                   ("1e-9m")))
      (check-sleep dur :label "short-sleep"))

    ;; 3. Actual elapsed timing check (>= 40ms for 0.05s)
    (let ((t0 (get-internal-real-time)))
      (multiple-value-bind (out err rc)
          (run-prog ours '("0.05") :timeout 5)
        (declare (ignore out err))
        (let ((dt (/ (- (get-internal-real-time) t0)
                     (float internal-time-units-per-second 1.0d0))))
          (check-cond (and (eql rc 0) (>= dt 0.04d0))
                      "elapsed" "rc=~s dt=~,4fs" rc dt))))

    ;; 4. Locale decimal handling (comma decimal locale such as sv_SE.utf8 / fr_FR.utf8)
    (multiple-value-bind (loc-out loc-err loc-rc)
        (run-prog "locale" '("-a") :search t)
      (declare (ignore loc-err))
      (when (eql loc-rc 0)
        (dolist (loc (split-lines loc-out))
          (when (and (or (ends-with-p loc ".utf8") (ends-with-p loc ".UTF-8"))
                     (not (or (starts-with-p loc "C.") (starts-with-p loc "POSIX"))))
            (multiple-value-bind (out err rc)
                (run-prog gnu '("0,001") :minimal-env t :locale loc :timeout 10)
              (declare (ignore out err))
              (when (eql rc 0)
                (check-sleep '("0,001") :locale loc
                             :label (concatenate 'string "locale-comma-" loc))
                (check-sleep '("0.001") :locale loc
                             :label (concatenate 'string "locale-dot-fallback-" loc))
                (return)))))))

    ;; 5. Long / infinite pauses
    (dolist (long-arg '(("1d" "2h" "3m" "4s") ("inf") ("1e500") ("1e308")))
      (assert-timeout long-arg :label "timeout"))

    (report-and-exit)))

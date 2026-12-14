;;; test-who.cl — Unit and binary utmp golden tests for who expressed in Common
;;; Lisp.

(require :asdf)
(require :sb-posix)

(let* ((here (make-pathname :directory (pathname-directory *load-truename*)
                            :name nil :type nil))
       (root (truename (merge-pathnames "../../" here))))
  (pushnew (merge-pathnames "../conslib/" root) asdf:*central-registry*
           :test #'equal)
  (pushnew (merge-pathnames "who/" root) asdf:*central-registry* :test #'equal))

(asdf:load-system :who/api :verbose nil)

(defparameter *passed* 0)
(defparameter *failed* 0)

(defun check (label ok)
  (if ok
      (incf *passed*)
      (progn
        (incf *failed*)
        (format *error-output* "FAIL [~a]~%" label))))

(defun check-eq (label expected actual)
  (if (equal expected actual)
      (incf *passed*)
      (progn
        (incf *failed*)
        (format *error-output* "FAIL [~a]: expected ~s, got ~s~%" label expected
                actual))))

(defun with-locale-env (lc-all lc-time lang fn)
  (let ((saved-all  (sb-ext:posix-getenv "LC_ALL"))
        (saved-time (sb-ext:posix-getenv "LC_TIME"))
        (saved-lang (sb-ext:posix-getenv "LANG")))
    (flet ((set-or-unset (name val)
             (if val
                 (sb-posix:setenv name val 1)
                 (sb-posix:unsetenv name))))
      (unwind-protect
           (progn
             (set-or-unset "LC_ALL" lc-all)
             (set-or-unset "LC_TIME" lc-time)
             (set-or-unset "LANG" lang)
             (funcall fn))
        (set-or-unset "LC_ALL" saved-all)
        (set-or-unset "LC_TIME" saved-time)
        (set-or-unset "LANG" saved-lang)))))

;; 1. hard-locale-time-p cases
(loop for (lc-all lc-time lang exp) in
      '((nil            nil             nil    nil)
        (""             ""              ""     nil)
        ("C"            nil             nil    nil)
        ("POSIX"        nil             nil    nil)
        ("C.UTF-8"      nil             nil    t)
        ("C.utf8"       nil             nil    t)
        ("POSIX.ISO-8859-1" nil         nil    nil)
        ("C."           nil             nil    nil)
        ("POSIX."       nil             nil    nil)
        ("C.utf8"       "en_US.UTF-8"   nil    t)
        (""             "sv_SE.UTF-8"   nil    t)
        ("en_US.UTF-8"  nil             nil    t)
        (nil            nil             "en_US.UTF-8" t))
      do (with-locale-env lc-all lc-time lang
           (lambda ()
             (check-eq (format nil "hard-locale (~s ~s ~s)" lc-all lc-time lang)
                       exp (who.api:hard-locale-time-p)))))

;; 2. format-time-string including %j (leap & non-leap years)
(defun make-unix (year month day hour min sec)
  (- (encode-universal-time sec min hour day month year)
     who.api::+unix-to-universal+))

(check-eq "fmt %j Jan 1"  "2025-01-01 001"
          (who.api:format-time-string (make-unix 2025 1 1 12 0 0)
                                      "%Y-%m-%d %j"))
(check-eq "fmt %j non-leap Mar 1" "2025-03-01 060"
          (who.api:format-time-string (make-unix 2025 3 1 12 0 0)
                                      "%Y-%m-%d %j"))
(check-eq "fmt %j leap Feb 29" "2024-02-29 060"
          (who.api:format-time-string (make-unix 2024 2 29 12 0 0)
                                      "%Y-%m-%d %j"))
(check-eq "fmt %j leap Mar 1" "2024-03-01 061"
          (who.api:format-time-string (make-unix 2024 3 1 12 0 0)
                                      "%Y-%m-%d %j"))
(check-eq "fmt %j non-leap Dec 31" "365"
          (who.api:format-time-string (make-unix 2025 12 31 23 59 59) "%j"))
(check-eq "fmt %j leap Dec 31" "366"
          (who.api:format-time-string (make-unix 2024 12 31 23 59 59) "%j"))

;; 3. idle-string and *idle-now* reset per who:who invocation
(let* ((tmp (format nil "/tmp/who-empty-~d.utmp" (sb-posix:getpid))))
  (unwind-protect
       (progn
         (with-open-file
             (s tmp :direction :output :element-type '(unsigned-byte 8)
                :if-exists :supersede)
           (write-sequence #() s))
         (setf who.api::*idle-now* 12345)
         (let ((out (with-output-to-string (*standard-output*)
                      (who.api:who (who.api:make-who-config) tmp nil))))
           (declare (ignore out))
           (check-eq "*idle-now* restored outside who call" 12345
                     who.api::*idle-now*))
         (let ((who.api::*idle-now* 1000000))
           (check-eq "idle < 1 min" "  .  " (who.api:idle-string 999970 500000))
           (check-eq "idle 2h05m"   "02:05"
                     (who.api:idle-string (- 1000000 (+ (* 2 3600) (* 5 60)))
                                          500000))
           (check-eq "idle >= 24h"  " old "
                     (who.api:idle-string (- 1000000 (* 24 3600)) 500000))
           (check-eq "idle <= boot" " old "
                     (who.api:idle-string 499999 500000))))
    (when (probe-file tmp) (delete-file tmp))))

;; 4. Binary 384-byte Linux struct utmp fixture tests & GNU /usr/bin/who
;; comparison
(defun put-i16 (vec off val)
  (let ((u (ldb (byte 16 0) val)))
    (setf (aref vec off)       (ldb (byte 8 0) u)
          (aref vec (1+ off))  (ldb (byte 8 8) u))))

(defun put-i32 (vec off val)
  (let ((u (ldb (byte 32 0) val)))
    (setf (aref vec off)       (ldb (byte 8 0) u)
          (aref vec (+ off 1)) (ldb (byte 8 8) u)
          (aref vec (+ off 2)) (ldb (byte 8 16) u)
          (aref vec (+ off 3)) (ldb (byte 8 24) u))))

(defun put-str (vec off max-len s)
  (loop for i from 0 below (min (length s) max-len)
        do (setf (aref vec (+ off i)) (ldb (byte 8 0) (char-code (char s i))))))

(defun make-utmp-record (&key type (pid 0) (line "") (id "") (user "") (host "")
                              (term 0) (exit-val 0) (tv-sec 1768480496))
  (let ((buf
         (make-array 384 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-i16 buf 0 type)
    (put-i32 buf 4 pid)
    (put-str buf 8 31 line)
    (put-str buf 40 4 id)
    (put-str buf 44 31 user)
    (put-str buf 76 255 host)
    (put-i16 buf 332 term)
    (put-i16 buf 334 exit-val)
    (put-i32 buf 336 pid)
    (put-i32 buf 340 tv-sec)
    buf))

(defun run-who-proc (prog args locale)
  (let ((out (make-string-output-stream))
        (err (make-string-output-stream)))
    (let ((proc (sb-ext:run-program prog args
                                    :input nil
                                    :output out
                                    :error err
                                    :environment (list (format nil "LC_ALL=~a"
                                                               locale)
                                                       "TZ=UTC"
                                                       "PATH=/usr/bin:/bin")
                                    :external-format :utf-8)))
      (values (sb-ext:process-exit-code proc)
              (get-output-stream-string out)
              (get-output-stream-string err)))))

(let* ((tail (member "--" sb-ext:*posix-argv* :test #'string=))
       (bundle (or (second tail)
                   (namestring (truename (merge-pathnames "../../bin/consutils"
                                                          *load-truename*)))))
       (gnu-who "/usr/bin/who")
       (fixture (format nil "/tmp/who-fixture-~d.utmp" (sb-posix:getpid)))
       (golden-c-all
         (format nil "~{~a~%~}"
                 '("           system boot  Jan 14 14:13"
                   "           run-level 5  Jan 14 14:13                   last=S"
                   "                        Jan 14 14:13               101 id=1"
                   "LOGIN      tty1         Jan 14 14:13               202 id=1"
                   "alice    ? pts/fixture0 Jan 15 12:34   ?           303 (localhost)"
                   "           pts/9        Jan 15 12:35               404 id=ts/9  term=0 exit=1")))
       (golden-iso-all
         (format nil "~{~a~%~}"
                 '("           system boot  2026-01-14 14:13"
                   "           run-level 5  2026-01-14 14:13                   last=S"
                   "                        2026-01-14 14:13               101 id=1"
                   "LOGIN      tty1         2026-01-14 14:13               202 id=1"
                   "alice    ? pts/fixture0 2026-01-15 12:34   ?           303 (localhost)"
                   "           pts/9        2026-01-15 12:35               404 id=ts/9  term=0 exit=1"))))
  (unwind-protect
       (progn
         (with-open-file
             (out fixture :direction :output :element-type '(unsigned-byte 8)
                  :if-exists :supersede)
           (dolist (rec (list
                         (make-utmp-record :type who.api::+boot-time+ :line "~"
                                           :user "reboot" :tv-sec 1768400000)
                         (make-utmp-record :type who.api::+run-lvl+
                                           :pid (logior (ash (char-code #\N) 8)
                                                        (char-code #\5))
                                           :line "runlevel" :user "runlevel"
                                           :tv-sec 1768400010)
                         (make-utmp-record :type who.api::+init-process+
                                           :pid 101 :id "1" :tv-sec 1768400020)
                         (make-utmp-record :type who.api::+login-process+
                                           :pid 202 :line "tty1" :id "1"
                                           :user "LOGIN" :tv-sec 1768400030)
                         (make-utmp-record :type who.api::+user-process+
                                           :pid 303 :line "pts/fixture0"
                                           :id "ts/1" :user "alice"
                                           :host "localhost" :tv-sec 1768480496)
                         (make-utmp-record :type who.api::+dead-process+
                                           :pid 404 :line "pts/9" :id "ts/9"
                                           :term 0 :exit-val 1
                                           :tv-sec 1768480500)))
             (write-sequence rec out)))

         ;; Parity vs GNU /usr/bin/who
         (when (probe-file gnu-who)
           (dolist (locale '("C" "POSIX.ISO-8859-1" "C." "en_US.UTF-8"))
             (dolist (flags '(nil ("-H") ("-u") ("-l") ("-q") ("-H" "-q")))
               (let ((args (append flags (list fixture))))
                 (multiple-value-bind (rc-g out-g)
                     (run-who-proc gnu-who args locale)
                   (multiple-value-bind (rc-o out-o)
                       (run-who-proc bundle (cons "who" args) locale)
                     (check-eq (format nil "gnu-rc ~a ~s" locale flags) rc-g
                               rc-o)
                     (check-eq (format nil "gnu-out ~a ~s" locale flags) out-g
                               out-o)))))))

         ;; hard-locale-time-p regression cases against golden -a snapshots
         (dolist (locale '("C" "POSIX.ISO-8859-1" "C."))
           (multiple-value-bind (rc out)
               (run-who-proc bundle (list "who" "-a" fixture) locale)
             (check-eq (format nil "golden-c-all rc ~a" locale) 0 rc)
             (check-eq (format nil "golden-c-all ~a" locale) golden-c-all out)))

         (dolist (locale '("C.utf8" "en_US.UTF-8"))
           (multiple-value-bind (rc out)
               (run-who-proc bundle (list "who" "-a" fixture) locale)
             (check-eq (format nil "golden-iso-all rc ~a" locale) 0 rc)
             (check-eq (format nil "golden-iso-all ~a" locale)
                       golden-iso-all out))))
    (when (probe-file fixture) (delete-file fixture))))

(format t "tests/who: ~d passed, ~d failed~%" *passed* *failed*)
(sb-ext:exit :code (if (zerop *failed*) 0 1) :abort t)

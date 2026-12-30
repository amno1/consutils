;;; test-follow.cl — Compare tail -f with GNU's while the files change.
;;;
;;; A scenario starts a program in an empty directory, changes files there one
;;; step at a time, kills the program and keeps what it wrote.  Each runs by
;;; polling and with inotify.  Loaded by test-gnu.cl.

(in-package #:consutils.tests.tail-gnu)

(defparameter *pause* 0.15 "Seconds a program gets to see a change.")

(sb-alien:define-alien-routine ("signal" %signal) sb-alien:unsigned-long
  (signum sb-alien:int)
  (handler sb-alien:unsigned-long))

;;; Steps that change files

(defun add (name text)
  "Append TEXT and a newline to the file NAME."
  (with-open-file (out (path name) :direction :output :if-exists :append
                                   :if-does-not-exist :create
                                   :external-format :latin-1)
    (write-line text out)))

(defun replace-text (name text)
  "Write TEXT and a newline over the file NAME."
  (put name (format nil "~a~%" text)))

(defun step-run (step)
  "Do STEP, a list of what to do and its arguments."
  (destructuring-bind (what &rest args) step
    (ecase what
      (:add (apply #'add args))
      (:write (apply #'replace-text args))
      (:rename (sb-posix:rename (path (first args)) (path (second args))))
      (:remove (sb-posix:unlink (path (first args))))
      (:rmdir (sb-posix:rmdir (path (first args))))
      (:mkdir (sb-posix:mkdir (path (first args)) #o755))
      (:chmod (sb-posix:chmod (path (first args)) (second args)))
      (:link (sb-posix:symlink (first args) (path (second args))))
      (:fifo (sb-posix:mkfifo (path (first args)) #o644))
      (:feed (sb-ext:run-program
              "/bin/sh" (list "-c" "printf '%s\\n' \"$1\" > \"$0\""
                              (path (first args)) (second args))
              :wait nil))
      (:wait (sleep (first args))))))

;;; One run

(defun start (program args)
  "Start PROGRAM with ARGS in the test directory and return the process."
  ;; The programs get the usual SIGPIPE, which SBCL itself ignores.
  (let ((old (%signal sb-posix:sigpipe 0)))
    (unwind-protect
         (sb-ext:run-program program args
                             :directory *dir* :wait nil
                             :environment *environment*
                             :output (path "../out") :error (path "../err")
                             :if-output-exists :supersede
                             :if-error-exists :supersede)
      (%signal sb-posix:sigpipe old))))

(defun finish (process)
  "Stop PROCESS, unless it has left by itself, and return how it ended."
  (let ((left (not (sb-ext:process-alive-p process))))
    (unless left
      (sb-ext:process-kill process sb-posix:sigterm))
    (sb-ext:process-wait process)
    (list (if left :left :running)
          (sb-ext:process-status process)
          (sb-ext:process-exit-code process))))

(defun run-scenario (program args setup steps)
  "Run PROGRAM with ARGS through STEPS, after SETUP, in a new directory.
Returns its output, its diagnostics and how it ended."
  (let* ((top *dir*)
         (*dir* (path "scenario/work")))
    (sb-posix:mkdir (path-join top "scenario") #o755)
    (sb-posix:mkdir *dir* #o755)
    (unwind-protect
         (progn
           (mapc #'step-run setup)
           (let ((process (start program args)))
             (sleep (* 2 *pause*))
             (loop for step in steps
                   do (step-run step)
                      (sleep *pause*))
             (let ((ended (finish process)))
               (list (slurp "../out")
                     (replace-all (slurp "../err") program "tail")
                     ended))))
      (remove-tree (path-join top "scenario")))))

(defun check-scenario (name args setup steps)
  "Compare GNU tail and ours in the scenario NAME, polling and with inotify."
  (loop for how in '(("---disable-inotify") ())
        for all = (append how (list "-s" "0.05") args)
        for gnu = (run-scenario *gnu* all setup steps)
        for ours = (run-scenario *ours* all setup steps)
        do (if (equal gnu ours)
               (record-pass)
               (record-fail (format nil "~a: tail ~{~a ~}" name all)
                            "~%  GNU  ~s~%  ours ~s" gnu ours))))

;;; The scenarios

(defparameter *scenarios*
  '(("append" ("-f" "log")
     ((:add "log" "one"))
     ((:add "log" "two") (:add "log" "three")))
    ("truncate" ("-f" "log")
     ((:add "log" "one") (:add "log" "two"))
     ((:write "log" "x") (:add "log" "y")))
    ("two files" ("-f" "a" "b")
     ((:add "a" "a1") (:add "b" "b1"))
     ((:add "a" "a2") (:add "a" "a3") (:add "b" "b2") (:add "a" "a4")))
    ("quiet" ("-q" "-f" "a" "b")
     ((:add "a" "a1") (:add "b" "b1"))
     ((:add "a" "a2") (:add "b" "b2")))
    ("verbose" ("-v" "-f" "a")
     ((:add "a" "a1"))
     ((:add "a" "a2")))
    ("from the start" ("-n" "+2" "-f" "log")
     ((:add "log" "one") (:add "log" "two"))
     ((:add "log" "three")))
    ("bytes" ("-c" "2" "-f" "log")
     ((:add "log" "one"))
     ((:add "log" "two")))
    ("nothing first" ("-n" "0" "-f" "log")
     ((:add "log" "one"))
     ((:add "log" "two")))
    ("empty file" ("-f" "log")
     ((:write "log" ""))
     ((:add "log" "one")))
    ("renamed, by descriptor" ("-f" "log")
     ((:add "log" "one"))
     ((:rename "log" "old") (:add "old" "two") (:add "log" "other")))
    ("renamed, by name" ("-F" "--max-unchanged-stats=1" "log")
     ((:add "log" "one"))
     ((:rename "log" "old") (:wait 0.2)
      (:add "log" "new") (:add "log" "more")))
    ("renamed over" ("-F" "--max-unchanged-stats=1" "log")
     ((:add "log" "one"))
     ((:write "next" "n1") (:rename "next" "log") (:wait 0.2)
      (:add "log" "n2")))
    ("removed, by name without retry"
     ("--follow=name" "--max-unchanged-stats=1" "log")
     ((:add "log" "one"))
     ((:remove "log") (:wait 0.2)))
    ("renamed away, by name without retry"
     ("--follow=name" "--max-unchanged-stats=1" "log")
     ((:add "log" "one"))
     ((:rename "log" "old") (:wait 0.2)))
    ("removed and made again" ("-F" "--max-unchanged-stats=1" "log")
     ((:add "log" "one"))
     ((:remove "log") (:wait 0.2) (:add "log" "two") (:wait 0.2)))
    ("appears" ("-F" "log")
     ()
     ((:add "log" "one") (:wait 0.2) (:add "log" "two")))
    ("appears, initial retry" ("--retry" "-f" "log")
     ()
     ((:add "log" "one") (:add "log" "two")))
    ("missing" ("-f" "nope") () ())
    ("one missing" ("-f" "nope" "log")
     ((:add "log" "one"))
     ((:add "log" "two")))
    ("directory" ("-f" "d") ((:mkdir "d")) ())
    ("directory with retry" ("-F" "d")
     ((:mkdir "d"))
     ((:rmdir "d") (:add "d" "now a file") (:wait 0.2)))
    ("becomes a directory" ("-F" "--max-unchanged-stats=1" "log")
     ((:add "log" "one"))
     ((:remove "log") (:mkdir "log") (:wait 0.3) (:rmdir "log")
      (:add "log" "back") (:wait 0.2)))
    ("symbolic link" ("-F" "--max-unchanged-stats=1" "link")
     ((:add "one" "1") (:add "two" "2") (:link "one" "link"))
     ((:add "one" "more") (:remove "link") (:link "two" "link") (:wait 0.2)))
    ("becomes a symbolic link" ("-F" "--max-unchanged-stats=1" "log")
     ((:add "log" "one") (:add "other" "o"))
     ((:remove "log") (:link "other" "log") (:wait 0.3) (:add "other" "p")))
    ("unreadable and back" ("-F" "--max-unchanged-stats=1" "log")
     ((:add "log" "one"))
     ((:chmod "log" 0) (:wait 0.3) (:chmod "log" #o644) (:wait 0.3)
      (:add "log" "two")))
    ("directory removed" ("-F" "--max-unchanged-stats=1" "d/log")
     ((:mkdir "d") (:add "d/log" "one"))
     ((:remove "d/log") (:rmdir "d") (:wait 0.3) (:mkdir "d")
      (:add "d/log" "two") (:wait 0.3)))
    ("no directory yet" ("-F" "d/log")
     ()
     ((:mkdir "d") (:add "d/log" "one") (:wait 0.3)))
    ("same file twice" ("-f" "log" "log")
     ((:add "log" "one"))
     ((:add "log" "two")))
    ("debug" ("--debug" "-f" "log") ((:add "log" "one")) ((:add "log" "two")))
    ("zero terminated" ("-z" "-n" "1" "-f" "log")
     ((:add "log" "one"))
     ((:add "log" "two")))
    ("fifo" ("--debug" "-f" "pipe")
     ((:fifo "pipe") (:feed "pipe" "first"))
     ((:feed "pipe" "second")))
    ("process gone" ("--pid=2147483647" "-f" "log")
     ((:add "log" "one"))
     ())))

(defun check-watched-process ()
  "Check that the programs leave when the process they watch is gone."
  (let ((sleeper (sb-ext:run-program "/bin/sleep" '("60") :wait nil)))
    (unwind-protect
         (let ((pid (format nil "--pid=~d" (sb-ext:process-pid sleeper))))
           (check-scenario "watched process runs" (list pid "-f" "log")
                           '((:add "log" "one")) '((:add "log" "two")))
           (sb-ext:process-kill sleeper sb-posix:sigkill)
           (sb-ext:process-wait sleeper)
           (check-scenario "watched process gone" (list pid "-f" "log")
                           '((:add "log" "one")) '()))
      (when (sb-ext:process-alive-p sleeper)
        (sb-ext:process-kill sleeper sb-posix:sigkill)))))

(defun check-reader-gone ()
  "Check that the programs leave when nothing reads their output any more."
  (check-eq "tail -f | head -n 1"
            (reader-gone *gnu*)
            (reader-gone *ours*)))

(defun reader-gone (program)
  "Return how PROGRAM ends when the reader of its pipe goes away."
  (put "log" (format nil "one~%"))
  (let ((old (%signal sb-posix:sigpipe 0)))
    (unwind-protect
         (with-output-to-string (out)
           (sb-ext:run-program
            "/bin/sh"
            (list "-c" "{ timeout 5 \"$0\" -s 0.05 -f log; echo $? >&2; } |
                        head -n 1" program)
            :directory *dir* :output out :error out))
      (%signal sb-posix:sigpipe old))))

(defun check-following ()
  "Run every scenario."
  (loop for (name args setup steps) in *scenarios*
        do (check-scenario name args setup steps))
  (check-watched-process)
  (check-reader-gone))

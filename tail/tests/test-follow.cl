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


;;; test-stty.cl — PTY integration tests for stty expressed in Common Lisp.
;;; Covers raw/cooked/sane/pass8/litout snapshots vs GNU stty -a, -g round-trip
;;; property checks, rows/cols/size on a pty, speed/ispeed/ospeed (including
;;; rounding boundaries), ^?/^@, and empty -g tokens.

(require :sb-posix)

(defpackage #:consutils.tests.stty
  (:use #:cl))

(in-package #:consutils.tests.stty)

(sb-alien:define-alien-routine ("openpty" %openpty) sb-alien:int
  (amaster (* sb-alien:int))
  (aslave (* sb-alien:int))
  (name sb-sys:system-area-pointer)
  (termp sb-sys:system-area-pointer)
  (winp sb-sys:system-area-pointer))

(sb-alien:define-alien-routine ("ttyname" %ttyname) sb-alien:c-string
  (fd sb-alien:int))

(defparameter *gnu-stty* "/usr/bin/stty")
(defparameter *ours-stty*
  (let* ((tail (member "--" sb-ext:*posix-argv* :test #'string=))
         (arg (second tail))
         (env (sb-ext:posix-getenv "STTY_BIN")))
    (or (and arg (plusp (length arg)) arg)
        (and env (plusp (length env)) env)
        (namestring
         (truename (merge-pathnames "../../bin/stty" *load-truename*))))))

(defparameter *passed* 0)
(defparameter *failed* 0)

(defun assert-eq (label expected actual)
  (if (equal expected actual)
      (incf *passed*)
      (progn
        (incf *failed*)
        (format *error-output* "FAIL [~a]:~%  expected: ~s~%  actual  : ~s~%"
                label expected actual))))

(defun run-stty (prog args slave-fd &optional (locale "C"))
  (let ((out (make-string-output-stream))
        (err (make-string-output-stream))
        (in-stream (sb-sys:make-fd-stream slave-fd :input t
                                          :element-type '(unsigned-byte 8)
                                          :auto-close nil)))
    (let ((proc (sb-ext:run-program prog args
                                    :input in-stream
                                    :output out
                                    :error err
                                    :environment (list (format nil "LC_ALL=~a"
                                                               locale)
                                                       "PATH=/usr/bin:/bin")
                                    :external-format :latin-1)))
      (values (sb-ext:process-exit-code proc)
              (get-output-stream-string out)
              (get-output-stream-string err)))))

(defun snapshot-a (prog args slave-fd &optional (locale "C"))
  (run-stty *gnu-stty* '("sane" "rows" "24" "columns" "80") slave-fd locale)
  (multiple-value-bind (rc out err) (run-stty prog args slave-fd locale)
    (declare (ignore out err))
    (multiple-value-bind (rc-a gnu-a)
        (run-stty *gnu-stty* '("-a") slave-fd locale)
      (declare (ignore rc-a))
      (multiple-value-bind (rc-oa ours-a)
          (run-stty *ours-stty* '("-a") slave-fd locale)
        (declare (ignore rc-oa))
        (multiple-value-bind (rc-g gnu-g)
            (run-stty *gnu-stty* '("-g") slave-fd locale)
          (declare (ignore rc-g))
          (values rc gnu-a ours-a gnu-g))))))

(defun split-colons (s)
  (let ((trimmed (string-right-trim '(#\Newline #\Return) s))
        (parts nil)
        (start 0))
    (loop for pos = (position #\: trimmed :start start)
          while pos
          do (push (subseq trimmed start pos) parts)
             (setf start (1+ pos))
          finally (push (subseq trimmed start) parts))
    (nreverse parts)))

(defun saved-state (program slave)
  "Return what PROGRAM -g says about the terminal SLAVE."
  (string-right-trim '(#\Newline)
                     (nth-value 1 (run-stty program '("-g") slave))))

;; 1. Mode snapshots vs GNU stty -a (and OUR -a)
(defun check-mode-snapshots (slave)
  (dolist (locale '("C" "C.UTF-8"))
    (dolist (mode-args '(("raw") ("cooked") ("-raw") ("-cooked")
                         ("sane") ("pass8") ("-pass8") ("litout")
                         ("-litout")))
      (multiple-value-bind (g-rc g-a-from-gnu g-ours-a g-g)
          (snapshot-a *gnu-stty* mode-args slave locale)
        (declare (ignore g-ours-a))
        (multiple-value-bind (o-rc o-a-from-gnu o-ours-a o-g)
            (snapshot-a *ours-stty* mode-args slave locale)
          (assert-eq (format nil "snapshot-rc ~a ~s" locale mode-args)
                     g-rc o-rc)
          (assert-eq (format nil "snapshot-state ~a ~s" locale
                             mode-args) g-g o-g)
          (assert-eq
           (format nil "snapshot-gnu-a ~a ~s" locale mode-args)
           g-a-from-gnu o-a-from-gnu)
          (assert-eq
           (format nil "snapshot-our-a ~a ~s" locale mode-args)
           o-a-from-gnu o-ours-a))))))

;; 2. -g round-trip property tests across varied combinations
(defun check-g-round-trips (slave)
  (let ((combos '(("sane" "raw" "-echo")
                  ("sane" "-echo" "echonl" "cr3")
                  ("sane" "tab3" "intr" "^G")
                  ("sane" "erase" "^H" "min" "3" "time" "7")
                  ("sane" "-icrnl" "inlcr" "pass8")
                  ("raw" "echonl" "tab3")
                  ("sane" "cr3" "intr" "^G" "-icrnl")
                  ("sane" "erase" "^H" "pass8" "-echo")
                  ("sane" "min" "3" "time" "7" "inlcr")
                  ("raw" "intr" "^G" "pass8")
                  ("sane" "echonl" "-icrnl" "min" "3" "time" "7")
                  ("sane" "cr3" "erase" "^H" "-echo"))))
    (loop for combo in combos
          for trial from 0
          do (run-stty *gnu-stty* '("sane" "38400") slave)
             (run-stty *gnu-stty* combo slave)
             (let ((saved-g (saved-state *gnu-stty* slave))
                   (saved-o (saved-state *ours-stty* slave)))
               (assert-eq (format nil "g-save trial ~d" trial) saved-g
                          saved-o)
               (run-stty *gnu-stty*
                         '("raw" "-echo" "min" "9" "time" "4") slave)
               (let ((rc-rest
                      (run-stty *ours-stty* (list saved-o) slave)))
                 (assert-eq (format nil "g-restore rc trial ~d" trial)
                            0 rc-rest))
               (let ((after-g (saved-state *gnu-stty* slave))
                     (after-o (saved-state *ours-stty* slave)))
                 (assert-eq (format nil "g-roundtrip gnu ~d" trial)
                            saved-g after-g)
                 (assert-eq (format nil "g-roundtrip our ~d" trial)
                            saved-o after-o))))))

;; 3. rows / cols / columns / size on pty
(defun check-window-sizes (slave)
  (dolist (spec '((24 80 "cols") (40 132 "columns") (50 100 "cols")))
    (destructuring-bind (rows cols flag) spec
      (run-stty *gnu-stty* '("rows" "12" "columns" "40") slave)
      (let ((rc (run-stty *ours-stty*
                          (list "rows" (princ-to-string rows)
                                flag (princ-to-string cols))
                          slave)))
        (assert-eq (format nil "winsize rc ~dx~d" rows cols) 0 rc))
      (let ((g-size
             (nth-value 1 (run-stty *gnu-stty* '("size") slave)))
            (o-size
             (nth-value 1 (run-stty *ours-stty* '("size") slave))))
        (assert-eq (format nil "winsize value ~dx~d" rows cols)
                   (format nil "~d ~d~%" rows cols) g-size)
        (assert-eq (format nil "winsize size-cmd ~dx~d" rows cols)
                   g-size o-size)))))

;; 4. speed / ispeed / ospeed on pty (including fractional rounding
;; slop boundaries)
(defun check-speeds (slave)
  (dolist (sp-args '(("9600")
                     ("115200")
                     ("38400")
                     ("ispeed" "19200" "ospeed" "38400")
                     ("ispeed" "9599.51" "speed")
                     ("ispeed" "9601.50" "speed")))
    (run-stty *gnu-stty* '("sane" "38400") slave)
    (multiple-value-bind (rc-g out-g)
        (run-stty *gnu-stty* sp-args slave)
      (let ((g-sp
             (nth-value 1 (run-stty *gnu-stty* '("speed") slave))))
        (run-stty *gnu-stty* '("sane" "38400") slave)
        (multiple-value-bind (rc-o out-o)
            (run-stty *ours-stty* sp-args slave)
          (let ((o-sp
                 (nth-value 1 (run-stty *ours-stty* '("speed") slave)))
                (o-sp-gnu
                 (nth-value 1 (run-stty *gnu-stty* '("speed") slave))))
            (assert-eq (format nil "speed rc ~s" sp-args) rc-g rc-o)
            (assert-eq (format nil "speed out ~s" sp-args) out-g out-o)
            (assert-eq (format nil "speed readout ~s" sp-args) g-sp
                       o-sp)
            (assert-eq (format nil "speed kernel ~s" sp-args) g-sp
                       o-sp-gnu)))))))

;; 5. Control chars (^? -> DEL 127, ^@ -> VDISABLE/<undef>) and empty
;; -g token rejection
(defun check-control-chars (slave)
  (run-stty *gnu-stty* '("sane" "erase" "^?" "intr" "^@") slave)
  (let ((g-cc-a (nth-value 1 (run-stty *gnu-stty* '("-a") slave)))
        (g-cc-g (nth-value 1 (run-stty *gnu-stty* '("-g") slave))))
    (run-stty *gnu-stty* '("sane") slave)
    (let ((rc
           (run-stty *ours-stty* '("erase" "^?" "intr" "^@") slave)))
      (assert-eq "cc ^? ^@ rc" 0 rc))
    (let ((o-cc-a (nth-value 1 (run-stty *ours-stty* '("-a") slave)))
          (o-cc-g (nth-value 1 (run-stty *ours-stty* '("-g") slave))))
      (assert-eq "cc ^? ^@ -a" g-cc-a o-cc-a)
      (assert-eq "cc ^? ^@ -g" g-cc-g o-cc-g))
    (let* ((parts (split-colons g-cc-g))
           (bad (format nil "~{~a~^:~}"
                        (append (subseq parts 0 4) (list "")
                                (subseq parts 5))))
           (rc-g (run-stty *gnu-stty* (list bad) slave))
           (rc-o (run-stty *ours-stty* (list bad) slave)))
      (assert-eq "empty -g token rc" rc-g rc-o))))

(defun run-all-tests ()
  (sb-alien:with-alien ((master sb-alien:int)
                        (slave sb-alien:int))
    (assert (zerop (%openpty (sb-alien:addr master)
                             (sb-alien:addr slave)
                             (sb-sys:int-sap 0)
                             (sb-sys:int-sap 0)
                             (sb-sys:int-sap 0))))
    (unwind-protect
         (progn
           (check-mode-snapshots slave)
           (check-g-round-trips slave)
           (check-window-sizes slave)
           (check-speeds slave)
           (check-control-chars slave))
      (sb-posix:close master)
      (sb-posix:close slave)))
  (format t "tests/stty: ~d passed, ~d failed~%" *passed* *failed*)
  (sb-ext:exit :code (if (zerop *failed*) 0 1) :abort t))

(run-all-tests)

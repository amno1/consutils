;;; test-printf.lisp
;;; Copyright (C) 2026  Arthur Miller

;;; Compare the printf subset in stat/src/printf.cl with libc's snprintf for
;;; every combination of the kept flags, a set of widths and precisions, and
;;; edge values, in the C locale and in a locale that groups digits.
;;;
;;; Run from the consutils directory:
;;;   sbcl --script stat/tests/test-printf.lisp

(require :asdf)
(push (uiop:getcwd) asdf:*central-registry*)
(push (merge-pathnames "stat/" (uiop:getcwd)) asdf:*central-registry*)
(handler-bind ((warning #'muffle-warning))
  (let ((*compile-verbose* nil)
        (*load-verbose* nil))
    (asdf:load-system "stat/api")))

(in-package :stat.api)

(sb-alien:define-alien-routine ("snprintf" c-long) sb-alien:int
  (str sb-sys:system-area-pointer)
  (size sb-alien:unsigned-long)
  (fmt sb-alien:c-string)
  (val sb-alien:long))

(sb-alien:define-alien-routine ("snprintf" c-ulong) sb-alien:int
  (str sb-sys:system-area-pointer)
  (size sb-alien:unsigned-long)
  (fmt sb-alien:c-string)
  (val sb-alien:unsigned-long))

(sb-alien:define-alien-routine ("snprintf" c-string-arg) sb-alien:int
  (str sb-sys:system-area-pointer)
  (size sb-alien:unsigned-long)
  (fmt sb-alien:c-string)
  (val sb-alien:c-string))

(defvar *checks* 0)
(defvar *failures* 0)

(defun libc-result (function format value)
  (let ((buf (make-array 512 :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (buf)
      (let ((n (funcall function (sb-sys:vector-sap buf) 512 format value)))
        (map 'string #'code-char (subseq buf 0 n))))))

(defun lisp-result (thunk)
  (setf (fill-pointer consutils.common:*out*) 0)
  (let* ((n (funcall thunk))
         (end (fill-pointer consutils.common:*out*))
         (text (map 'string #'code-char
                    (subseq consutils.common:*out* 0 end))))
    (setf (fill-pointer consutils.common:*out*) 0)
    (unless (= n end)
      (format t "length ~d reported, ~d written~%" n end))
    text))

(defun check (format expected actual)
  (incf *checks*)
  (unless (string= expected actual)
    (when (< (incf *failures*) 20)
      (format t "FAIL ~s: libc ~s, lisp ~s~%" format expected actual))))

(defun flag-sets (flags)
  "Return every subset of the characters of FLAGS, as strings."
  (if (zerop (length flags))
      (list "")
      (loop for rest in (flag-sets (subseq flags 1))
            collect rest
            collect (concatenate 'string (subseq flags 0 1) rest))))

(defun prefixes (flags)
  (loop for set in (flag-sets flags)
        nconc (loop for width in '("" "1" "2" "5" "12" "30")
                    nconc (loop for precision
                                  in '("" "." ".0" ".1" ".5" ".12" ".25")
                                collect (format nil "%~a~a~a"
                                                set width precision)))))

(defun run-numbers (flags values libc conversion emit)
  (dolist (prefix (prefixes flags))
    (dolist (value values)
      (let ((format (concatenate 'string prefix conversion)))
        (check (list format value)
               (libc-result libc format value)
               (lisp-result (lambda () (funcall emit prefix value))))))))

(defun run-all ()
  (let ((signed (list 0 1 -1 7 8 42 -1000 1234567 -123456789
                      (1- (expt 2 63)) (- (expt 2 63))))
        (unsigned (list 0 1 7 8 15 16 255 1000 1234567 123456789012
                        (1- (expt 2 64)))))
    (run-numbers "'-+ 0" signed #'c-long "ld" #'%emit-int)
    (run-numbers "'-0" unsigned #'c-ulong "lu" #'%emit-uint)
    (run-numbers "-#0" unsigned #'c-ulong "lo" #'%emit-oct)
    (run-numbers "-#0" unsigned #'c-ulong "lx" #'%emit-hex)
    ;; The flags the numeric emitters drop must make no difference.
    (check "%#+ 5lu" (libc-result #'c-ulong "%5lu" 3)
           (lisp-result (lambda () (%emit-uint "%#+ 5" 3))))
    (dolist (prefix (prefixes "-0"))
      (dolist (value '("" "a" "abcdef" "a longer string than the width"))
        (let ((format (concatenate 'string prefix "s")))
          (check (list format value)
                 (libc-result #'c-string-arg format value)
                 (lisp-result
                  (lambda () (%emit-string prefix value)))))))
    (dolist (prefix (prefixes "-+ 0"))
      (unless (find #\. prefix)
        (check (list prefix "minus zero")
               (let ((buf (concatenate 'string prefix "ld")))
                 ;; "-0" is what printf makes of -0.25 with "%.0f".
                 (let ((text (libc-result #'c-long buf -1)))
                   (substitute #\0 #\1 text :from-end t :count 1)))
               (lisp-result (lambda () (%emit-minus-zero prefix))))))))

(dolist (locale '("C" "en_US.UTF-8" "de_DE.UTF-8" "sv_SE.UTF-8" "hi_IN.UTF-8"))
  (cond ((%setlocale +lc-all+ locale)
         (let ((before *checks*))
           (run-all)
           (format t "~a: ~d checks~%" locale (- *checks* before))))
        (t (format t "~a: not installed, skipped~%" locale))))

(format t "~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (zerop *failures*) 0 1))

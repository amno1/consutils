;;; wc-driver.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; High-level CLI driver coordinating file processing and output formatting.

;;; Code:

#-sbcl
(error "This file requires SBCL compiler.")

(in-package :wordcount.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (type (or null function) *each-result*))
(defvar *each-result* nil
  "NIL, or a function that WC calls with each result once it is counted.")

(declaim (type (or null function) *before-error*))
(defvar *before-error* nil
  "NIL, or a function to call before a message about an input is written.")

(defun %wc-result (wanted counts path)
  "Return the WANTED ones of COUNTS, followed by PATH if there is one."
  (nconc (loop for count in counts
               for keep in wanted
               when keep
                 collect count)
         (if path (list path) nil)))

(defun %wc-failed (label what)
  "Say that counting LABEL failed because of WHAT; return NIL."
  (format *error-output* "wc: ~a: ~a~%" label what)
  nil)

(defun %wc-counted (label lines words chars bytes err)
  "Return the counts.  If ERR stopped them from being complete, the second value
is a list of LABEL and ERR."
  ;; The counts are boxed in a list.  A count that stops short is kept, as wc
  ;; does.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (values (list lines words chars bytes) (and err (list label err))))

(defun %wc-stream (count label)
  "Return the lines, words, chars and bytes of standard input, and what went
wrong if it failed; the counts are NIL if there are none.

COUNT is the function that counts a descriptor and LABEL names the input."
  (declare (type function count))
  (handler-case
      (multiple-value-bind (lines words chars bytes err) (funcall count 0)
        (%wc-counted label lines words chars bytes err))
    (error (e) (values nil (list label e)))))

(defun %wc-file (count path close-fd)
  "Return the lines, words, chars and bytes of the file PATH, and what went
wrong if it failed; the counts are NIL if it does not open.

COUNT is the function that counts a descriptor, and CLOSE-FD says whether to
close it again."
  (declare (type function count)
           (type simple-string path))
  (handler-case
      (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
        (unwind-protect
             (multiple-value-bind (lines words chars bytes err)
                 (funcall count fd)
               (%wc-counted path lines words chars bytes err))
          (when close-fd
            (sb-posix:close fd))))
    (sb-posix:syscall-error (e)
      (values nil
              (list path (sb-int:strerror (sb-posix:syscall-errno e)))))
    (error (e) (values nil (list path e)))))

(defun %wc-take (counts problem wanted path)
  "Return the result for PATH, or NIL if there are no COUNTS.

The result is handed to *EACH-RESULT* before PROBLEM, a list of a label and
what went wrong with it, is reported.  WANTED says which counts to keep."
  ;; GNU wc writes the counts of a file before the message of a read error.
  (let ((result (and counts (%wc-result wanted counts path))))
    (let ((each *each-result*))
      (when (and result each)
        (funcall each result)))
    (when problem
      (let ((before *before-error*))
        (when before
          (funcall before)))
      (apply #'%wc-failed problem))
    result))

(defun %wc-inputs (count file-list wanted close-fd)
  "Count FILE-LIST, or standard input; return the results and an error flag."
  (declare (type function count))
  (if (null file-list)
      (multiple-value-bind (counts problem)
          (%wc-stream count "'standard input'")
        (let ((result (%wc-take counts problem wanted "")))
          (values (and result (list result))
                  (and problem t))))
      (loop with errors = nil
            with results = nil
            for path of-type simple-string in file-list
            do (multiple-value-bind (counts problem)
                   (if (string= path "-")
                       (%wc-stream count "-")
                       (%wc-file count path close-fd))
                 (when problem (setf errors t))
                 (let ((result (%wc-take counts problem wanted path)))
                   (when result (push result results))))
            finally (return (values (nreverse results) errors)))))

(defun wc (file-list &key count-lines count-words count-characters count-bytes
                       (char-mode :chars)
                       (utf8 :auto)
                       (posixly-correct :auto)
                       (implementation :auto)
                       (number-threads (min 8 (ncpus)))
                       (chunk-size +default-chunk-size+)
                       debug
                       (close-fd t))
  "Process FILE-LIST counting lines, words, characters, and bytes.
   Returns (VALUES RESULTS ANY-ERRORS-P)."
  (multiple-value-bind (env-utf8 env-strict env-posixly)
      (resolve-wc-environment
       (case utf8
         (:auto (if (eq char-mode :chars-strict) :utf8-strict nil))
         ((nil) :ascii)
         (otherwise :utf8))
       posixly-correct)
    (let* ((resolved-utf8 (if (eq utf8 :auto) env-utf8 (not (null utf8))))
           (resolved-posixly (if (eq posixly-correct :auto)
                                 env-posixly
                                 (not (null posixly-correct))))
           (resolved-char-mode
             (cond ((or env-strict (eq char-mode :chars-strict)) :chars-strict)
                   ((and count-characters resolved-utf8 (not (null char-mode)))
                    :chars-strict)
                   (t nil)))
           (impl (resolve-implementation implementation))
           (mask (make-dispatch-mask count-lines count-words
                                     count-characters)))
      (declare (type (unsigned-byte 3) mask)
               (type (member :generic :avx2 :avx512) impl)
               (type fixnum number-threads)
               (type fixnum chunk-size))
      (when debug
        (format *error-output* "wc: using ~(~a~) implementation~%" impl))
      (%wc-inputs (lambda (fd)
                    (process-fd fd mask resolved-char-mode impl number-threads
                                chunk-size resolved-utf8 resolved-posixly))
                  file-list
                  (list count-lines count-words count-characters count-bytes)
                  close-fd))))

;;; wc-driver.cl ends here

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

(defun %wc-stream (count label)
  "Return the lines, words, chars and bytes of standard input, or NIL.

COUNT is the function that counts a descriptor and LABEL names the input."
  (declare (type function count))
  (handler-case
      (multiple-value-bind (lines words chars bytes err) (funcall count 0)
        (if err
            (%wc-failed label err)
            (list lines words chars bytes)))
    (error (e) (%wc-failed label e))))

(defun %wc-file (count path close-fd)
  "Return the lines, words, chars and bytes of the file PATH, or NIL.

COUNT is the function that counts a descriptor, and CLOSE-FD says whether to
close it again."
  (declare (type function count)
           (type simple-string path))
  (handler-case
      (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
        (unwind-protect
             (multiple-value-bind (lines words chars bytes err)
                 (funcall count fd)
               (if err
                   (%wc-failed path err)
                   (list lines words chars bytes)))
          (when close-fd
            (sb-posix:close fd))))
    (sb-posix:syscall-error (e)
      (%wc-failed path (sb-int:strerror (sb-posix:syscall-errno e))))
    (error (e) (%wc-failed path e))))

(defun %wc-inputs (count file-list wanted close-fd)
  "Count FILE-LIST, or standard input; return the results and an error flag."
  (declare (type function count))
  (if (null file-list)
      (let ((counts (%wc-stream count "standard input")))
        (values (and counts (list (%wc-result wanted counts "")))
                (not counts)))
      (loop with errors = nil
            for path of-type simple-string in file-list
            for counts = (if (string= path "-")
                             (%wc-stream count "-")
                             (%wc-file count path close-fd))
            if counts
              collect (%wc-result wanted counts path) into results
            else
              do (setf errors t)
            finally (return (values results errors)))))

(defun wc (file-list &key count-lines count-words count-characters count-bytes
                       (char-mode :chars)
                       (implementation :auto)
                       (number-threads (min 8 (ncpus)))
                       (chunk-size +default-chunk-size+)
                       debug
                       (close-fd t))
  "Process FILE-LIST counting lines, words, characters, and bytes.
   Returns (VALUES RESULTS ANY-ERRORS-P)."
  (let ((impl (resolve-implementation implementation))
        (mask (make-dispatch-mask count-lines count-words count-characters)))
    (declare (type (unsigned-byte 3) mask)
             (type (member :generic :avx2 :avx512) impl)
             (type fixnum number-threads)
             (type fixnum chunk-size))
    (when debug
      (format *error-output* "wc: using ~(~a~) implementation~%" impl))
    (%wc-inputs (lambda (fd)
                  (process-fd fd mask char-mode impl number-threads
                              chunk-size))
                file-list
                (list count-lines count-words count-characters count-bytes)
                close-fd)))

;;; wc-driver.cl ends here

;; main.cl
;; Copyright (C) 2026  Arthur Miller

;; Author: Arthur Miller <arthur.miller@live.com>
;; Keywords:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Code:

(in-package #:wordcount.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun quote-file-name (name)
  "NAME as wc prints it: quoted only when it holds a newline."
  (declare (type string name))
  (if (find #\Newline name)
      (quote-name name)
      name))

(defun print-count-line (counts path number-width)
  "Print a single line of counts formatted to match GNU wc."
  (when counts
    (format t "~vd" number-width (first counts))
    (dolist (c (rest counts))
      (format t " ~vd" number-width c))
    (when (and path (> (length (the string path)) 0))
      (format t " ~a" (quote-file-name path)))
    (terpri)))

(defun %input-status (file)
  "Return the status of the input FILE, or NIL if there is none.  A FILE of NIL
or \"-\" means standard input."
  (if (or (null file) (equal file "-"))
      (fd-status 0)
      (path-status file)))

(defun %width-of (files)
  "Compute the field width for the counts of FILES as wc.c does."
  (declare (type list files))
  ;; The sum of the sizes can be a bignum, and it is added up once per run.
  (declare (notinline + file-status-size))
  ;; An input with no status, such as a missing file, adds nothing.
  (loop with minimum-width = 1
        with regular-total = 0
        for file in files
        for status = (%input-status file)
        when status
          do (if (mode-type-p (file-status-mode status) +s-ifreg+)
                 (incf regular-total (file-status-size status))
                 (setf minimum-width 7))
        finally (return (max minimum-width
                             (length (write-to-string regular-total
                                                      :base 10
                                                      :radix nil))))))

(declaim (ftype (function (list fixnum t t t) (values fixnum &optional))
                compute-number-width))
(defun compute-number-width
    (files n-counters total-mode files0-from-pipe-p files0-from-supplied-p)
  "Compute field width for counts according to GNU wc rules."
  (declare (type list files)
           (type fixnum n-counters))
  (cond
    ((eq total-mode :only) 1)
    (files0-from-pipe-p 1)
    ((and files0-from-supplied-p (null files)) 1)
    ((and (<= (length files) 1) (= n-counters 1)) 1)
    ;; No operand at all means standard input.
    (t (%width-of (or files (list nil))))))

(defun %wanted-counts (config)
  "Return which of lines, words, chars and bytes CONFIG asks for."
  (let* ((lines (cli-config-count-lines config))
         (words (cli-config-count-words config))
         (chars (cli-config-count-chars config))
         (bytes (cli-config-count-bytes config))
         (default (not (or lines words chars bytes))))
    (list (or default lines) (or default words) chars (or default bytes))))

(defun %selected (wanted counts)
  "Return those of the four COUNTS that WANTED asks for."
  (loop for count in counts
        for keep in wanted
        when keep
          collect count))

(defun %print-total-p (config)
  "Return true if CONFIG asks for a line of totals."
  (case (cli-config-total-mode config)
    ((:always :only) t)
    (:auto (if (cli-config-files0-from-supplied-p config)
               (> (cli-config-files0-from-count config) 1)
               (> (length (cli-config-files config)) 1)))
    (t nil)))

(defun %print-total (config counts width)
  "Print the line of totals COUNTS."
  (print-count-line counts
                    (if (eq (cli-config-total-mode config) :only) nil "total")
                    width))

(defun %add-counts (totals wanted counts)
  "Add the selected COUNTS of one file to the four TOTALS."
  ;; A total can be a bignum, and it is added up once per file.
  (declare (notinline +))
  (loop for cell on totals
        for keep in wanted
        when keep
          do (setf (car cell) (+ (car cell) (pop counts)))))

(defconstant +largest-total+ (1- (expt 2 64))
  "The largest total that is printed, as in GNU wc.")

(defun %cap-totals (totals wanted)
  "Lower each of the TOTALS in WANTED that is too large to +LARGEST-TOTAL+ and
report it.  Return true if there was one."
  ;; The totals can be bignums.
  (declare (notinline >))
  (loop with capped = nil
        for cell on totals
        for keep in wanted
        for name in '("lines" "words" "characters" "bytes")
        when (and keep (> (car cell) +largest-total+))
          do (let ((before *before-error*))
               (when before
                 (funcall before)))
             (format *error-output* "wc: total ~a: ~a~%"
                     name (strerror sb-posix:eoverflow))
             (setf (car cell) +largest-total+
                   capped t)
        finally (return capped)))

(defun %take-result (config wanted width totals result)
  "Print the line of RESULT and add its counts to TOTALS."
  (let ((counts (butlast result)))
    (when (cli-config-print-per-file config)
      (print-count-line counts (car (last result)) width))
    (%add-counts totals wanted counts)))

(defun %count-inputs (config wanted utf8-p strict-p posixly-p)
  "Count the inputs of CONFIG; return true if any failed.

WANTED says which counts to work out.  UTF8-P, STRICT-P and POSIXLY-P are what
the environment asks for."
  (let ((files (cli-config-files config)))
    (nth-value
     1
     (wc files :count-lines (first wanted)
               :count-words (second wanted)
               :count-characters (third wanted)
               :count-bytes (fourth wanted)
               :char-mode (cond ((or (cli-config-utf8-strict config)
                                     strict-p
                                     (and (third wanted) utf8-p))
                                 :chars-strict)
                                (t nil))
               :utf8 (not (null (or utf8-p strict-p
                                    (cli-config-utf8-strict config))))
               :posixly-correct posixly-p
               :implementation (cli-config-implementation config)
               :number-threads (cli-config-number-threads config)
               :chunk-size (cli-config-chunk-size config)
               :debug (cli-config-debug config)
               :close-fd (or (and files (cdr files))
                             (cli-config-files0-from-supplied-p config))))))

(defun %count-files (config wanted width)
  "Count and print the inputs of CONFIG; return true if any failed."
  (let ((totals (list 0 0 0 0))
        (threads (cli-config-number-threads config)))
    (when (> threads 1)
      (ensure-worker-pool threads (cli-config-chunk-size config)))
    (multiple-value-bind (utf8-p strict-p posixly-p)
        (resolve-wc-environment (cli-config-encoding config) :auto)
      (let* ((*each-result*
               (lambda (result)
                 (%take-result config wanted width totals result)))
             (errors
               (%count-inputs config wanted utf8-p strict-p posixly-p)))
        (cond ((%print-total-p config)
               (let ((capped (%cap-totals totals wanted)))
                 (%print-total config (%selected wanted totals) width)
                 (or capped errors)))
              (t errors))))))

(defun %run-wc (config)
  "Do what CONFIG asks and return the exit status."
  (let* ((files (cli-config-files config))
         (from-p (cli-config-files0-from-supplied-p config))
         (wanted (%wanted-counts config))
         (width (compute-number-width
                 files (count-if #'identity wanted)
                 (cli-config-total-mode config)
                 (and from-p (cli-config-files0-from-pipe-p config))
                 from-p))
         (status (if (cli-config-files0-from-err config) 1 0)))
    (cond
      ;; --files0-from yielded no files: only a total, if one is wanted.
      ((and (null files) from-p)
       (when (%print-total-p config)
         (%print-total config (%selected wanted (list 0 0 0 0)) width))
       status)
      (t (if (%count-files config wanted width) 1 status)))))

(defun %close-standard-input (config)
  "Close standard input if CONFIG read it; return the exit status."
  (let ((files (cli-config-files config)))
    (handler-case
        (progn
          (when (or (and (null files)
                         (not (cli-config-files0-from-supplied-p config)))
                    (member "-" files :test #'equal))
            (sb-posix:close 0))
          0)
      (sb-posix:syscall-error (e)
        (format *error-output* "wc: -: ~a~%"
                (strerror (sb-posix:syscall-errno e)))
        1))))

(defun %write-pending (text)
  "Write what the string stream TEXT holds.  Stop wc if that fails."
  ;; GNU wc writes line by line, so it does not get past a failed write.
  (unless (eql 0 (write-names (get-output-stream-string text)))
    (throw 'write-failed 1)))

(defun %run-and-write (config)
  "Run wc as CONFIG asks, write what it printed and return the exit status."
  ;; The output is written in one piece, unless a message has to follow some
  ;; of it.
  (catch 'write-failed
    (let* ((text (make-string-output-stream))
           (*before-error* (lambda () (%write-pending text)))
           (status (let ((*standard-output* text))
                     (%run-wc config)))
           (written (write-names (get-output-stream-string text))))
      (max (the fixnum status)
           (the fixnum written)
           (the fixnum (%close-standard-input config))))))

(define-main ("wc" :handle-interrupt nil
                   :extra-handlers ((with-user-abort:user-abort ()
                                    (terpri) 130)))
  (with-user-abort:with-user-abort
    (%run-and-write (parse-cli-args (rest sb-ext:*posix-argv*)))))

;; tools/save-program.lisp reads this when it saves the program.
(setf (get 'main :code-order) (code-order))

;;; main.cl ends here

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

(in-package :wc)

(declaim (optimize (speed 3) (safety 1)))

(defun quote-file-name (name)
  "Quote filenames containing newlines using shell $'\\n' escaping, matching
GNU wc."
  (with-cstrings (name)
    (if (find #\Newline name)
        (let ((parts nil)
              (start 0))
          (loop for pos = (position #\Newline name :start start)
                while pos
                do (push (subseq name start pos) parts)
                   (setf start (1+ pos)))
          (push (subseq name start) parts)
          (format nil "'~{~a~^'$'\\n''~}'" (nreverse parts)))
        name)))

(defun print-count-line (counts path number-width)
  "Print a single line of counts formatted to match GNU wc."
  (when counts
    (format t "~vd" number-width (first counts))
    (dolist (c (rest counts))
      (format t " ~vd" number-width c))
    (when (and path (> (length (the string path)) 0))
      (format t " ~a" (quote-file-name path)))
    (terpri)))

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
    ((or (null files) (zerop (length files)))
     (if (or files0-from-supplied-p (= n-counters 1)) 1 7))
    ((and (= (length files) 1) (= n-counters 1))
     1)
    (t
     (let ((minimum-width 1)
           (regular-total 0))
       (declare (type fixnum minimum-width regular-total))
       (dolist (file files)
         (cond
           ((or (null file) (equal file "-"))
            (setf minimum-width 7))
           (t
            (let ((st (ignore-errors (sb-posix:stat file))))
              (when st
                (if (= (logand (the (unsigned-byte 32) (sb-posix:stat-mode st))
                               #o170000) #o100000)
                    (incf regular-total (the fixnum (sb-posix:stat-size st)))
                    (setf minimum-width 7)))))))
       (let ((width 1))
         (declare (type fixnum width))
         (loop while (>= regular-total 10) do
               (incf width)
               (setf regular-total (floor regular-total 10)))
         (max width minimum-width))))))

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
  ;; The totals are boxed in a list.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for cell on totals
        for keep in wanted
        when keep
          do (setf (car cell)
                   (+ (the (unsigned-byte 62) (car cell))
                      (the fixnum (pop counts))))))

(defun %count-files (config wanted width)
  "Count and print the inputs of CONFIG; return true if any failed."
  (let ((files (cli-config-files config))
        (totals (list 0 0 0 0))
        (threads (cli-config-number-threads config))
        (chunk (cli-config-chunk-size config)))
    (when (> threads 1)
      (ensure-worker-pool threads chunk))
    (multiple-value-bind (results errors)
        (wc files :count-lines (first wanted)
                  :count-words (second wanted)
                  :count-characters (third wanted)
                  :count-bytes (fourth wanted)
                  :char-mode (cond ((cli-config-utf8-strict config)
                                    :chars-strict)
                                   ((third wanted) :chars))
                  :implementation (cli-config-implementation config)
                  :number-threads threads
                  :chunk-size chunk
                  :debug (cli-config-debug config)
                  :close-fd (or (and files (cdr files))
                                (cli-config-files0-from-supplied-p config)))
      (dolist (result results)
        (let ((counts (butlast result)))
          (when (cli-config-print-per-file config)
            (print-count-line counts (car (last result)) width))
          (%add-counts totals wanted counts)))
      (when (%print-total-p config)
        (%print-total config (%selected wanted totals) width))
      errors)))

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

(defun %run-and-write (config)
  "Run wc as CONFIG asks, write what it printed and return the exit status."
  ;; The status of %run-wc is not typed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((status 0)
         (text (with-output-to-string (*standard-output*)
                 (setf status (%run-wc config)))))
    (max status (write-names text))))

(define-main ("wc" :handle-interrupt nil
                   :extra-handlers ((user-abort () (terpri) 130)))
  (with-user-abort
    (%run-and-write (parse-cli-args (rest sb-ext:*posix-argv*)))))

;;; main.cl ends here

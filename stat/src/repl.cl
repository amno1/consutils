;;; repl.cl -- stat as Lisp functions
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:stat.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %stat-one-fs (file format escapes-p delim dereference)
  "Print the status of the file system of FILE; return true on success."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((info (stat.api:query-statfs file)))
    (and info
         (not (stat.api:print-formatted
               format t escapes-p delim file info dereference)))))

(defun %stat-one-file (file formats mask escapes-p delim dereference cached)
  "Print the status of FILE; return true on success.

FORMATS is a cons of the format for most files and the one for devices."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((info (stat.api:query-statx file dereference (or cached :default)
                                    mask)))
    (and info
         (let ((type (stat.api:mode-type (stat.api:statx-info-mode info))))
           (not (stat.api:print-formatted
                 (if (or (= type stat.api:+s-ifblk+)
                         (= type stat.api:+s-ifchr+))
                     (cdr formats)
                     (car formats))
                 nil escapes-p delim file info dereference))))))

(defun stat:stat (files &key dereference file-system format printf terse cached
                             (stream *standard-output*))
  "Display file or file system status for FILES (string or list of strings) to
STREAM. Supports -L DEREFERENCE, -f FILE-SYSTEM, -c FORMAT, --printf PRINTF,
-t TERSE, and --cached. Returns T if all files succeeded."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((stat.api:*exit-on-error* nil)
        (stat.api:*out-stream* stream)
        (chosen (or printf format))
        ;; The default formats end their own lines.
        (delim (if (and format (not printf)) (string #\Newline) ""))
        (ok t))
    (stat.api:with-run-caches
      (let* ((plain (or chosen
                        (stat.api:default-format file-system terse nil)))
             (formats (cons plain
                            (or chosen
                                (stat.api:default-format
                                 file-system terse t))))
             (mask (stat.api:format-to-mask plain)))
        (dolist (file (conslib.lisp:ensure-list files))
          (unless (if file-system
                      (%stat-one-fs file plain (not (null printf)) delim
                                    dereference)
                      (%stat-one-file file formats mask (not (null printf))
                                      delim dereference cached))
            (setf ok nil)))))
    (stat.api:out-flush)
    ok))

(defun stat:stat-string (files &rest options)
  "Return what STAT writes for FILES, as a string.

OPTIONS are the keyword arguments of STAT other than STREAM."
  (with-output-to-string (out)
    (apply #'stat:stat files :stream out options)))

;;; repl.cl ends here

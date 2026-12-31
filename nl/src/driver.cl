;;; driver.cl -- run nl over its files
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

;;; This file opens each input and passes it to NUMBER-FD.  RUN returns the
;;; exit status and does not exit the process.

;;; Code:

(in-package #:nl.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %open-input (file)
  "Open FILE and return its descriptor.  \"-\" means standard input.
If FILE cannot be opened, print an error and return NIL."
  (declare (type string file))
  (with-cstrings (file)
    (if (string= file "-")
        0
        (handler-case (sb-posix:open file sb-posix:o-rdonly)
          (sb-posix:syscall-error (e)
            (diag "~a: ~a" (quotef-arg file)
                  (strerror (sb-posix:syscall-errno e)))
            nil)))))

(defun %number-input (numberer fd name)
  "Number the lines of the descriptor FD with NUMBERER.

NAME is the file name for error messages.
Returns NIL if reading failed, and true otherwise."
  (declare (type numberer numberer)
           (type fixnum fd)
           (type string name))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (kind errno) (number-fd numberer fd)
    (case kind
      (:write (diag "write error: ~a" (strerror errno))
              (throw 'nl-exit 1))
      (:overflow (diag "line number overflow")
                 (throw 'nl-exit 1))
      (:read (diag "~a: ~a" (quotef-arg name) (strerror errno))
             nil)
      (t t))))

(defun %number-file (numberer file)
  "Number the lines of FILE.  Returns true if there was no error."
  (declare (type numberer numberer)
           (type string file))
  ;; The file name is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; With standard input closed, a file can be opened as descriptor 0, so
  ;; the name tells whether it is standard input.
  (let ((fd (%open-input file)))
    (when fd
      (unwind-protect (%number-input numberer fd file)
        (unless (string= file "-")
          (sb-posix:close fd))))))

(defun run (config &key close-stdin)
  "Number the files in CONFIG and return the exit status.

CLOSE-STDIN is true to close standard input at the end, if it was used."
  (declare (type nl-config config))
  (catch 'nl-exit
    (let ((files (or (nl-config-files config) (list "-")))
          (numberer (nl-config-numberer config)))
      (start-numbering numberer 1)
      (unwind-protect
           (loop with status of-type bit = 0
                 for file in files
                 unless (%number-file numberer file)
                   do (setf status 1)
                 finally (when (and close-stdin
                                    (member "-" files :test #'string=))
                           (close-input-or-throw 'nl-exit))
                         (return status))
        (stop-numbering numberer)))))

;;; driver.cl ends here

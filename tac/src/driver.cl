;;; driver.cl -- run tac on the files of the command line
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

;;; The code that the command line runs.  It returns the exit status and does
;;; not exit the process.

;;; Code:

(in-package #:tac.driver)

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
            (diag "failed to open ~a for reading: ~a" (quote-arg file)
                  (strerror (sb-posix:syscall-errno e)))
            nil)))))

(defun %reverse-input (reverser fd name)
  "Reverse the descriptor FD with REVERSER.

NAME is the file name for error messages.
Returns true if there was no error."
  (declare (type reverser reverser)
           (type fixnum fd)
           (type string name))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (kind errno where) (reverse-fd reverser fd)
    (case kind
      (:write (diag "write error: ~a" (strerror errno))
              (throw 'tac-exit 1))
      (:read (diag "~a: read error: ~a" (quotef-arg name) (strerror errno)))
      (:create (diag "failed to create temporary file in ~a: ~a"
                     (quote-arg where) (strerror errno)))
      (:spool (diag "~a: write error: ~a" (quotef-arg where)
                    (strerror errno))))
    (not kind)))

(defun %reverse-file (reverser file)
  "Reverse FILE.  Returns true if there was no error."
  (declare (type reverser reverser)
           (type string file))
  ;; The file name is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; With standard input closed, a file can be opened as descriptor 0, so
  ;; the name tells whether it is standard input.
  (let ((fd (%open-input file))
        (stdinp (string= file "-")))
    (when fd
      (unwind-protect
           (%reverse-input reverser fd
                           (if stdinp "standard input" file))
        (unless stdinp
          (sb-posix:close fd))))))

(defun %finish (reverser status)
  "Write the rest of the output and return STATUS.  Exit if that fails."
  (declare (type reverser reverser)
           (type bit status))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((errno (finish-reversing reverser)))
    (when errno
      (diag "write error: ~a" (strerror errno))
      (throw 'tac-exit 1))
    status))

(defun run (config &key close-stdin)
  "Reverse the files in CONFIG and return the exit status.

CLOSE-STDIN is true to close standard input at the end, if it was used."
  (declare (type tac-config config))
  (catch 'tac-exit
    (let ((files (or (tac-config-files config) (list "-")))
          (reverser (config-reverser config)))
      (start-reversing reverser 1)
      (unwind-protect
           (loop with status of-type bit = 0
                 for file in files
                 unless (%reverse-file reverser file)
                   do (setf status 1)
                 finally (%finish reverser status)
                         (when (and close-stdin
                                    (member "-" files :test #'string=))
                           (close-input-or-throw 'tac-exit))
                         (return status))
        (stop-reversing reverser)))))

;;; driver.cl ends here

;;; driver.cl -- run head over its files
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

;;; Opens each file, prints its header and hands it to HEAD-FD.  RUN does not
;;; exit the process; it returns the status.

;;; Code:

(in-package #:head.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %head-open (config fd name)
  "Copy the part of FD that CONFIG asks for.  NAME is for diagnostics.
Returns true unless the input could not be read."
  (declare (type head-config config)
           (type fixnum fd))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (kind errno)
      (head-fd fd 1 (head-config-count config)
               (and (head-config-lines config) (head-config-delim config))
               (head-config-elide config))
    (case kind
      (:write (throw-write-failed 'head-exit errno))
      (:read (diag "error reading ~a: ~a" (quoteaf-arg name) (strerror errno))
             nil)
      (t t))))

(defun %open-input (file)
  "Return a descriptor of FILE, standard input for '-', or NIL after a
diagnostic."
  (declare (type string file))
  (with-cstrings (file)
    (if (string= file "-")
        0
        (handler-case (sb-posix:open file sb-posix:o-rdonly)
          (sb-posix:syscall-error (e)
            (diag "cannot open ~a for reading: ~a" (quoteaf-arg file)
                  (strerror (sb-posix:syscall-errno e)))
            nil)))))

(defun %head-file (config file headers first)
  "Handle FILE.  HEADERS says to print its header and FIRST that none has been
printed.  Returns whether all went well and whether a header is still due."
  (declare (type head-config config)
           (type string file))
  ;; The file name is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; With standard input closed, a file can be opened as descriptor 0, so the
  ;; name tells whether it is standard input.
  (let* ((fd (%open-input file))
         (stdinp (string= file "-"))
         (name (if stdinp "standard input" file)))
    (if (null fd)
        (values nil first)
        (unwind-protect
             (progn
               (when headers
                 (write-header-or-throw 'head-exit name first))
               (values (%head-open config fd name)
                       (and first (not headers))))
          (unless stdinp
            (sb-posix:close fd))))))

(defun run (config &key close-stdin)
  "Do what CONFIG says and return the exit status.
CLOSE-STDIN closes standard input afterwards if it was read, as the program
does."
  (declare (type head-config config))
  (catch 'head-exit
    (let* ((files (or (head-config-files config) (list "-")))
           (headers (headers-wanted-p (head-config-headers config) files)))
      (loop with first = t
            with status of-type bit = 0
            for file in files
            do (multiple-value-bind (ok still-first)
                   (%head-file config file headers first)
                 (setf first still-first)
                 (unless ok
                   (setf status 1)))
            finally (when (and close-stdin (member "-" files :test #'string=))
                      (close-input-or-throw 'head-exit))
                    (return status)))))

;;; driver.cl ends here

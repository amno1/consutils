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

(in-package :head)

(declaim (optimize (speed 3) (safety 1)))

(defun %write-failed (errno)
  "Report that standard output cannot be written, and give up."
  (diag "error writing 'standard output': ~a" (strerror errno))
  (throw 'head-exit 1))

(defun %write-header (name first)
  "Print the line that comes before the file NAME.  FIRST is true before any
other header."
  (declare (type string name))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((failed (write-string-fd
                 1 (format nil "~:[~%~;~]==> ~a <==~%" first
                           (quote-name name)))))
    (when failed
      (%write-failed failed))))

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
      (:write (%write-failed errno))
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
  (let* ((fd (%open-input file))
         (name (if (eql fd 0) "standard input" file)))
    (if (null fd)
        (values nil first)
        (unwind-protect
             (progn
               (when headers
                 (%write-header name first))
               (values (%head-open config fd name)
                       (and first (not headers))))
          (unless (eql fd 0)
            (sb-posix:close fd))))))

(defun %close-standard-input ()
  "Close standard input, giving up with status 1 if that fails."
  (handler-case (sb-posix:close 0)
    (sb-posix:syscall-error (e)
      (diag "-: ~a" (strerror (sb-posix:syscall-errno e)))
      (throw 'head-exit 1))))

(defun run (config &key close-stdin)
  "Do what CONFIG says and return the exit status.
CLOSE-STDIN closes standard input afterwards if it was read, as the program
does."
  (declare (type head-config config))
  (catch 'head-exit
    (let* ((files (or (head-config-files config) (list "-")))
           (headers (case (head-config-headers config)
                      (:always t)
                      (:never nil)
                      (t (rest files)))))
      (loop with first = t
            with status of-type bit = 0
            for file in files
            do (multiple-value-bind (ok still-first)
                   (%head-file config file (and headers t) first)
                 (setf first still-first)
                 (unless ok
                   (setf status 1)))
            finally (when (and close-stdin (member "-" files :test #'string=))
                      (%close-standard-input))
                    (return status)))))

;;; driver.cl ends here

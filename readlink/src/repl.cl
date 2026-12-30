;;; repl.cl -- readlink as Lisp functions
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

(in-package #:readlink.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun readlink:readlink (files &key canonicalize canonicalize-existing
                                     canonicalize-missing no-newline zero
                                     verbose quoting-style stream)
  "Read symlink value or canonicalized path for FILES (string or list). Returns
the resolved string (or list of strings, or signals an error on failure)."
  (declare (ignore verbose))
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((mode (cond (canonicalize-missing readlink.api:+can-missing+)
                    (canonicalize-existing readlink.api:+can-existing+)
                    (canonicalize readlink.api:+can-all-but-last+)
                    (t nil)))
        (qs (conslib.lisp:quoting-style "readlink" quoting-style
                                        #'readlink.api:match-quoting-style))
        (single-p (stringp files)))
    (labels ((resolve-one (file emit-term)
               (multiple-value-bind (val err)
                   (if mode
                       (readlink.api:canonicalize-path file mode)
                       (readlink.api:read-symlink file))
                 (when err
                   (error "readlink: ~a: ~a" file
                          (conslib.common:strerror err)))
                 (when stream
                   (write-string
                  (if qs
                      (conslib.lisp:quoted-text
                       val (lambda (octets)
                             (readlink.api:quote-string octets qs)))
                      val)
                  stream)
                 (when emit-term
                     (write-char (if zero #\Nul #\Newline) stream)))
                 val)))
      (if single-p
          (resolve-one files (not no-newline))
          (mapcar (lambda (f) (resolve-one f t))
                  (conslib.lisp:ensure-list files))))))

(defun readlink:readlink-string (files &rest options)
  "Return what READLINK writes for FILES, as a string.

OPTIONS are the keyword arguments of READLINK other than STREAM."
  (with-output-to-string (out)
    (apply #'readlink:readlink files :stream out options)))

;;; repl.cl ends here

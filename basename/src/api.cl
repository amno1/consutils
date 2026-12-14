;;; api.cl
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

;;; Pure basename API:
;;; - STRIP-TRAILING-SLASHES  — trim trailing / but keep the root.
;;; - BASE-NAME               — last path component, trailing slashes stripped.
;;; - STRIP-SUFFIX — remove a matching suffix unless it would empty NAME.
;;; - BASENAME                — full POSIX operation, pure (no I/O).
;;;
;;; None of these append a terminator, quote output, or touch any stream;
;;; use OUTPUT-BASENAME / BASENAME-BATCH for I/O.

;;; Code:

(in-package :basename.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Low-level helpers

;;; The core works on index ranges into the argument, like GNU basename works on
;;; pointers into argv: nothing is allocated until a caller asks for a string.

(declaim (inline suffix-end))
(defun suffix-end (string start end suffix)
  "The end of STRING[START,END) once SUFFIX is removed from it, or END when
   SUFFIX is empty, does not match, or would leave nothing."
  (declare (type string string suffix)
           (type fixnum start end))
  ;; Strings may be simple or non-simple.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((slen (length suffix))
         (pos (- end slen)))
    (if (and (plusp slen)
             (> pos start)
             (string= string suffix :start1 pos :end1 end))
        pos
        end)))

(declaim
 (ftype (function (string (or null string)) (values fixnum fixnum &optional))
        basename-range))
(defun basename-range (name suffix)
  "The START and END of the basename of NAME with SUFFIX (a string or NIL)
   removed, as BASENAME defines it."
  (declare (type string name)
           (type (or null string) suffix))
  ;; Strings may be simple or non-simple.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (start end) (base-name-range name)
    (declare (type fixnum start end))
    (if (and suffix
             (not (and (< start end) (path-separator-p (char name start)))))
        (values start (suffix-end name start end suffix))
        (values start end))))

(defun strip-trailing-slashes (path)
  "Remove trailing slashes from PATH, preserving the root directory.

  (strip-trailing-slashes \"a/b//\")  => \"a/b\"
  (strip-trailing-slashes \"/\")     => \"/\"
  (strip-trailing-slashes \"///\")   => \"/\""
  (declare (type string path))
  ;; PATH may be simple or non-simple.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((len (length path))
         (end (strip-slashes-end path 0 len)))
    (if (= end len)
        path
        (subseq path 0 end))))

(defun base-name (name)
  "Return the last component of NAME with trailing slashes stripped.
Mirrors gnulib's base_name via CONSUTILS.COMMON:PROGRAM-BASENAME.

  (base-name \"a/b/c\")  => \"c\"
  (base-name \"a/b/\")   => \"b\"
  (base-name \"/\")      => \"/\"
  (base-name \"//\")     => \"/\"
  (base-name \"\")       => \"\""
  (program-basename name))

(defun strip-suffix (name suffix)
  "Remove SUFFIX from the end of NAME if present, unless NAME consists
entirely of SUFFIX (in which case NAME is returned). Empty suffixes never
strip."
  (declare (type string name suffix))
  ;; Strings may be simple or non-simple.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((len (length name))
         (end (suffix-end name 0 len suffix)))
    (if (= end len)
        name
        (subseq name 0 end))))

;;; Main API
(defun basename (name &key suffix)
  "Return the basename of NAME, optionally stripping SUFFIX.

   Pure library function — does not append a terminator, does not quote,
   does not touch any stream. Mirrors GNU basename's core logic:

   - Directory components and trailing slashes are stripped.
   - SUFFIX is removed when present and NAME's basename is a relative
     path, unless the basename consists entirely of SUFFIX."
  (declare (type string name)
           (type (or null string) suffix))
  ;; Strings may be simple or non-simple.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (start end) (basename-range name suffix)
    (if (and (zerop start) (= end (length name)))
        name
        (subseq name start end))))

;;; api.cl ends here

;;; api.cl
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

;;; File name validation and POSIX portability checking for pathchk.

;;; Code:

(in-package :pathchk.api)

(declaim (optimize (speed 3) (safety 1)))

;; Calling C lstat directly avoids SBCL pathname parsing on `""`, wildcards, or
;; raw octets.

(declaim (ftype (function (string) (values boolean (or null errno) &optional))
                %lstat-raw)
         (ftype (function (cstring fixnum) (values fixnum &optional))
                %component-start %component-end)
         (ftype (function (string t t) (values boolean &optional))
                validate-file-name))

(defun %lstat-raw (path)
  "Call lstat(PATH). Returns (values exists-p errno)."
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (with-file-status (status path nil)
        t)
      (values t 0)
      (values nil (errno))))

(declaim (inline %portable-char-p))
(defun %portable-char-p (c)
  (declare (type character c))
  (let ((code (char-code c)))
    (or (and (>= code (char-code #\A)) (<= code (char-code #\Z)))
        (and (>= code (char-code #\a)) (<= code (char-code #\z)))
        (and (>= code (char-code #\0)) (<= code (char-code #\9)))
        (= code (char-code #\/))
        (= code (char-code #\.))
        (= code (char-code #\_))
        (= code (char-code #\-)))))

(defun %byte-length (string &optional (start 0) (end (length string)))
  "Return how many bytes STRING from START to END is to the system."
  (declare (type cstring string)
           (type fixnum start end))
  ;; The bytes are made anew.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (length (system-octets (subseq string start end))))

(defun %no-leading-hyphen-p (file)
  (with-cstrings (file)
    (let ((len (length file)))
      (loop for i from 0 below len
            when (and (char= (char file i) #\-)
                      (or (zerop i) (char= (char file (1- i)) #\/)))
              do (diag "leading '-' in a component of file name ~a"
                       (quoteaf-arg file))
                 (return-from %no-leading-hyphen-p nil))
      t)))

(defun %character-length (octets)
  "Return how many of OCTETS the character they begin with takes, 1 if they
begin with none."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  ;; Sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; mbstate_t takes 8 bytes in glibc and 128 in the BSDs.
  (sb-alien:with-alien ((state (array sb-alien:unsigned-char 128)))
    (dotimes (i 128)
      (setf (sb-alien:deref state i) 0))
    (let ((r (sb-sys:with-pinned-objects (octets)
               (%mbrlen (sb-sys:vector-sap octets) (length octets)
                        (sb-alien:alien-sap state)))))
      (if (<= 1 r (min 16 (length octets))) r 1))))

(defun %portable-chars-only-p (file)
  (declare (type cstring file))
  ;; Positions in a string of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((bad (position-if-not #'%portable-char-p file)))
    (or (not bad)
        (let ((tail (system-octets (subseq file bad))))
          (diag "non-portable character ~a in file name ~a"
                (quote-string tail :locale 0 (%character-length tail))
                (quoteaf-arg file))
          nil))))

(defun %component-start (file idx)
  (declare (type cstring file)
           (type fixnum idx))
  (let ((len (length file)))
    (loop while (and (< idx len) (char= (char file idx) #\/))
          do (incf idx))
    idx))

(defun %component-end (file start)
  (declare (type cstring file)
           (type fixnum start))
  (let ((len (length file)))
    (loop while (and (< start len) (char/= (char file start) #\/))
          do (incf start))
    start))

(defun %existence (file)
  "Return true if FILE exists, false if it may yet, or :ERROR, diagnosed."
  (declare (type cstring file))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (found err) (%lstat-raw file)
    (cond (found t)
          ((or (/= err sb-posix:enoent) (zerop (length file)))
           (diag-errno err "~a" (quotef-arg file))
           :error)
          (t nil))))

(defun %path-max (file)
  "Return the longest length of FILE's directory, NIL for none, or :ERROR."
  (declare (type cstring file))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((dir (if (and (plusp (length file)) (char= (char file 0) #\/))
                 "/"
                 ".")))
    (clear-errno)
    (let ((size (the fixnum (%pathconf dir +pc-path-max+)))
          (err (errno)))
      (cond ((and (< size 0) (/= err 0))
             (diag-errno err "~a: unable to determine maximum file name length"
                         dir)
             :error)
            ((< size 0) nil)
            (t size)))))

(defun %total-length-ok-p (file basic-p exists)
  "Return true if FILE as a whole is not too long, else diagnose it."
  (declare (type cstring file))
  ;; Limits are generic integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((length (%byte-length file)))
    (if (not (or basic-p (and (not exists) (<= +posix-path-max+ length))))
        t
        (let ((limit (if basic-p +posix-path-max+ (%path-max file))))
          (cond ((eq limit :error) nil)
                ((and limit (<= limit length))
                 (diag "limit ~d exceeded by length ~d of file name ~a"
                       (1- limit) length (quoteaf-arg file))
                 nil)
                (t t))))))

(defun %long-component-p (file)
  "Return true if a component of FILE is longer than POSIX promises to take."
  (declare (type cstring file))
  (loop with i of-type fixnum = (%component-start file 0)
        while (< i (length file))
        do (let ((end (%component-end file i)))
             (when (< +posix-name-max+ (%byte-length file i end))
               (return t))
             (setf i (%component-start file end)))))

(defun %name-max-at (dir name-max)
  "Return the longest name DIR takes, and the limit to use from now on.

NAME-MAX is the limit found last.  Returns NIL after diagnosing an error."
  (declare (type string dir)
           (type fixnum name-max))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (clear-errno)
  (let ((size (the fixnum (%pathconf dir +pc-name-max+)))
        (err (errno)))
    (cond ((>= size 0) (values size nil))
          ((zerop err) (values most-positive-fixnum nil))
          ((= err sb-posix:enoent) (values name-max name-max))
          (t (diag-errno err "~a" (quotef-arg dir))
             nil))))

(defun %component-fits-p (file i name-max)
  "Return the end of the component at I of FILE, or NIL if it is too long."
  ;; The end is returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (type cstring file)
           (type fixnum i)
           (type fixnum name-max))
  (let* ((end (%component-end file i))
         (length (%byte-length file i end)))
    (cond ((< name-max length)
           (diag "limit ~d exceeded by length ~d of file name component ~a"
                 name-max length (quote-arg (subseq file i end)))
           nil)
          (t end))))

(defun %components-ok-p (file basic-p)
  "Return true if no component of FILE is too long, else diagnose it."
  (declare (type cstring file))
  (loop with name-max of-type fixnum = +posix-name-max+
        with known of-type (or null fixnum) = (and basic-p +posix-name-max+)
        with i of-type fixnum = (%component-start file 0)
        while (< i (length file))
        do (if known
               (setf name-max known)
               (multiple-value-bind (limit from-now-on)
                   (%name-max-at (if (zerop i) "." (subseq file 0 i)) name-max)
                 (unless limit
                   (return nil))
                 (setf name-max limit
                       known from-now-on)))
           (let ((end (%component-fits-p file i name-max)))
             (unless end
               (return nil))
             (setf i (%component-start file end)))
        finally (return t)))

(defun validate-file-name (file basic-portability-p extra-portability-p)
  "Validate FILE according to BASIC-PORTABILITY-P (-p) and EXTRA-PORTABILITY-P
(-P). Returns T if valid, NIL otherwise (emitting diagnostics to stderr)."
  (with-cstrings (file)
    (cond
      ((and extra-portability-p (not (%no-leading-hyphen-p file))) nil)
      ((and (or basic-portability-p extra-portability-p) (zerop (length file)))
       (diag "empty file name")
       nil)
      ((and basic-portability-p (not (%portable-chars-only-p file))) nil)
      (t
       (let ((exists (and (not basic-portability-p) (%existence file))))
         (and (not (eq exists :error))
              (%total-length-ok-p file basic-portability-p exists)
              (or (not (or basic-portability-p
                           (and (not exists) (%long-component-p file))))
                  (%components-ok-p file basic-portability-p))))))))
;;; api.cl ends here

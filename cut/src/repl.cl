;;; repl.cl -- cut as Lisp functions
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

(in-package #:cut.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %cut-octets (value utf8-p)
  "Convert a delimiter designator (string, char, or octet vector) to a
simple octet vector."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((typep value '(simple-array (unsigned-byte 8) (*))) value)
    ((typep value '(array (unsigned-byte 8) (*)))
     (make-array (length value) :element-type '(unsigned-byte 8)
                                :initial-contents value))
    ((or (characterp value) (stringp value))
     (let ((s (if (characterp value) (string value) value)))
       (if utf8-p
           (conslib.common:to-octets s)
           (conslib.common:string-bytes s))))
    (t (error "cut: invalid delimiter designator ~s" value))))

(defun %cut-whitespace-mode (whitespace)
  "Normalize WHITESPACE option to NIL, :UNTRIMMED, or :TRIMMED."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((null whitespace) nil)
    ((or (eq whitespace t) (eq whitespace :untrimmed)) :untrimmed)
    ((eq whitespace :trimmed) :trimmed)
    ((and (stringp whitespace) (string-equal whitespace "trimmed")) :trimmed)
    (t (error "cut: invalid whitespace mode ~s (expected NIL, T, ~
               :UNTRIMMED, or :TRIMMED)"
              whitespace))))

(defun %cut-mode (bytes chars fields)
  "Return :BYTES, :CHARS or :FIELDS, for the one list that is given."
  (let ((count (+ (if bytes 1 0) (if chars 1 0) (if fields 1 0))))
    (cond
      ((zerop count)
       (error "cut: you must specify a list of bytes, characters, or fields"))
      ((> count 1) (error "cut: only one list may be specified"))
      (bytes :bytes)
      (chars :chars)
      (t :fields))))

(defun %cut-or-nul (octets)
  "Return OCTETS, or one NUL byte if they are empty."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (if (zerop (length octets))
      (make-array 1 :element-type '(unsigned-byte 8) :initial-element 0)
      octets))

(defun %cut-delimiter (delimiter utf8-p)
  "Return the bytes of the input DELIMITER, or NIL if none is given."
  ;; Public Lisp API: the delimiter is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when delimiter
    (let ((octets (%cut-octets delimiter utf8-p)))
      (unless (cut.api:single-char-bytes-p octets utf8-p)
        (error "cut: the delimiter must be a single character"))
      (%cut-or-nul octets))))

(defun %cut-out-delimiter (output-delimiter utf8-p fields-p delim-bytes delim)
  "Return the bytes to write between the selected parts, or NIL for none.
Without OUTPUT-DELIMITER, fields are separated by the input delimiter, which is
DELIM-BYTES if it is longer than one byte, and DELIM otherwise."
  ;; Public Lisp API: the delimiter is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    (output-delimiter (%cut-or-nul (%cut-octets output-delimiter utf8-p)))
    (fields-p (or delim-bytes
                  (make-array 1 :element-type '(unsigned-byte 8)
                                :initial-element delim)))))

(defun %cut-check-options (delimiter-p whitespace-p fields-p only-delimited)
  "Signal an error if the options about delimiters do not go together."
  (when (and delimiter-p whitespace-p)
    (error "cut: delimiter and whitespace are mutually exclusive"))
  (when (and (or delimiter-p whitespace-p) (not fields-p))
    (error
     "cut: an input delimiter makes sense only when operating on fields"))
  (when (and only-delimited (not fields-p))
    (error "cut: only-delimited makes sense only when operating on fields")))

(defun %cut-ranges (list-spec fields-p out-delim complement)
  "Return the ranges that LIST-SPEC selects."
  ;; Public Lisp API: the list is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((ranges (handler-case
                    (cut.api:parse-range-list
                     (conslib.common:cstr (princ-to-string list-spec))
                     fields-p (null out-delim))
                  (cut.api:list-error (e)
                    (error "cut: ~a" (cut.api:list-error-text e))))))
    (if complement (cut.api:complement-ranges ranges) ranges)))

(defun %cut-merge-p (fields-p ws-mode delim-bytes delim out-delim)
  "Return true if the output delimiter is the same as the input delimiter."
  (declare (type (or null (simple-array (unsigned-byte 8) (*)))
                 delim-bytes out-delim)
           (type (unsigned-byte 8) delim))
  (and fields-p
       (null ws-mode)
       (if delim-bytes
           (equalp out-delim delim-bytes)
           (and (= (length out-delim) 1)
                (= (aref out-delim 0) delim)))))

(defun %cut-scanner (fields-p ws-mode delim-bytes delim line-delim utf8-p)
  "Return the SIMD tier to scan with, or NIL if it cannot be used."
  (declare (type (or null (simple-array (unsigned-byte 8) (*))) delim-bytes)
           (type (unsigned-byte 8) delim line-delim))
  (and (null delim-bytes)
       (or (not fields-p)
           ws-mode
           (and (/= delim line-delim)
                (or (not utf8-p) (< delim 128))))
       (cut.api:simd-tier)))

(defun %cut-build-plan (bytes chars fields delimiter output-delimiter
                        only-delimited complement zero whitespace no-partial
                        &key (utf8 (conslib.common:utf8-locale-p)))
  "Build a CUT.API:CUT-PLAN from keyword options, signaling ERROR on invalid
combinations or range lists."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((mode (%cut-mode bytes chars fields))
         (fields-p (eq mode :fields))
         (utf8-p (not (null utf8)))
         (ws-mode (%cut-whitespace-mode whitespace))
         (delim-vec (%cut-delimiter delimiter utf8-p))
         (delim-bytes (and delim-vec (> (length delim-vec) 1) delim-vec))
         (delim (cond (delim-bytes 0)
                      (delim-vec (aref delim-vec 0))
                      (t 9)))
         (line-delim (if zero 0 10))
         (out-delim (%cut-out-delimiter output-delimiter utf8-p fields-p
                                        delim-bytes delim)))
    (%cut-check-options delim-vec ws-mode fields-p only-delimited)
    (cut.api:make-cut-plan
     :ranges (%cut-ranges (or bytes chars fields) fields-p out-delim
                          complement)
     :fields-p fields-p
     :chars-p (and utf8-p (eq mode :chars))
     :no-partial (and utf8-p (eq mode :bytes) (not (null no-partial)))
     :utf8 utf8-p
     :delim delim
     :delim-bytes delim-bytes
     :out-delim out-delim
     :suppress (not (null only-delimited))
     :line-delim line-delim
     :whitespace ws-mode
     :merge (%cut-merge-p fields-p ws-mode delim-bytes delim out-delim)
     :scanner (%cut-scanner fields-p ws-mode delim-bytes delim line-delim
                            utf8-p))))

(defun cut:cut (files &key bytes chars fields delimiter output-delimiter
                           only-delimited complement zero whitespace
                           no-partial threads (stream *standard-output*))
  "Select bytes, characters, or fields from each line of FILES (a path, list of
paths, or NIL / \"-\" for stdin) and write to STREAM. Returns exit status (0 or
1). Signals ERROR on invalid options or range lists.

Specify exactly one of :BYTES, :CHARS, or :FIELDS (e.g. \"2,4\", \"1-3\").
:WHITESPACE may be NIL, T / :UNTRIMMED, or :TRIMMED (GNU -w / -w=trimmed).
Uses cut's streaming SIMD/SWAR/parallel engine."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((plan (%cut-build-plan bytes chars fields delimiter output-delimiter
                               only-delimited complement zero whitespace
                               no-partial))
        (file-list (or (conslib.lisp:ensure-list files) '("-"))))
    (conslib.io:call-with-output-fd
     stream
     (lambda (out-fd)
       (cut.api:with-outbuf (out out-fd)
         (let ((ok t))
           (dolist (item file-list)
             (let* ((name (if (pathnamep item)
                              (namestring item)
                              (string item)))
                    (fd (if (string= name "-")
                            0
                            (handler-case
                                (sb-posix:open name sb-posix:o-rdonly)
                              (sb-posix:syscall-error (e)
                                (cut.api:outbuf-flush out)
                                (format *error-output* "cut: ~a: ~a~%"
                                        name
                                        (conslib.common:strerror
                                         (sb-posix:syscall-errno e)))
                                (setf ok nil)
                                nil)))))
               (when fd
                 (unwind-protect
                      (let ((errno (cut.api:cut-fd plan fd out
                                                   :threads threads)))
                        (when errno
                          (cut.api:outbuf-flush out)
                          (format *error-output* "cut: ~a: ~a~%"
                                  name (conslib.common:strerror errno))
                          (setf ok nil)))
                   (unless (string= name "-")
                     (sb-posix:close fd))))))
           (let ((werr (cut.api:outbuf-flush out)))
             (when werr
               (format *error-output* "cut: write error: ~a~%"
                       (conslib.common:strerror werr))
               (setf ok nil)))
           (if ok 0 1))))
     file-list)))

(defun cut:cut-string (input &key bytes chars fields delimiter output-delimiter
                                  only-delimited complement zero whitespace
                                  no-partial
                                  (utf8 (conslib.common:utf8-locale-p)))
  "Cut bytes, characters, or fields from in-memory string or octet vector INPUT
using cut's SIMD/SWAR engine (no temporary files or FDs). Returns a string when
INPUT is a string, or a (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)) when INPUT is an
octet vector.

Specify exactly one of :BYTES, :CHARS, or :FIELDS (e.g. \"2,4\", \"1-3\").
:WHITESPACE may be NIL, T / :UNTRIMMED, or :TRIMMED (GNU -w / -w=trimmed)."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((plan (%cut-build-plan bytes chars fields delimiter output-delimiter
                                only-delimited complement zero whitespace
                                no-partial :utf8 utf8))
         (octets (etypecase input
                   ((simple-array (unsigned-byte 8) (*)) input)
                   ((vector (unsigned-byte 8))
                    (make-array (length input) :element-type '(unsigned-byte 8)
                                               :initial-contents input))
                   (string
                    (if utf8
                        (conslib.common:to-octets input)
                        (conslib.common:string-bytes input)))))
         (result (cut.api:cut-octets plan octets)))
    (if (stringp input)
        (conslib.lisp:decode result (if utf8 :utf-8 :latin-1))
        result)))

;;; repl.cl ends here

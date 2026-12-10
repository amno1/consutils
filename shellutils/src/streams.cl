;;; streams.cl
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

;;; Moving text and bytes between Lisp streams and the file descriptors the
;;; program subsystems work with.

;;; Code:

(in-package #:shellutils)

(declaim (optimize (speed 3) (safety 1)))


;;; Text and bytes

(defun %text-format (&rest strings)
  "Return the external format that can hold every one of STRINGS."
  ;; Public Lisp API: the strings are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (every (lambda (s) (every (lambda (c) (< (char-code c) 256)) s))
             strings)
      (consutils.common:name-external-format)
      :utf-8))

(defun %encode (string format)
  "Return the bytes of STRING in the external format FORMAT."
  ;; Public Lisp API: the string is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:string-to-octets string :external-format format))

(defun %decode (octets format)
  "Return OCTETS as a string in FORMAT, or in Latin-1 if they are not valid."
  ;; Public Lisp API: the vector is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case (sb-ext:octets-to-string octets :external-format format)
    (sb-int:character-decoding-error ()
      (sb-ext:octets-to-string octets :external-format :latin-1))))

(defun %quoted-text (string formatter)
  "Return STRING as quoted by FORMATTER, a function of its bytes which gives
back a string of bytes."
  ;; Public Lisp API: the string is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((format (%text-format string)))
    (%decode (consutils.common:string-bytes
              (funcall formatter (%encode string format)))
             format)))


;;; Streams and descriptors

(defun %resolve-stream (stream)
  "Return the stream STREAM stands for, following synonym streams."
  (loop while (typep stream 'synonym-stream)
        do (setf stream (symbol-value (synonym-stream-symbol stream))))
  stream)

(defun %copy-from-fd (fd stream)
  "Copy all that can be read from the descriptor FD to STREAM."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((bytes-p (subtypep (stream-element-type stream) 'integer))
         (type (if bytes-p '(unsigned-byte 8) 'character))
         (in (sb-sys:make-fd-stream
              fd :input t :auto-close nil :element-type type
                 :external-format
                 (if bytes-p
                     :default
                     (list (consutils.common:name-external-format)
                           :replacement (code-char #xfffd)))))
         (buffer (make-array 4096 :element-type type)))
    (loop for n = (read-sequence buffer in)
          while (plusp n)
          do (write-sequence buffer stream :end n))))

(defun %small-inputs-p (inputs)
  "True when INPUTS name regular files holding little between them."
  ;; Public Lisp API: the inputs are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for input in inputs
        for status = (and (stringp input)
                          (string/= input "-")
                          (ignore-errors (consutils.common:path-status input)))
        unless (and status
                    (consutils.common:mode-type-p
                     (consutils.common:file-status-mode status)
                     consutils.common:+s-ifreg+))
          return nil
        sum (consutils.common:file-status-size status) into total
        finally (return (< 0 total 65536))))

(defun %call-with-spool (stream fn)
  "Call FN with the descriptor of a temporary file, then copy that to STREAM."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (fd name)
      (sb-posix:mkstemp (format nil "~a/shellutils-XXXXXX"
                                (or (sb-ext:posix-getenv "TMPDIR") "/tmp")))
    (sb-posix:unlink name)
    (unwind-protect
         (prog1 (funcall fn fd)
           (sb-posix:lseek fd 0 sb-posix:seek-set)
           (%copy-from-fd fd stream))
      (sb-posix:close fd))))

(defun %call-with-pipe (stream fn)
  "Call FN with the write end of a pipe which a thread copies to STREAM.

An error in writing to STREAM is signalled here."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (rfd wfd) (sb-posix:pipe)
    (let* ((failure nil)
           (reader (sb-thread:make-thread
                    (lambda ()
                      ;; Closing here makes the writer fail rather than wait.
                      (unwind-protect
                           (handler-case (%copy-from-fd rfd stream)
                             (error (e) (setf failure e)))
                        (sb-posix:close rfd)))
                    :name "shellutils-pipe-reader")))
      (unwind-protect (funcall fn wfd)
        (sb-posix:close wfd)
        (sb-thread:join-thread reader)
        (when failure
          (error failure))))))

(defun %call-with-output-fd (stream fn &optional inputs)
  "Call FN with a descriptor whose output ends up in STREAM, or nowhere when
STREAM is NIL.  INPUTS are the files FN reads, where that is known."
  ;; Public Lisp API: accepts arbitrary Lisp stream targets.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((target (%resolve-stream stream)))
    (cond
      ((null target)
       (let ((fd (sb-posix:open "/dev/null" sb-posix:o-wronly)))
         (unwind-protect (funcall fn fd)
           (sb-posix:close fd))))
      ((typep target 'sb-sys:fd-stream)
       (finish-output target)
       (funcall fn (sb-sys:fd-stream-fd target)))
      ((%small-inputs-p inputs)
       (%call-with-spool target fn))
      (t (%call-with-pipe target fn)))))

;;; streams.cl ends here

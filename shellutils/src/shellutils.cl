;;; shellutils.cl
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

;;; High-level programmatic Common Lisp API for the GNU-compatible shellutils
;;; collection. Each exported function corresponds to its shell utility and
;;; accepts arguments and keyword options matching its CLI options, delegating
;;; to the underlying :<prog>.api subsystem without loading CLI option parsers
;;; or calling sb-ext:exit inside the host Lisp image.

;;; Code:

(in-package #:shellutils)

(declaim (optimize (speed 3) (safety 1)))


;;; Internal helpers

(defun %ensure-list (x)
  (cond ((null x) nil)
        ((listp x) x)
        (t (list x))))

(defun %operands (args)
  "Return ARGS, or the list that is all of them."
  (declare (type list args))
  (if (and (= (length args) 1) (listp (first args)))
      (first args)
      args))

(defun %quoting-style (program style matcher)
  "Return the quoting style STYLE asks for, NIL for none.

MATCHER looks up the name of a style for PROGRAM."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((found
          (cond
            ((null style) nil)
            ((keywordp style) style)
            (t (multiple-value-bind (found problem)
                   (funcall matcher (string style))
                 (when problem
                   (error "~a: ~a" program problem))
                 found)))))
    (if (eq found :literal) nil found)))

(defun %emit-text (text stream &optional newline)
  (when stream
    (write-string text stream)
    (when newline
      (write-char (if (eq newline :zero) #\Nul #\Newline) stream)))
  text)


;;; Utilities (A-Z + [)

(defun basenc (infile &key (encoding :base64)
                           base64 base64url base32 base32hex base16
                           base2msbf base2lsbf z85 base58
                           decode ignore-garbage (wrap 76)
                           (stream *standard-output*)
                        (error-stream *error-output*))
  "Encode or decode INFILE (path or \"-\") according to GNU basenc options,
writing output to STREAM. Uses basenc's streaming/SIMD path; returns 0 or 1."
  (call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:basenc (or infile "-")
                        :encoding encoding
                        :base64 base64 :base64url base64url
                        :base32 base32 :base32hex base32hex
                        :base16 base16
                        :base2msbf base2msbf :base2lsbf base2lsbf
                        :z85 z85 :base58 base58
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))
   (list infile)))

(defun base64 (infile &key decode ignore-garbage (wrap 76)
                           (stream *standard-output*)
                        (error-stream *error-output*))
  "Base64 encode or decode INFILE (path or \"-\") to STREAM. Returns 0 or 1."
  (call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:base64 (or infile "-")
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))
   (list infile)))

(defun base32 (infile &key decode ignore-garbage (wrap 76)
                           (stream *standard-output*)
                        (error-stream *error-output*))
  "Base32 encode or decode INFILE (path or \"-\") to STREAM. Returns 0 or 1."
  (call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:base32 (or infile "-")
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))
   (list infile)))

(defun true (&rest args)
  "Do nothing, successfully; always returns T."
  (declare (ignore args))
  t)

;;; shellutils.cl ends here

;;; repl.cl -- basenc as Lisp functions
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

(in-package #:basenc.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun basenc:basenc (infile &key (encoding :base64)
                                  base64 base64url base32 base32hex base16
                                  base2msbf base2lsbf z85 base58
                                  decode ignore-garbage (wrap 76)
                                  (stream *standard-output*)
                               (error-stream *error-output*))
  "Encode or decode INFILE (path or \"-\") according to GNU basenc options,
writing output to STREAM. Uses basenc's streaming/SIMD path; returns 0 or 1."
  (conslib.io:call-with-output-fd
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

(defun basenc:basenc-string (input &rest options)
  "Return what BASENC writes for INPUT, a string or a vector of octets.

The result is of the same kind as INPUT.  OPTIONS are the keyword arguments of
BASENC other than STREAM."
  (conslib.lisp:run-filter
   input
   (lambda (path stream)
     (apply #'basenc:basenc path :stream stream options))))

(defun base64:base64 (infile &key decode ignore-garbage (wrap 76)
                                  (stream *standard-output*)
                               (error-stream *error-output*))
  "Base64 encode or decode INFILE (path or \"-\") to STREAM. Returns 0 or 1."
  (conslib.io:call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:base64 (or infile "-")
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))
   (list infile)))

(defun base64:base64-string (input &rest options)
  "Return what BASE64 writes for INPUT, a string or a vector of octets.

The result is of the same kind as INPUT.  OPTIONS are the keyword arguments of
BASE64 other than STREAM."
  (conslib.lisp:run-filter
   input
   (lambda (path stream)
     (apply #'base64:base64 path :stream stream options))))

(defun base32:base32 (infile &key decode ignore-garbage (wrap 76)
                                  (stream *standard-output*)
                               (error-stream *error-output*))
  "Base32 encode or decode INFILE (path or \"-\") to STREAM. Returns 0 or 1."
  (conslib.io:call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:base32 (or infile "-")
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))
   (list infile)))

(defun base32:base32-string (input &rest options)
  "Return what BASE32 writes for INPUT, a string or a vector of octets.

The result is of the same kind as INPUT.  OPTIONS are the keyword arguments of
BASE32 other than STREAM."
  (conslib.lisp:run-filter
   input
   (lambda (path stream)
     (apply #'base32:base32 path :stream stream options))))

;;; repl.cl ends here

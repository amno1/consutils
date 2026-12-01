;;; packages.cl
;;; Copyright (C) 2026  Arthur Miller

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

;;; Code:

(in-package #:cl-user)

(defpackage #:basenc
  (:use #:cl)
  (:export
   ;; Encoders: (simple-array (unsigned-byte 8) (*)) → (simple-array (unsigned-byte 8) (*))
   #:encode-base64 #:encode-base64url
   #:encode-base32 #:encode-base32hex
   #:encode-base16
   #:encode-base2msbf #:encode-base2lsbf
   #:encode-z85 #:encode-base58

   ;; Decoders: (simple-array (unsigned-byte 8) (*)) → same, signals INVALID-INPUT
   #:decode-base64 #:decode-base64url
   #:decode-base32 #:decode-base32hex
   #:decode-base16
   #:decode-base2msbf #:decode-base2lsbf
   #:decode-z85 #:decode-base58
   #:invalid-input #:invalid-input-message

   ;; Dispatch
   #:encoder-for #:decoder-for
   #:encoding-decode-table #:encoding-has-padding-p
   #:+all-encodings+

   ;; Config
   #:basenc-config
   #:make-basenc-config
   #:basenc-config-mode
   #:basenc-config-decode
   #:basenc-config-ignore-garbage
   #:basenc-config-wrap-column
   #:basenc-config-encoding-type
   #:basenc-config-infile

   ;; CLI
   #:parse-cli-args
   #:print-help
   #:print-version

   ;; Driver
   #:run

   ;; Entry points
   #:main-base64
   #:main-base32
   #:main-basenc))

;;; packages.cl ends here

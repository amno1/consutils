;;; packages-private.cl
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

;;; Code:

(in-package #:cl-user)

;; SB-SIMD-AVX512* are not :USEd, only given local nicknames, for the
;; same reason as in wordcount: their exports clash with the AVX2 ones.
(defpackage #:basenc.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:*program-name*
   #:string-bytes
   #:error-text
   #:cstring
   #:cstr
   #:with-cstrings
   #:quotef-arg
   #:diag-errno
   #:%read)
  (:import-from #:conslib.io
   #:%write
   #:%aligned-alloc
   #:%free)
  (:local-nicknames #+avx512vbmi (#:avx512bw #:sb-simd-avx512bw)
                    #+avx512vbmi (#:avx512vbmi #:sb-simd-avx512vbmi)
                    #+avx512dq   (#:avx512f #:sb-simd-avx512f)
                    #+avx512dq   (#:avx512dq #:sb-simd-avx512dq)
                    #+avx512ifma (#:avx512ifma #:sb-simd-avx512ifma))
  (:export
   ;; Encoders: (simple-array (unsigned-byte 8) (*)) -> (simple-array
   ;; (unsigned-byte 8) (*))
   #:encode-base64 #:encode-base64url #:encode-base64-into
   ;; SAP-level encoders and line wrappers
   #:encode-base64-sap #:encode-base64-lines-sap
   #:encode-base32-sap #:encode-base32-lines-sap
   #:encode-base16-sap #:encode-base2-sap #:encode-z85-sap
   #:wrap-lines-sap
   #:resolve-implementation
   #:encode-base32 #:encode-base32hex
   #:encode-base16
   #:encode-base2msbf #:encode-base2lsbf
   #:encode-z85 #:encode-base58

   ;; Decoders: (simple-array (unsigned-byte 8) (*)) -> same, signals
   ;; INVALID-INPUT
   #:decode-base64 #:decode-base64url
   #:decode-base32 #:decode-base32hex
   #:decode-base16
   #:decode-base2msbf #:decode-base2lsbf
   #:decode-z85 #:decode-base58
   #:decode-octets
   #:invalid-input #:invalid-input-message

   ;; Dispatch
   #:encoder-for #:decoder-for
   #:encoding-has-padding-p
   #:+all-encodings+

   ;; Config & state
   #:*program-name*
   #:basenc-config
   #:make-basenc-config
   #:basenc-config-action
   #:basenc-config-mode
   #:basenc-config-decode
   #:basenc-config-ignore-garbage
   #:basenc-config-wrap-column
   #:basenc-config-encoding-type
   #:basenc-config-infile
   #:mode-default-encoding

   ;; High-level API & driver
   #:basenc
   #:base64
   #:base32
   #:run))

;;; The package BASENC.DRIVER is private: the code behind the Lisp functions
;;; and the commands.  Nothing is exported from it.
(defpackage #:basenc.driver
  (:use #:cl #:basenc.api)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:whitespace-char-p)
  (:import-from #:conslib.common
   #:*help-header*
   #:*invocation-name*
   #:diag
   #:cstring
   #:with-cstrings
   #:+lc-all+
   #:%setlocale
   #:program-usage-failure
   #:usage-failure
   #:with-cli-args
   #:quote-arg
   #:print-version-info))

;;; packages-private.cl ends here

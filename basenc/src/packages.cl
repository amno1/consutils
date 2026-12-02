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

;; SB-SIMD-AVX512* are not :USEd, only given local nicknames, for the
;; same reason as in wordcount: their exports clash with the AVX2 ones.
(defpackage #:basenc.cli
  (:use #:cl #:basenc.api)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:whitespace-char-p)
  (:import-from #:consutils.common
   #:*help-header*
   #:*invocation-name*
   #:diag
   #:cstring
   #:cstr
   #:with-cstrings
   #:usage-fail
   #:program-usage-failure
   #:usage-failure
   #:with-cli-args
   #:quote-arg
   #:print-version-info)
  (:import-from #:basenc.api
   #:encode-base64-generic
   #:+base64-alphabet-bytes+
   #:+base64url-alphabet-bytes+
   #:*simd-decode*)
  (:export
   ;; Re-exported from basenc.api
   #:encode-base64 #:encode-base64url #:encode-base64-into
   #:encode-base64-sap #:encode-base64-lines-sap #:wrap-lines-sap
   #:resolve-implementation
   #:encode-base32 #:encode-base32hex
   #:encode-base16
   #:encode-base2msbf #:encode-base2lsbf
   #:encode-z85 #:encode-base58
   #:decode-base64 #:decode-base64url
   #:decode-base32 #:decode-base32hex
   #:decode-base16
   #:decode-base2msbf #:decode-base2lsbf
   #:decode-z85 #:decode-base58
   #:decode-octets
   #:invalid-input #:invalid-input-message
   #:encoder-for #:decoder-for
   #:encoding-has-padding-p
   #:+all-encodings+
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
   #:basenc
   #:base64
   #:base32
   #:run

   ;; CLI
   #:parse-cli-args
   #:print-help
   #:print-version

   ;; Shared entry point used by the base64/base32/basenc applets
   #:run-cli-main))

;;; packages.cl ends here

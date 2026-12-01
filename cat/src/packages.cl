;;; packages.cl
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

#-sbcl
(error "This program requires SBCL.")

(in-package #:cl-user)

;; The AVX2 and AVX-512 packages only exist in an SBCL whose sb-simd
;; contrib has those instruction sets; cat.asd pushes :AVX2 and :AVX512
;; onto *FEATURES* when that is the case (and CAT_NO_SIMD is not set).
;; Local nicknames only, as in wordcount: SB-SIMD-AVX512BW and
;; SB-SIMD-AVX2 export clashing names.

(defpackage #:cat.cli
  (:nicknames #:cat)
  (:use #:cl #:cat.api)
  (:import-from #:consutils.common
   #:quote-arg
   #:*help-header*
   #:define-main
   #:cstring
   #:cstr
   #:with-cstrings
   #:usage-fail
   #:usage-failure
   #:with-cli-args
   #:print-version-info)
  (:import-from #:cat.api
   #:+min-chunk-size+
   #:+max-chunk-size+
   #:+max-threads+
   #:*program-name*
   #:*invocation-name*)
  (:export
   ;; Re-exported from cat.api
   #:+default-chunk-size+
   #:cat-config
   #:make-cat-config
   #:cat-config-action
   #:cat-config-files
   #:cat-config-number
   #:cat-config-number-nonblank
   #:cat-config-squeeze-blank
   #:cat-config-show-ends
   #:cat-config-show-nonprinting
   #:cat-config-show-tabs
   #:cat-config-implementation
   #:cat-config-threads
   #:cat-config-chunk-size
   #:cat-config-formatting-p
   #:make-line-counter
   #:line-counter-next
   #:line-counter-string
   #:line-counter-set
   #:available-implementations
   #:resolve-implementation
   #:format-octets
   #:count-numbered
   #:cat
   #:cat-stream
   #:run

   ;; CLI
   #:parse-cli-args
   #:print-help
   #:print-version

   ;; Entry point
   #:main))

;;; packages.cl ends here

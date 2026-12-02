;;; packages-api.cl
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

(in-package #:cl-user)

(defpackage #:swar
  (:use #:cl)
  (:import-from #:consutils.common #:fpopcount #:ftzcnt)
  (:export #:fpopcount
           #:ftzcnt
           #:null-byte-count
           #:new-line-count
           #:utf8-count-fast
           #:utf8-count-strict
           #:gen-eq-mask
           #:gen-ge-hi-mask
           #:utf8-validate-bits
           #:gen-white-space-mask
           #:gen-ascii-vis-mask
           #:pack-msb-bits-8
           #:word-crossing-count))

(defpackage #:wordcount.api
  (:use #:cl #+avx2 #:sb-simd-avx2)
  (:import-from #:character-classes
   #:unicode-visible-code-p
   #:unicode-whitespace-code-p
   #:guaranteed-visible-utf8-lead-mask)
  (:import-from #:consutils.common
   #:fpopcount
   #:ftzcnt
   #:%setlocale
   #:%nl-langinfo
   #:%getenv
   #:+lc-ctype+
   #:+codeset+
   #:cstring
   #:errno
   #:strerror
   #:cstr
   #:with-cstrings)
  (:shadow #:debug)
  (:local-nicknames (#:swar #:swar)
                    #+avx2 (#:avx2 #:sb-simd-avx2)
                    #+avx2 (#:avx #:sb-simd-avx)
                    #+avx2 (#:sse4.1 #:sb-simd-sse4.1)
                    #+avx512 (#:avx512bw #:sb-simd-avx512bw)
                    #+avx512 (#:avx512f #:sb-simd-avx512f))
  (:export
   ;; Configuration and helpers
   #:+default-chunk-size+
   #:ncpus
   #:ensure-worker-pool
   #:resolve-implementation
   #:resolve-wc-environment
   #:shutdown-worker-pool

   ;; Driver & Scheduler
   #:wc
   #:process-fd

   ;; Tier 1: Low-level SAP counters
   #:count-lines-sap
   #:count-words-sap
   #:count-words-utf8-sap
   #:count-chars-ascii-sap
   #:count-chars-utf8-sap
   #:count-chars-utf8-strict-sap
   #:count-bytes-sap
   #:count-lines-and-words-sap
   #:count-lines-and-words-utf8-sap
   #:count-lines-and-chars-ascii-sap
   #:count-lines-and-chars-utf8-sap
   #:count-lines-and-chars-utf8-strict-sap
   #:count-words-and-chars-ascii-sap
   #:count-words-and-chars-utf8-sap
   #:count-words-and-chars-utf8-strict-sap
   #:count-lines-words-and-chars-ascii-sap
   #:count-lines-words-and-chars-utf8-sap
   #:count-lines-words-and-chars-utf8-strict-sap

   ;; Tier 2: FD counters
   #:count-lines-fd
   #:count-words-fd
   #:count-chars-ascii-fd
   #:count-chars-utf8-fd
   #:count-chars-utf8-strict-fd
   #:count-bytes-fd
   #:count-lines-and-words-fd
   #:count-lines-and-chars-ascii-fd
   #:count-lines-and-chars-utf8-fd
   #:count-lines-and-chars-utf8-strict-fd
   #:count-words-and-chars-ascii-fd
   #:count-words-and-chars-utf8-fd
   #:count-words-and-chars-utf8-strict-fd
   #:count-lines-words-and-chars-ascii-fd
   #:count-lines-words-and-chars-utf8-fd
   #:count-lines-words-and-chars-utf8-strict-fd

   ;; Tier 3: Path counters
   #:count-lines-path
   #:count-words-path
   #:count-chars-ascii-path
   #:count-chars-utf8-path
   #:count-chars-utf8-strict-path
   #:count-bytes-path
   #:count-lines-and-words-path
   #:count-lines-and-chars-ascii-path
   #:count-lines-and-chars-utf8-path
   #:count-lines-and-chars-utf8-strict-path
   #:count-words-and-chars-ascii-path
   #:count-words-and-chars-utf8-path
   #:count-words-and-chars-utf8-strict-path
   #:count-lines-words-and-chars-ascii-path
   #:count-lines-words-and-chars-utf8-path
   #:count-lines-words-and-chars-utf8-strict-path

   ;; Convenience aliases
   #:count-lines
   #:count-words
   #:count-bytes
   #:count-lines-and-words))

;;; packages-api.cl ends here

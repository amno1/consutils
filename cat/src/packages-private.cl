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

#-sbcl
(error "This program requires SBCL.")

(in-package #:cl-user)

(defpackage #:cat.api
  (:use #:cl)
  (:import-from #:conslib.common
   #:fd-status
   #:seek
   #:file-status-dev
   #:file-status-ino
   #:file-status-mode
   #:file-status-size
   #:*invocation-name*
   #:fpopcount
   #:ftzcnt
   #:%pread
   #:%copy-file-range
   #:%posix-fadvise
   #:errno
   #:strerror
   #:quote-name
   #:%read
   #:diag)
  (:import-from #:conslib.pool
   #:ncpus)
  (:import-from #:conslib.io
   #:+posix-fadv-sequential+
   #:%splice
   #:%aligned-alloc
   #:%free
   #:full-pread
   #:full-write
   #:grow-pipe
   #:make-buffer
   #:free-buffer
   #:+buffer-back-slack+
   #:copy-plain
   #:with-shared
   #:%copy-buffer
   #:+copy-buffer-size+
   #:+pipe-size+
   #:drain-pipe
   #:empty-pipe
   #:null-sap)
  (:local-nicknames #+#.(cl:if (cl:find-package "SB-SIMD-AVX2") '(and) '(or))
                    (#:avx2 #:sb-simd-avx2)
                    #+#.(cl:if (cl:find-package "SB-SIMD-AVX512BW") '(and)
                               '(or))
                    (#:avx512bw #:sb-simd-avx512bw))
  (:export
   ;; Configuration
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

   ;; Line counter
   #:make-line-counter
   #:free-line-counter
   #:line-counter-next
   #:line-counter-string
   #:line-counter-set

   ;; Formatting engine & implementations
   #:available-implementations
   #:reset-implementation-cache
   #:resolve-implementation
   #:format-octets
   #:count-numbered

   ;; High-level API & driver
   #:cat
   #:run

   ;; For cat.driver.
   #:+min-chunk-size+
   #:+max-chunk-size+
   #:+max-threads+
   #:*invocation-name*))

;;; The package CAT.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:cat.driver
  (:use #:cl #:cat.api)
  (:import-from #:conslib.common
   #:quote-arg
   #:*help-header*
   #:define-main
   #:with-cstrings
   #:usage-failure
   #:with-cli-args
   #:print-version-info)
  (:import-from #:cat.api
   #:+min-chunk-size+
   #:+max-chunk-size+
   #:+max-threads+
   #:*invocation-name*))

;;; packages-private.cl ends here

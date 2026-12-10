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

(in-package #:cl-user)

(defpackage #:nproc.cli
  (:nicknames #:nproc)
  (:use #:cl #:nproc.api)
  (:import-from #:character-classes
   #:decimal-digit-char-p)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:with-cstrings
   #:quote-arg
   #:print-version-info
   #:*invocation-name*
   #:program-usage-failure
   #:maybe-exit
   #:+exit-failure+
   #:+lc-all+
   #:%setlocale
   #:with-help-and-version
   #:diag
   #:diag-errno
   #:integer-octets
   #:*out*
   #:out-byte
   #:out-octets
   #:flush-output-buffer)
  (:export
   #:num-processors
   #:affinity-count
   #:cgroup-cpu-quota
   #:parse-omp-threads
   #:parse-cli-args
   #:nproc-config
   #:make-nproc-config
   #:nproc-config-action
   #:nproc-config-mode
   #:nproc-config-ignore
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here

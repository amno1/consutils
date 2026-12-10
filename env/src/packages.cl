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

(defpackage #:env.cli
  (:nicknames #:env)
  (:use #:cl #:env.api)
  (:import-from #:character-classes
   #:whitespace-char-p)
  (:import-from #:consutils.common
   #:split-string
   #:usage-fail
   #:program-usage-failure
   #:out-octets
   #:out-byte
   #:flush-output-buffer
   #:%sigemptyset
   #:%sigaddset
   #:clear-errno
   #:errno
   #:argmatch-message
   #:*help-header*
   #:system-octets
   #:listing-quoting-style
   #:stop-finalizer-thread
   #:*invocation-name*
   #:*program-name*
   #:*out*
   #:string-bytes
   #:define-main
   #:with-cli-args
   #:quote-arg
   #:quoteaf-arg
   #:print-version-info
   #:try-help-and-exit)
  (:import-from #:env.api
   #:cstr
   #:+signum-bound+
   #:diag
   #:diag-errno)
  (:export
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:quote-string
   #:*quoting-styles*
   #:match-quoting-style
   #:format-entry
   #:split-env-string
   #:parse-signal-spec
   #:signal-number->name
   #:reset-signal-handlers
   #:apply-signal-mask
   #:list-signal-handling
   #:env-signals->masks
   #:spawn-env
   #:read-env0-file
   #:env-vector-unset
   #:env-vector-set
   #:exec-with-env
   #:env-config
   #:make-env-config
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here

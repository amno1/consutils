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

(in-package #:cl-user)

(defpackage #:env.api
  (:use #:cl)
  (:import-from #:character-classes
   #:alphabetic-char-p
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:whitespace-char-p
   #:word-char-p)
  (:import-from #:conslib.common
   #:read-all-fd
   #:signal-number
   #:sig-to-str
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:byte-string
   #:name-external-format
   #:%c-environ
   #:*quoting-styles*
   #:match-quoting-style
   #:format-entry
   #:quote-string
   #:quote-arg
   #:quoteaf-arg
   #:quotef-arg
   #:c-escape-byte
   #:with-c-argv
   #:spawn-process
   #:+spawn-reset-signals+
   #:%execvp
   #:%sigemptyset
   #:%sigaddset
   #:%sigdelset
   #:%sigismember
   #:%sigprocmask
   #:%sigaction
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+)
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
   #:*dev-debug*
   #:vmsg
   #:apply-deferred-signals
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code

   ;; For env.driver.
   #:cstr
   #:+signum-bound+
   #:diag
   #:diag-errno))

;;; The package ENV.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:env.driver
  (:use #:cl #:env.api)
  (:import-from #:character-classes
   #:whitespace-char-p)
  (:import-from #:conslib.common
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
   #:diag-errno))

;;; packages-private.cl ends here

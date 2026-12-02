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

(defpackage #:env.api
  (:use #:cl)
  (:import-from #:character-classes
   #:alphabetic-char-p
   #:decimal-digit-char-p
   #:whitespace-char-p
   #:word-char-p)
  (:import-from #:consutils.common
   #:read-all-fd
   #:signal-number
   #:sig-to-str
   #:%read
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:utf8-locale-p
   #:to-octets
   #:byte-string
   #:*quoting-styles*
   #:match-quoting-style
   #:format-entry
   #:quote-string
   #:quote-arg
   #:quoteaf-arg
   #:quotef-arg
   #:c-escape-byte
   #:with-c-argv
   #:%execvp
   #:%sigemptyset
   #:%sigfillset
   #:%sigaddset
   #:%sigdelset
   #:%sigismember
   #:%sigprocmask
   #:%sigaction
   #:%isatty
   #:%write
   #:write-all
   #:*program-name*
   #:string-bytes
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
   #:read-env0-file
   #:env-vector-unset
   #:env-vector-set
   #:exec-with-env
   #:*dev-debug*
   #:vmsg
   #:apply-deferred-signals
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code))

;;; packages-api.cl ends here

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

(defpackage #:factor.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p)
  (:import-from #:conslib.common
   #:with-cstrings
   #:*out-stream*
   #:write-all
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:+exit-failure+)
  (:export
   #:parse-positive-integer
   #:primep
   #:factorize
   #:format-factors-line
   #:*stdout-tty*
   #:lbuf-flush
   #:lbuf-write-line
   #:+exit-failure+
   #:*out-stream*
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code

   ;; For factor.driver.
   #:*lbuf*
   #:*lbuf-len*
   #:+factor-pipe-buf+))

;;; The package FACTOR.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:factor.driver
  (:use #:cl #:factor.api)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:*invocation-name*
   #:maybe-exit
   #:quote-arg
   #:print-version-info
   #:with-help-and-version
   #:with-cstrings
   #:byte-string
   #:%isatty
   #:%read
   #:diag
   #:diag-errno
   #:errno
   #:write-string-fd)
  (:import-from #:factor.api
   #:*lbuf*
   #:*lbuf-len*
   #:+factor-pipe-buf+))

;;; packages-private.cl ends here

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

(defpackage #:seq.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:hex-digit-char-p
   #:whitespace-char-p
   #:word-char-p)
  (:import-from #:conslib.common
   #:integer-octets
   #:*out*
   #:out-byte
   #:out-octets
   #:out-repeat
   #:flush-output-buffer
   #:cstring
   #:errno
   #:clear-errno
   #:with-cstrings
   #:quote-arg
   #:%setlocale
   #:*out-stream*
   #:write-all
   #:string-bytes
   #:diag
   #:diag-errno
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code
   #:maybe-exit
   #:decimal-point
   #:to-octets
   #:octets
   #:+int-max+
   #:+long-max+
   #:+lc-all+
   #:+exit-failure+)
  (:export
   #:seq-operand
   #:make-seq-operand
   #:seq-operand-value
   #:seq-operand-minus-zero-p
   #:seq-operand-width
   #:seq-operand-precision
   #:scan-arg
   #:validate-format
   #:seq-fast
   #:print-numbers
   #:+seq-fast-step-limit+
   #:all-digits-p
   #:*out-stream*
   #:*exit-on-error*
   #:exit-error
   #:exit-error-code

   ;; For seq.driver.
   #:with-cstrings
   #:%setlocale
   #:*locale-ok*
   #:+exit-failure+
   #:+lc-all+))

;;; The package SEQ.DRIVER is private: the code behind the Lisp function
;;; and the command.  Nothing is exported from it.
(defpackage #:seq.driver
  (:use #:cl #:seq.api)
  (:import-from #:character-classes
   #:decimal-digit-char-p)
  (:import-from #:conslib.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:*invocation-name*
   #:program-usage-failure
   #:quote-arg
   #:print-version-info
   #:string-bytes
   #:with-help-and-version)
  (:import-from #:seq.api
   #:with-cstrings
   #:%setlocale
   #:*locale-ok*
   #:+exit-failure+
   #:+lc-all+))

;;; packages-private.cl ends here

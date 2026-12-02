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

(defpackage #:seq.cli
  (:nicknames #:seq)
  (:use #:cl #:seq.api)
  (:import-from #:character-classes
   #:decimal-digit-char-p)
  (:import-from #:consutils.common
   #:*help-header*
   #:define-main
   #:with-cli-args
   #:*invocation-name*
   #:program-usage-failure
   #:quote-arg
   #:print-version-info
   #:with-help-and-version)
  (:import-from #:seq.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:%setlocale
   #:*locale-ok*
   #:*program-name*
   #:+exit-failure+
   #:+lc-all+
   #:diag)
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
   #:seq-config
   #:make-seq-config
   #:seq-config-action
   #:seq-config-equal-width-p
   #:seq-config-format-str
   #:seq-config-separator
   #:seq-config-operands
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here

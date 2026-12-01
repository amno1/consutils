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

(defpackage #:readlink.cli
  (:nicknames #:readlink)
  (:use #:cl #:readlink.api)
  (:import-from #:consutils.common
   #:*help-header*
   #:string-bytes
   #:system-octets
   #:default-quoting-style
   #:define-main
   #:with-cli-args
   #:print-version-info
   #:*invocation-name*
   #:program-usage-failure
   #:diag-errno
   #:out-byte
   #:out-octets
   #:flush-output-buffer
   #:*out*)
  (:import-from #:consutils.terminal
   #:isatty-p)
  (:import-from #:readlink.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:*program-name*
   #:diag
   #:quotef-arg
   #:to-octets)
  (:export
   #:quote-string
   #:*quoting-styles*
   #:match-quoting-style
   #:read-symlink
   #:canonicalize-path
   #:+can-existing+
   #:+can-all-but-last+
   #:+can-missing+
   #:readlink-config
   #:make-readlink-config
   #:readlink-config-canonicalize
   #:readlink-config-no-newline
   #:readlink-config-verbose
   #:readlink-config-zero
   #:readlink-config-files
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here

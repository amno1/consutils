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

(defpackage #:stat.cli
  (:nicknames #:stat)
  (:use #:cl #:stat.api)
  (:import-from #:consutils.common
   #:argmatch-message
   #:*help-header*
   #:define-main
   #:*invocation-name*
   #:program-usage-failure
   #:with-cli-args
   #:quote-arg
   #:quoteaf-arg
   #:print-version-info
   #:argmatch
   #:with-help-and-version)
  (:import-from #:stat.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:%setlocale
   #:%tzset
   #:*program-name*
   #:+lc-all+
   #:default-format
   #:diag
   #:diag-errno
   #:make-stat-config
   #:stat-config-action
   #:stat-config-cached-mode
   #:stat-config-file-system-p
   #:stat-config-files
   #:stat-config-follow-links-p
   #:stat-config-format-str
   #:stat-config-interpret-escapes-p
   #:stat-config-terse-p
   #:stat-config-trailing-delim
   #:statx-info-mode)
  (:export
   #:statx-info
   #:statx-info-mode
   #:statfs-info
   #:query-statx
   #:query-statfs
   #:human-access
   #:file-type-string
   #:human-fstype
   #:human-time
   #:stat-config
   #:make-stat-config
   #:stat-config-action
   #:stat-config-follow-links-p
   #:stat-config-file-system-p
   #:stat-config-terse-p
   #:stat-config-interpret-escapes-p
   #:stat-config-format-str
   #:stat-config-trailing-delim
   #:stat-config-cached-mode
   #:stat-config-files
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here

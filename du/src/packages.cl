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

(defpackage #:du.cli
  (:nicknames #:du)
  (:use #:cl #:du.api)
  (:import-from #:character-classes
   #:whitespace-char-p)
  (:import-from #:consutils.common
   #:argmatch-message
   #:*help-header*
   #:define-main
   #:program-usage-failure
   #:usage-failure
   #:read-all-fd
   #:system-string
   #:*invocation-name*
   #:diag
   #:diag-errno
   #:with-cli-args
   #:quote-arg
   #:quotef-arg
   #:name-external-format
   #:print-version-info
   #:argmatch
   #:try-help-and-exit)
  (:import-from #:du.api
   #:cstr
   #:cstring
   #:with-cstrings
   #:%setlocale
   #:*program-name*
   #:+lc-all+
   #:du-config-all
   #:du-config-apparent-size
   #:du-config-block-size
   #:du-config-count-links
   #:du-config-excludes
   #:du-config-files
   #:du-config-files0-from
   #:du-config-human-opts
   #:du-config-inodes
   #:du-config-max-depth
   #:du-config-max-depth-specified
   #:du-config-null-terminate
   #:du-config-one-file-system
   #:du-config-separate-dirs
   #:du-config-show-time
   #:du-config-summarize
   #:du-config-symlink-mode
   #:du-config-threshold
   #:du-config-time-format
   #:du-config-time-style
   #:du-config-time-type
   #:du-config-total)
  (:export
   #:quote-string
   #:*quoting-styles*
   #:match-quoting-style
   #:human-readable
   #:parse-block-size
   #:parse-threshold
   #:format-time
   #:duinfo
   #:make-duinfo
   #:duinfo-add
   #:stat-entry
   #:excluded-file-name-p
   #:du-config
   #:make-du-config
   #:parse-cli-args
   #:print-help
   #:print-version
   #:run
   #:main))

;;; packages.cl ends here

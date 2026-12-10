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

(defpackage #:stdbuf.api
  (:use #:cl)
  (:import-from #:character-classes
   #:decimal-digit-char-p
   #:whitespace-char-p)
  (:import-from #:consutils.common
   #:split-string
   #:cstring
   #:errno
   #:cstr
   #:with-cstrings
   #:strerror
   #:clear-errno
   #:quote-arg
   #:exec-command
   #:read-environ-octets
   #:envp-get
   #:envp-set
   #:spawn-process
   #:wait-process
   #:%getenv
   #:%write
   #:write-all
   #:*program-name*
   #:string-bytes
   #:write-string-fd
   #:diag
   #:diag-errno
   #:dir-name
   #:readlink-string
   #:+exit-canceled+
   #:+exit-cannot-invoke+
   #:+exit-enoent+
   #:+ulong-max+)
  (:export
   #:parse-size
   #:parse-mode
   #:dir-name
   #:find-program-path
   #:locate-libstdbuf
   #:set-libstdbuf-options
   #:set-ld-preload
   #:exec-command
   #:spawn-stdbuf))

;;; packages-api.cl ends here

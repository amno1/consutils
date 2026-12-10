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

(defpackage #:pwd.api
  (:use #:cl)
  (:import-from #:consutils.common
   #:with-cstrings
   #:clear-errno
   #:errno
   #:strerror
   #:quote-arg
   #:quoteaf-arg
   #:st-dev
   #:st-ino
   #:sap-byte-string
   #:byte-string
   #:system-string
   #:string-bytes
   #:name-external-format
   #:%close
   #:%readdir
   #:%closedir)
  (:export
   #:logical-getcwd
   #:valid-logical-path-p
   #:physical-getcwd
   #:robust-getcwd
   #:current-directory))

;;; packages-api.cl ends here

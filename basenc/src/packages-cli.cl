;;; packages-cli.cl -- the packages of the three command lines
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

;;; Each program has a package of its own for its command line.
(defpackage #:basenc.cli
  (:use #:cl)
  (:import-from #:basenc.driver
   #:run-cli-main
   #:run
   #:parse-cli-args
   #:print-help
   #:print-version)
  (:export
   #:run-cli-main
   #:run
   #:parse-cli-args
   #:print-help
   #:print-version
   #:main))

(defpackage #:base64.cli
  (:use #:cl)
  (:import-from #:basenc.driver #:run-cli-main)
  (:export #:main))

(defpackage #:base32.cli
  (:use #:cl)
  (:import-from #:basenc.driver #:run-cli-main)
  (:export #:main))

;;; packages-cli.cl ends here

;;; packages-cli.cl -- the package of hostid's command line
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

;;; The package HOSTID.CLI is for a program that runs the command line, as
;;; the program hostid does.
(defpackage #:hostid.cli
  (:use)
  (:import-from #:hostid.driver
   #:main
   #:run
   #:print-help
   #:print-version)
  (:export
   #:main
   #:run
   #:print-help
   #:print-version))

;;; packages-cli.cl ends here

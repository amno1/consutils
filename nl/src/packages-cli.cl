;;; packages-cli.cl -- package for the nl command line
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

;;; The nl program, and other code that runs the command line, uses NL.CLI.
(defpackage #:nl.cli
  (:use)
  (:import-from #:nl.driver
   #:main
   #:run
   #:parse-cli-args
   #:print-help
   #:print-version)
  (:export
   #:main
   #:run
   #:parse-cli-args
   #:print-help
   #:print-version))

;;; packages-cli.cl ends here

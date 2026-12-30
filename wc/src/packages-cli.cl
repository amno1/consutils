;;; packages-cli.cl -- the package of wc's command line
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

;;; The package WC.CLI is for a program that runs the command line, as
;;; the program wc does.
(defpackage #:wc.cli
  (:use)
  (:import-from #:wordcount.driver
   #:main
   #:parse-cli-args
   #:print-help
   #:print-version)
  (:export
   #:main
   #:parse-cli-args
   #:print-help
   #:print-version))

;; What wc/tools/benchmark.cl fills in.
(defpackage #:wc-benchmark
  (:use #:cl)
  (:nicknames #:wcb)
  (:export #:wc-simple #:wc-suite))

;;; packages-cli.cl ends here

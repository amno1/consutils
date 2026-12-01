;;; packages-applets.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; One package per applet, each exporting just MAIN.  The names BASE64,
;;; BASE32 and BASENC collide only in name with the functions
;;; BASENC.API:BASE64 etc., the :base64 mode keywords and the ASDF systems
;;; of the same name; those are different namespaces, so there is no clash.

;;; Code:

(in-package #:cl-user)

(defpackage #:base64
  (:use #:cl)
  (:import-from #:basenc.cli #:run-cli-main)
  (:export #:main))

(defpackage #:base32
  (:use #:cl)
  (:import-from #:basenc.cli #:run-cli-main)
  (:export #:main))

(defpackage #:basenc
  (:use #:cl)
  (:import-from #:basenc.cli #:run-cli-main)
  (:export #:main))

;;; packages-applets.cl ends here

;;; packages.cl -- the packages of basenc, base64 and base32 for Lisp programs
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

;;; The package BASENC holds what a Lisp program needs, nothing else.
(defpackage #:basenc
  (:use)
  (:export
   #:basenc
   #:basenc-string))

;;; The package BASE64 holds what a Lisp program needs, nothing else.
(defpackage #:base64
  (:use)
  (:export
   #:base64
   #:base64-string))

;;; The package BASE32 holds what a Lisp program needs, nothing else.
(defpackage #:base32
  (:use)
  (:export
   #:base32
   #:base32-string))

;;; packages.cl ends here

;;; cli-options.cl -- the command line of head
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

;;; Commentary:

;;; The options, and the old form `head -5q', which is only understood as the
;;; first argument.

;;; Code:

(in-package :head)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (head-config (:copier nil))
  (files nil :type list)
  (count 10 :type fixnum)
  (lines t :type boolean)
  (delim 10 :type (unsigned-byte 8))
  (elide nil :type boolean)
  (headers :several))               ; :SEVERAL, :ALWAYS or :NEVER

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("bytes"               :required #\c)
    ("lines"               :required #\n)
    ("-presume-input-pipe" nil       :presume-pipe)
    ("quiet"               nil       #\q)
    ("silent"              nil       #\q)
    ("verbose"             nil       #\v)
    ("zero-terminated"     nil       #\z)
    ("help"                nil       :help)
    ("version"             nil       :version)))

(defparameter *short-options* "c:n:qvz0123456789")

;;; cli-options.cl ends here

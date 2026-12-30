;;; cli-options.cl -- the command line of tail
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

;;; Commentary:

;;; The options, and the old form `tail -5f', which is only understood when it
;;; is the only option and at most one file follows it.

;;; Code:

(in-package :tail.cli)

(declaim (optimize (speed 3) (safety 1)))

;; A double float is boxed when read through its accessor.
(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(defstruct (tail-config (:copier nil))
  (files nil :type list)
  (count 10 :type index)
  (lines t :type boolean)
  (from-start nil :type boolean)
  (delim 10 :type (unsigned-byte 8))
  (follow nil :type (member nil :descriptor :name))
  (retry nil :type boolean)
  (headers :several :type (member :several :always :never))
  (sleep 1d0 :type double-float)
  (max-unchanged 5 :type index)
  (pids nil :type list)
  (debug nil :type boolean)
  (disable-inotify nil :type boolean))
(declaim (sb-ext:unmuffle-conditions sb-ext:compiler-note))

(declaim (type list *long-options*))
(defparameter *long-options*
  ;; name, argument (NIL, :REQUIRED, :OPTIONAL), key
  '(("bytes"               :required #\c)
    ("debug"               nil       :debug)
    ("follow"              :optional :follow)
    ("lines"               :required #\n)
    ("max-unchanged-stats" :required :max-unchanged)
    ("-disable-inotify"    nil       :disable-inotify)
    ("pid"                 :required :pid)
    ("-presume-input-pipe" nil       :presume-pipe)
    ("quiet"               nil       #\q)
    ("retry"               nil       :retry)
    ("silent"              nil       #\q)
    ("sleep-interval"      :required #\s)
    ("verbose"             nil       #\v)
    ("zero-terminated"     nil       #\z)
    ("help"                nil       :help)
    ("version"             nil       :version)))

(defparameter *short-options* "c:n:fFqs:vz0123456789")


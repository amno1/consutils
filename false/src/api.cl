;;; api.cl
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

;;; Pure argument classification for false, matching GNU true.c (`if (argc ==
;;; 2)').

;;; Code:

(in-package :false.api)

(declaim (optimize (speed 3) (safety 1)))

(declaim (ftype (function (list) (values keyword &optional)) classify-args))

(defun classify-args (args)
  "Recognise --help or --version only when it is the sole argument."
  ;; The argument is a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (and args (null (cdr args)))
      (let ((arg (first args)))
        (cond
          ((string= arg "--help") :help)
          ((string= arg "--version") :version)
          (t :exit)))
      :exit))

;;; api.cl ends here

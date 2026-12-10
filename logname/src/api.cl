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

;;; The one thing logname knows: the name getlogin(3) reports.  POSIX
;;; requires getlogin and forbids a fallback to $LOGNAME, $USER or the
;;; user database, so there is none.

;;; Code:

(in-package :logname.api)

(defun login-name ()
  "Return the login name of the user via getlogin_r(3), or NIL if none."
  (loop for size of-type fixnum = 256 then (* size 2)
        while (<= size 4096)
        do (let ((buf (make-array size :element-type '(unsigned-byte 8))))
             (sb-sys:with-pinned-objects (buf)
               (let ((rc (%getlogin-r (sb-sys:vector-sap buf) size)))
                 (cond
                   ((zerop rc)
                    (let ((len (or (position 0 buf) size)))
                      (return (when (plusp len)
                                (system-string buf len)))))
                   ((= rc +erange+))
                   (t (return nil))))))))

;;; api.cl ends here

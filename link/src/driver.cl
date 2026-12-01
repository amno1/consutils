;;; driver.cl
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

;;; Driver for link.

;;; Code:

(in-package :link)

(declaim (optimize (speed 3) (safety 1)))

(defun run (config)
  "Execute link according to CONFIG; returns 0 on success, 1 on failure."
  (let ((err (link-file (link-config-file1 config) (link-config-file2 config))))
    (cond
      (err
       (diag-errno err "cannot create link ~a to ~a"
                   (quoteaf-arg (link-config-file2 config))
                   (quoteaf-arg (link-config-file1 config)))
       1)
      (t 0))))

;;; driver.cl ends here

;;; main.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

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

;;; Entry point for the unlink program.

;;; Code:

(in-package :unlink)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("unlink")
  (multiple-value-bind (file terminal)
      (parse-cli-args (rest sb-ext:*posix-argv*))
    (case terminal
      (:help    (print-help)    0)
      (:version (print-version) 0)
      (t (unlink-driver file)))))

;;; main.cl ends here

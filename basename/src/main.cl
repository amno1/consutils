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

;;; Entry point for the basename program.

;;; Code:

(in-package :basename)

(declaim (optimize (speed 3) (safety 1)))

(defun should-quote-output-p (zero)
  "Mirror GNU basename: quote only when stdout is a TTY, -z is not in
   effect, and QUOTING_STYLE is not \"literal\"."
  (and (not zero)
       (plusp (the fixnum (sb-unix:unix-isatty 1)))
       (let ((style (sb-ext:posix-getenv "QUOTING_STYLE")))
         (not (and style (string-equal style "literal"))))))

(define-main ("basename")
  (let* ((config (parse-cli-args (rest sb-ext:*posix-argv*)))
         (zero   (basename-config-zero config))
         (suffix (basename-config-suffix config))
         (names  (basename-config-names config))
         (quote  (should-quote-output-p zero)))
    (write-names
     (with-output-to-string (out)
       (basename-batch names :suffix suffix :zero zero :quote quote
                             :stream out)))))

;;; main.cl ends here

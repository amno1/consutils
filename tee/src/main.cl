;;; main.cl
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

;;; Entry point.

;;; Code:

(in-package #:tee.driver)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("tee")
  (multiple-value-bind (config action)
      (parse-cli-args (rest sb-ext:*posix-argv*))
    (with-help-and-version action
      (when (tee-config-ignore-interrupts config)
        (sb-sys:enable-interrupt sb-unix:sigint :ignore))
      ;; By default die quietly of SIGPIPE, as the C program does;
      ;; with --output-error a broken pipe is an ordinary EPIPE.
      ;; define-main has already given SIGPIPE its inherited setting.
      (unless (eq (tee-config-output-error config) :sigpipe)
        (sb-sys:enable-interrupt sb-unix:sigpipe :ignore))
      (run config :close-stdin t))))

;;; main.cl ends here

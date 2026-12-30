;;; main.cl -- the entry point of tail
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

(in-package #:tail.driver)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("tail" :handle-interrupt nil)
  ;; Control-C ends a -f run by signal, as it does GNU tail.
  (unless (ignored-at-start-p sb-unix:sigint)
    (sb-sys:enable-interrupt sb-unix:sigint :default))
  ;; A bad number is reported while the options are read, so the catch is here.
  (catch 'tail-exit
    (multiple-value-bind (config action)
        (parse-cli-args (rest sb-ext:*posix-argv*))
      (with-help-and-version action
        (run config :close-stdin t)))))

;;; main.cl ends here

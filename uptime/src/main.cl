;;; main.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Code:

(in-package #:uptime.driver)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("uptime")
  (multiple-value-bind (operands terminal)
      (parse-standard-args (rest sb-ext:*posix-argv*))
    (with-help-and-version terminal
      (run-with-utmp-operand operands #'uptime-driver))))

;;; main.cl ends here

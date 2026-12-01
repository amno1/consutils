;;; main.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Code:

(in-package :uptime)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("uptime")
  (multiple-value-bind (operands terminal)
      (parse-cli-args (rest sb-ext:*posix-argv*))
    (declare (type list operands))
    (case terminal
      (:help    (print-help)    0)
      (:version (print-version) 0)
      (t
       (case (length operands)
         ((0) (uptime-driver +utmp-file+ t))
         ((1) (uptime-driver (first operands) nil))
         (t (program-usage-failure "extra operand ~a"
                                   (quote-arg (second operands)))))))))

;;; main.cl ends here

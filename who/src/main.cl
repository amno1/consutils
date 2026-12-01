;;; main.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; Entry point. Handles the operand-count switch from who.c's main.

;;; Code:

(in-package :who)

(declaim (optimize (speed 3) (safety 1)))

(define-main ("who"
              :extra-handlers
              ((sb-posix:syscall-error (e)
                 (format *error-output* "~a: ~a: ~a~%"
                         *program-name*
                         (or (cadr sb-ext:*posix-argv*) "")
                         (sb-int:strerror (sb-posix:syscall-errno e)))
                 1)))
  (multiple-value-bind (config operands)
      (parse-cli-args (rest sb-ext:*posix-argv*))
    (declare (type list operands))
    (case (length operands)
      ((0) (who config +utmp-file+ t) 0)
      ((1) (who config (first operands) nil) 0)
      ((2) ;; "who am i" / "who mom likes" -- imply -m, use default file.
           (setf (who-config-my-line-only config) t)
           (who config +utmp-file+ t)
           0)
      (t (program-usage-failure "extra operand ~a"
                                (quote-arg (third operands)))))))

;;; main.cl ends here

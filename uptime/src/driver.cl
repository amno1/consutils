;;; driver.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; print-uptime and the uptime driver. Both return status; the CLI
;;; wrapper in main.cl combines with MAX and exits.

;;; Code:

(in-package :uptime.api)

(declaim (optimize (speed 3) (safety 1)))

(defun print-uptime (entries &key read-failed (read-errno 0)
                                (stream *standard-output*)
                                (error-stream *error-output*))
  "Print the uptime line. Returns 0 on success, 1 on any error. Mirrors
   who.c/uptime.c's print_uptime."
  ;; Times and load averages are formatted generically.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (boot-time user-count) (%boot-and-users entries)
    (let ((status 0))

      ;; 1. Missing boot time → warning but continue.
      (when (zerop boot-time)
        (cond
          (read-failed
           (format error-stream "~a: couldn't get boot time: ~a~%"
                   *program-name* (strerror read-errno)))
          (t
           (format error-stream "~a: couldn't get boot time~%" *program-name*)))
        (setf status 1))

      ;; 2. Current time.
      (let ((time-now (handler-case (get-universal-time) (error () nil)))
            (time-now-unix nil))
        (when time-now
          (setf time-now-unix (- time-now +unix-to-universal+)))

        ;; 2a. Clock.
        (if time-now
            (multiple-value-bind (s m h) (decode-universal-time time-now)
              (format stream " ~2,'0d:~2,'0d:~2,'0d  " h m s))
            (progn
              (format stream " ??:????  ")
              (setf status 1)))

        ;; 2b. Uptime.
        (multiple-value-bind (days hours mins)
            (compute-uptime time-now-unix boot-time)
          (cond
            (days
             (if (plusp days)
                 (format stream "up ~d day~:[s~;~] ~2d:~2,'0d,  "
                         days (= days 1) hours mins)
                 (format stream "up ~2d:~2,'0d,  " hours mins)))
            (t
             (format stream "up ???? days ??:??,  ")
             (setf status 1))))

        ;; 3. Users.
        (format stream "~d user~:[s~;~]" user-count (= user-count 1))

        ;; 4. Load average.
        (let ((avg (get-loadavg)))
          (cond
            ((null avg)
             (terpri stream))
            (t
             (when (>= (length avg) 1)
               (format stream ",  load average: ~,2f" (first avg)))
             (when (>= (length avg) 2)
               (format stream ", ~,2f" (second avg)))
             (when (>= (length avg) 3)
               (format stream ", ~,2f" (third avg)))
             (terpri stream))))

        status))))

(defun uptime-driver (filename check-pids &key (stream *standard-output*)
                                                  (error-stream *error-output*))
  "Read FILENAME then call PRINT-UPTIME, returning its status."
  (declare (type string filename))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (entries errno)
      (read-utmp filename :check-pids check-pids)
    (print-uptime entries
                  :read-failed (and errno t)
                  :read-errno (or errno 0)
                  :stream stream
                  :error-stream error-stream)))

;;; driver.cl ends here

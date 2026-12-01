;;; api.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; Pure arithmetic and syscall wrappers. No formatting, no streams.

;;; Code:

(in-package :uptime.api)

(declaim (optimize (speed 3) (safety 1)))


;;; getloadavg

(sb-alien:define-alien-routine ("getloadavg" %getloadavg) sb-alien:int
  (loadavg sb-sys:system-area-pointer)
  (nelem sb-alien:int))

(defun get-loadavg ()
  "Return a list of up to 3 doubles from getloadavg(3), or NIL on failure."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (sb-alien:with-alien ((avg (array sb-alien:double 3)))
        (let ((n (%getloadavg (sb-alien:alien-sap avg) 3)))
          (when (>= n 0)
            (loop for i below n collect (sb-alien:deref avg i)))))
    (error () nil)))


;;; Boot time and user count

(defun %boot-and-users (entries)
  "Return the time of the last BOOT_TIME entry in ENTRIES, 0 if there is none,
and the number of user entries."
  (declare (type list entries))
  (let ((boot 0)
        (users 0))
    (declare (type fixnum users))
    (dolist (e entries (values boot users))
      (when (user-process-p e)
        (incf users))
      (when (= (utmp-entry-ut-type e) +boot-time+)
        (setf boot (utmp-entry-ut-tv-sec e))))))

(defun user-process-count (entries)
  "Count the user entries."
  (nth-value 1 (%boot-and-users entries)))

(defun last-boot-time (entries)
  "Return the ut_tv.tv_sec of the last BOOT_TIME entry, or 0 if none."
  (nth-value 0 (%boot-and-users entries)))

(defun compute-uptime (now-unix boot-time)
  "Return (VALUES DAYS HOURS MINUTES) for UPTIME = NOW-UNIX - BOOT-TIME,
   or NIL when the values make the computation impossible (BOOT-TIME = 0,
   subtraction would underflow, or the result is negative)."
  (declare (type (or null (signed-byte 62)) now-unix)
           (type (signed-byte 62) boot-time))
  (when (and now-unix (plusp boot-time) (>= now-unix boot-time))
    (let ((secs (- now-unix boot-time)))
      (values (floor secs 86400)
              (floor (mod secs 86400) 3600)
              (floor (mod secs 3600) 60)))))

;;; api.cl ends here

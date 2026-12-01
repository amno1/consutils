;;; common.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Commentary:

;;; Shared: shell quoting, argv[0] basename, universal-time/Unix-time bridges.

;;; Code:

(in-package :who.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Seconds between 1900-01-01 and 1970-01-01 (CL universal-time epoch
;;; vs. Unix epoch).
(defconstant +unix-to-universal+ 2208988800)

(defvar *boottime* 0
  "Most recent BOOT_TIME seen during scan-entries. Passed to IDLE-STRING.")

;;; common.cl ends here

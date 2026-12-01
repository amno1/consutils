;;; common.cl
;;; Copyright (C) 2026  Arthur Miller

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; Code:

(in-package :uptime.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Seconds from 1900-01-01 (CL universal-time epoch) to 1970-01-01
;;; (Unix epoch).  (get-universal-time) - this = Unix seconds.
(defconstant +unix-to-universal+ 2208988800)

;;; common.cl ends here

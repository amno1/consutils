;;; driver.cl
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

;;; Driver for stat.

;;; Code:

(in-package #:stat.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %do-statfs (filename fmt escapes-p delim follow-links-p)
  (with-cstrings (filename)
    (when (string= filename "-")
      (diag
       "using ~a to denote standard input does not work in file system mode"
       (quoteaf-arg filename))
      (return-from %do-statfs nil))
    (multiple-value-bind (info err) (query-statfs filename)
      (unless info
        (diag-errno err "cannot read file system information for ~a"
                    (quoteaf-arg filename))
        (return-from %do-statfs nil))
      (not (print-formatted fmt t escapes-p delim filename
                            info follow-links-p)))))

(defun %do-stat (filename fmt fmt2 mask escapes-p delim follow-links-p
                 cached-mode)
  (with-cstrings (filename)
    (multiple-value-bind (info err)
        (query-statx filename follow-links-p cached-mode mask)
      (unless info
        (if (string= filename "-")
            (diag-errno err "cannot stat standard input")
            (diag-errno err "cannot statx ~a" (quoteaf-arg filename)))
        (return-from %do-stat nil))
      (let* ((fmode (mode-type (statx-info-mode info)))
             (use-fmt (if (or (= fmode +s-ifblk+) (= fmode +s-ifchr+))
                          fmt2
                          fmt)))
        (not (print-formatted use-fmt nil escapes-p delim
                              filename info follow-links-p))))))

(defun run (config)
  "Display status of all files in CONFIG; returns 0 on success, 1 on failure."
  (let* ((fs-p (stat-config-file-system-p config))
         (terse-p (stat-config-terse-p config))
         (follow-p (stat-config-follow-links-p config))
         (cached (stat-config-cached-mode config))
         (fmt-opt (stat-config-format-str config))
         (escapes-p (stat-config-interpret-escapes-p config))
         (delim (stat-config-trailing-delim config))
         (selinux-p (and (null fmt-opt) (not fs-p) (selinux-enabled-p)))
         (fmt (or fmt-opt (default-format fs-p terse-p nil selinux-p)))
         (fmt2 (if (or fs-p terse-p fmt-opt)
                   fmt
                   (default-format nil nil t selinux-p)))
         (mask (if fs-p 0 (format-to-mask fmt)))
         (ok t))
    (with-run-caches
      (dolist (file (stat-config-files config))
        (unless (if fs-p
                    (%do-statfs file fmt escapes-p delim follow-p)
                    (%do-stat file fmt fmt2 mask escapes-p delim follow-p
                              cached))
          (setf ok nil))))
    (if ok 0 +exit-failure+)))

;;; driver.cl ends here

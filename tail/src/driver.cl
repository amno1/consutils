;;; driver.cl -- run tail over its files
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

;;; Prints the end of every file, and with -f goes on to watch them.  RUN does
;;; not exit the process; it returns the status.

;;; Code:

(in-package #:tail.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %check-stdin-following (specs)
  "Complain about following standard input, among SPECS, where it cannot work."
  (declare (type list specs))
  (when (some (lambda (spec) (%stdin-name-p (spec-name spec))) specs)
    (when (eq (tail-config-follow *config*) :name)
      (%die "cannot follow '-' by name"))
    (let ((blocking (and (null (tail-config-pids *config*))
                         (null (rest specs))
                         (let ((info (fd-status 0)))
                           (and info
                                (not (mode-type-p (file-status-mode info)
                                                  +s-ifreg+)))))))
      (unless (or blocking (zerop (%isatty 0)))
        (diag "warning: following standard input indefinitely is ~
               ineffective")))))

(defun %ignore-pipes (specs)
  "Stop following standard input where it is a pipe, and return true if any of
SPECS is left to follow."
  (declare (type list specs))
  (loop with viable = nil
        for spec in specs
        do (if (and (%stdin-name-p (spec-name spec))
                    (not (spec-ignore spec))
                    (>= (spec-fd spec) 0)
                    (mode-type-p (spec-mode spec) +s-ififo+))
               (setf (spec-fd spec) -1
                     (spec-errnum spec) -1
                     (spec-ignore spec) t)
               (setf viable t))
        finally (return viable)))

(defun %any-file-p (specs predicate)
  "True if some file of SPECS is open and satisfies PREDICATE."
  (declare (type list specs)
           (type function predicate))
  (some (lambda (spec)
          (and (>= (spec-fd spec) 0) (funcall predicate spec)))
        specs))

(defun %inotify-usable-p (specs ok)
  "True if inotify can watch the files of SPECS.  OK is whether all of them
could be read."
  (declare (type list specs))
  (not (or (tail-config-disable-inotify *config*)
           (some (lambda (spec)
                   (or (and (not (spec-ignore spec))
                            (%stdin-name-p (spec-name spec)))
                       (file-type-p (spec-name spec) +s-iflnk+ nil)))
                 specs)
           (%any-file-p specs #'spec-remote)
           (not (%any-file-p specs (lambda (spec) (not (spec-remote spec)))))
           (%any-file-p specs
                        (lambda (spec)
                          (not (or (mode-type-p (spec-mode spec) +s-ifreg+)
                                   (mode-type-p (spec-mode spec)
                                                +s-ififo+)))))
           (and (not ok) (eq (tail-config-follow *config*) :descriptor)))))

(defun %try-inotify (specs)
  "Watch the files of SPECS with inotify for as long as that works."
  (declare (type list specs))
  (multiple-value-bind (watcher errno)
      (sb-notify:open-watcher
       :names (eq (tail-config-follow *config*) :name)
       :keep-moved (tail-config-retry *config*)
       :external-format (conslib.common:name-external-format))
    (when watcher
      (unwind-protect (%watch-changes watcher specs)
        (sb-notify:close-watcher watcher)))
    (diag "inotify cannot be used, reverting to polling~@[: ~a~]"
          (and errno (strerror errno)))))

(defun %follow (specs ok)
  "Go on printing what is added to the files of SPECS.  OK is whether all of
them could be read."
  (declare (type list specs))
  (let ((output (fd-status 1)))
    (unless output
      (%die "standard output: ~a" (strerror (errno))))
    (let ((*monitor-output* (mode-type-p (file-status-mode output) +s-ififo+))
          (*pids* (tail-config-pids *config*))
          (*last* (car (last specs)))
          (*disable-inotify* (not (%inotify-usable-p specs ok))))
      (unless *disable-inotify*
        (%try-inotify specs))
      (setf *disable-inotify* t)
      (%tail-forever specs))))

(defun %make-specs (files)
  "Return a SPEC for each of FILES, or for standard input if there are none."
  (declare (type list files))
  (loop for name in (or files (list "-"))
        collect (make-spec name (if (%stdin-name-p name)
                                    "standard input"
                                    name))))

(defun %nothing-to-do-p ()
  "True if nothing would ever be printed."
  (and (not (tail-config-follow *config*))
       (= (tail-config-count *config*)
          (if (tail-config-from-start *config*) +largest-count+ 0))))

(defun %close-standard-input ()
  "Close standard input, giving up if that fails."
  (when (minusp (%close 0))
    (%die "-: ~a" (strerror (errno)))))

(defun %run (close-stdin)
  "Do the work of RUN."
  (when (%nothing-to-do-p)
    (return-from %run 0))
  (let ((specs (%make-specs (tail-config-files *config*))))
    (when (tail-config-follow *config*)
      (%check-stdin-following specs))
    (setf *headers* (case (tail-config-headers *config*)
                      (:always t)
                      (:never nil)
                      (t (and (rest specs) t))))
    (let ((ok (loop with all = t
                    for spec in specs
                    do (unless (%tail-file spec (and (rest specs) t))
                         (setf all nil))
                    finally (return all))))
      (when (and (tail-config-follow *config*) (%ignore-pipes specs))
        (%follow specs ok))
      (when (and close-stdin
                 (some (lambda (spec) (%stdin-name-p (spec-name spec))) specs))
        (%close-standard-input))
      (if ok 0 1))))

(defun run (config &key close-stdin)
  "Do what CONFIG says and return the exit status.
CLOSE-STDIN closes standard input afterwards if it was read, as the program
does."
  (declare (type tail-config config))
  (let ((*config* config)
        (*headers* nil)
        (*first-header* t))
    (catch 'tail-exit
      (%run close-stdin))))

;;; driver.cl ends here

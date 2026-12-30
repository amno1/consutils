;;; repl.cl -- du as Lisp functions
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

;;; What a Lisp program calls.  The command line is elsewhere and is not
;;; loaded for these.

;;; Code:

(in-package #:du.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %du-block-size (block-size human-options)
  "Return the block size BLOCK-SIZE asks for and the options for it."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (integerp block-size)
      (values block-size human-options)
      (multiple-value-bind (size options)
          (du.api:parse-block-size (princ-to-string block-size))
        (unless size
          (error "du: invalid block size ~s" block-size))
        (values size (or options human-options)))))

(defun %du-sizes (bytes human-readable si block-size)
  "Return the block size and human-readable options for DU."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond (bytes (values 1 nil))
        (human-readable (values 1 du.api:*human-options*))
        (si (values 1 du.api:*si-options*))
        (block-size (%du-block-size block-size nil))
        (t (values 1024 nil))))

(defun %du-threshold (threshold)
  "Return THRESHOLD as a number."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((null threshold) 0)
        ((integerp threshold) threshold)
        (t (let ((value (du.api:parse-threshold (princ-to-string threshold))))
             (unless (integerp value)
               (error "du: invalid threshold ~s" threshold))
             value))))

(defun %du-time-format (style)
  "Return the time format the time style STYLE stands for."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (member style '(nil "") :test #'equal)
      (du.api:time-style-format "long-iso")
      ;; What is no time style is taken to be a format.
      (or (du.api:time-style-format style) style)))

(defun du:du (&key (files '(".")) all apparent-size block-size bytes
                   count-links
                   dereference dereference-args exclude files0-from
                   human-readable inodes max-depth null one-file-system
                   separate-dirs show-time si summarize threshold time-style
                   time-type total
                   (stream *standard-output*))
  "Estimate file space usage for FILES according to GNU du options.
Returns the exit status (0 on success, 1 on failure)."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((du.api:*exit-on-error* nil)
        (du.api:*out-stream* stream))
    (multiple-value-bind (size human-options)
        (%du-sizes bytes human-readable si block-size)
      (du.api:run
       (du.api:finish-du-config
        (du.api:make-du-config
        :null-terminate (not (null null))
        :all (not (null all))
        :apparent-size (not (null (or apparent-size bytes)))
        :block-size size
        :human-opts human-options
        :total (not (null total))
        :max-depth max-depth
        :max-depth-specified (not (null (or summarize max-depth)))
        :summarize (not (null summarize))
        :symlink-mode (cond (dereference :logical)
                            (dereference-args :comfollow)
                            (t :physical))
        :count-links (not (null count-links))
        :one-file-system (not (null one-file-system))
        :separate-dirs (not (null separate-dirs))
        :threshold (%du-threshold threshold)
        :inodes (not (null inodes))
        :show-time (not (null show-time))
        :time-type (or time-type :mtime)
        :time-style time-style
        :time-format (%du-time-format time-style)
        :excludes (conslib.lisp:ensure-list exclude)
        :files0-from files0-from
        :files (conslib.lisp:ensure-list files)))))))

(defun du:du-string (&rest options)
  "Return what DU writes, as a string.

OPTIONS are the keyword arguments of DU other than STREAM."
  (with-output-to-string (out)
    (apply #'du:du :stream out options)))

;;; repl.cl ends here

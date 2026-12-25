;;; common.cl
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

;;; Exit statuses of stdbuf and where its library is looked for.

;;; Code:

(in-package :stdbuf.api)

(declaim (optimize (speed 3) (safety 1)))


(defparameter *lib-name* "libstdbuf.so")
(defparameter *build-bin-dir*
  #.(let ((src (or *compile-file-truename* *load-truename*)))
      (when src
        (string-right-trim
         "/"
         (namestring
          (merge-pathnames (make-pathname
                            :directory '(:relative :up :up "bin"))
                           (make-pathname :directory (pathname-directory src)
                                          :name nil :type nil)))))))
(defparameter *build-stdbuf-dir*
  #.(let ((src (or *compile-file-truename* *load-truename*)))
      (when src
        (string-right-trim
         "/"
         (namestring
          (merge-pathnames (make-pathname :directory '(:relative :up))
                           (make-pathname :directory (pathname-directory src)
                                          :name nil :type nil)))))))
(defparameter *fallback-lib-dirs*
  '("/usr/lib/coreutils" "/usr/libexec/coreutils"))

;;; common.cl ends here

;;; inotify.cl -- watch the files for new data with inotify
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

;;; This follows tail_forever_inotify in GNU tail.  Each file is watched, and
;;; by name its directory too, so that a file which reappears is picked up.
;;; %TAIL-FOREVER-INOTIFY returns when inotify cannot do the job, and then the
;;; files are polled.

;;; Code:

(in-package :tail.cli)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (watcher (:copier nil)
                    (:predicate nil)
                    (:constructor make-watcher (fd specs)))
  "The inotify descriptor and what its watches stand for."
  (fd -1 :type fixnum)
  (specs nil :type list)
  (files (make-hash-table) :type hash-table)            ; watch to spec
  (names (make-hash-table :test #'equal) :type hash-table) ; see %NAME-KEY
  (mask +in-modify+ :type (unsigned-byte 32)))


;;; Setting up

(defun %base-name (spec)
  "Return the last part of the name of SPEC."
  (declare (type spec spec))
  (subseq (spec-name spec) (spec-base spec)))

(defun %name-key (watch name)
  "Return the key of the file NAME in the directory watched by WATCH."
  (declare (type fixnum watch)
           (type string name))
  (cons watch name))

(defun %add-watch (watcher name mask)
  "Watch NAME for the events in MASK and return the watch, or -1."
  (declare (type watcher watcher)
           (type string name)
           (type (unsigned-byte 32) mask))
  (values (or (add-watch (watcher-fd watcher) name mask) -1)))

(defun %watch-parent (watcher spec)
  "Watch the directory of SPEC.  Returns false if that cannot be done."
  (declare (type watcher watcher)
           (type spec spec))
  ;; The lengths of the parts of a name are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((name (spec-name spec))
         (length (dir-len (cstr name))))
    (setf (spec-base spec) (last-component-start (cstr name))
          (spec-parent-watch spec)
          (%add-watch watcher
                      (if (zerop length) "." (subseq name 0 length))
                      (logior +in-create+ +in-delete+ +in-moved-to+
                              +in-attrib+ +in-delete-self+)))
    (cond ((minusp (spec-parent-watch spec))
           (if (= (errno) sb-posix:enospc)
               (diag "inotify resources exhausted")
               (diag "cannot watch parent directory of ~a: ~a"
                     (quoteaf-arg name) (strerror (errno))))
           nil)
          (t
           (let ((key (%name-key (spec-parent-watch spec) (%base-name spec))))
             (unless (gethash key (watcher-names watcher))
               (setf (gethash key (watcher-names watcher)) spec)))
           t))))

(defun %watch-file (watcher spec)
  "Watch the file of SPEC.  Returns :WATCHED, :UNWATCHED or :NO-RESOURCES."
  (declare (type watcher watcher)
           (type spec spec))
  (setf (spec-watch spec)
        (%add-watch watcher (spec-name spec) (watcher-mask watcher)))
  (cond ((>= (spec-watch spec) 0)
         (unless (gethash (spec-watch spec) (watcher-files watcher))
           (setf (gethash (spec-watch spec) (watcher-files watcher)) spec))
         :watched)
        ((member (errno) (list sb-posix:enospc sb-posix:enomem))
         (diag "inotify resources exhausted")
         :no-resources)
        (t
         (unless (= (errno) (spec-errnum spec))
           (diag "cannot watch ~a: ~a" (quoteaf-arg (spec-name spec))
                 (strerror (errno))))
         :unwatched)))

(defun %watch-all (watcher)
  "Watch all files of WATCHER.  Returns false if they must be polled instead."
  (declare (type watcher watcher))
  (let ((by-name (eq (tail-config-follow *config*) :name))
        (watched nil)
        (unwatched nil))
    (loop for spec in (watcher-specs watcher)
          unless (spec-ignore spec)
            do (setf (spec-watch spec) -1)
               (when (and by-name (not (%watch-parent watcher spec)))
                 (return-from %watch-all nil))
               (case (%watch-file watcher spec)
                 (:watched (setf watched t))
                 (:no-resources (return-from %watch-all nil))
                 (t (when (>= (spec-fd spec) 0)
                      (setf unwatched t)))))
    (cond ((and (not by-name) unwatched) nil)
          ((and (not by-name) (not watched)) (throw 'tail-exit 1))
          (t t))))



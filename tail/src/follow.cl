;;; follow.cl -- watch the files for new data by polling them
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

;;; This follows tail_forever and recheck in GNU tail.  Each turn looks at
;;; every file, prints what was added to it and sleeps if nothing was.  By name
;;; the file is also opened again now and then, to see if it was replaced.

;;; Code:

(in-package :tail.cli)

(declaim (optimize (speed 3) (safety 1)))

(defvar *disable-inotify* nil "True once inotify is not, or no longer, used.")
(defvar *monitor-output* nil "True to stop when the reader of a pipe is gone.")
(defvar *pids* nil "The processes that are still being waited for.")
(defvar *last* nil "The file that was printed last.")


;;; What is going on around us

(defun %die-pipe ()
  "Leave as if the output had been written to a pipe with no reader."
  (%raise sb-unix:sigpipe)
  (throw 'tail-exit 1))

(defun %check-output-alive ()
  "Stop if the output is a pipe whose reader has gone away."
  (when *monitor-output*
    (multiple-value-bind (ignored seen) (poll-two -1 1 0 0 0)
      (declare (ignore ignored))
      (when (and seen (plusp seen))
        (%die-pipe)))))

(defun %some-writers-exist ()
  "Forget the watched processes that are gone and return true if any are left."
  (setf *pids* (remove-if-not #'process-exists-p *pids*))
  (and *pids* t))

(defun %pause-between-turns ()
  "Sleep for as long as is asked between two looks at the files."
  ;; The seconds are boxed for the call.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((errno (xnanosleep (tail-config-sleep *config*))))
    (when errno
      (%die "cannot read realtime clock: ~a" (strerror errno)))))


;;; Reading what was added

(defun %copy-added (spec fd limit &optional before)
  "Print up to LIMIT bytes that can be read from FD, the file of SPEC, and
return how many there were.
BEFORE, if given, is called before the first of them is printed."
  (declare (type spec spec)
           (type fixnum fd)
           (type index limit)
           (type (or null function) before))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (count kind errno) (dump fd 1 limit before)
    (case kind
      (:write (%write-failed errno))
      (:read (%die "error reading ~a: ~a" (quoteaf-arg (spec-pretty spec))
                   (strerror errno))))
    count))

(defun %read-one-buffer (spec fd)
  "Print one buffer of what can be read from FD, the file of SPEC."
  (declare (type spec spec)
           (type fixnum fd))
  (let ((sap (conslib.io:alloc-pages 8192)))
    (unwind-protect
         (let ((n (conslib.common:%read fd sap 8192)))
           (declare (type fixnum n))
           (cond ((plusp n)
                  (let ((failed (full-write 1 sap n)))
                    (when failed
                      (%write-failed failed))))
                 ((and (minusp n) (/= (errno) sb-posix:eagain))
                  (%die "error reading ~a: ~a" (quoteaf-arg (spec-pretty spec))
                        (strerror (errno)))))
           (max n 0))
      (conslib.common:%free sap))))


;;; Opening a file again

(defun %inaccessible (spec fd errno)
  "Note that the file of SPEC, opened as FD, cannot be used because of ERRNO."
  (declare (type spec spec)
           (type fixnum fd errno))
  (let ((previous (spec-errnum spec)))
    (setf (spec-errnum spec) errno)
    (cond ((not (minusp fd))
           (unless (= previous errno)
             (diag "~a: ~a" (quote-name (spec-pretty spec)) (strerror errno))))
          ((spec-tailable spec)
           (diag "~a has become inaccessible: ~a"
                 (quoteaf-arg (spec-pretty spec)) (strerror errno))))))

(defun %untailable (spec)
  "Note that the name of SPEC now means a file that cannot be followed."
  (declare (type spec spec))
  (let ((previous (spec-errnum spec)))
    (setf (spec-errnum spec) -1
          (spec-ignore spec) (not (and (tail-config-retry *config*)
                                       (eq (tail-config-follow *config*)
                                           :name))))
    (when (or (spec-tailable spec)
              (not (or (minusp previous) (= previous sb-posix:eisdir))))
      (diag "~a has been replaced with an untailable file~a"
            (quoteaf-arg (spec-pretty spec))
            (if (spec-ignore spec) "; giving up on this name" "")))))

(defun %untailable-because (spec what)
  "Give up on SPEC since its name now means WHAT."
  (declare (type spec spec)
           (type simple-string what))
  (setf (spec-errnum spec) -1
        (spec-ignore spec) t)
  (diag "~a has been replaced with an untailable ~a"
        (quoteaf-arg (spec-pretty spec)) what))

(defun %examine (spec fd open-errno)
  "Look at FD, the newly opened file of SPEC.  Returns its status if it can be
followed, and else NIL after noting why not."
  (declare (type spec spec)
           (type fixnum fd open-errno))
  (let ((info (and (>= fd 0) (fd-status fd))))
    (cond ((and (not *disable-inotify*)
                (file-type-p (spec-name spec) +s-iflnk+ nil))
           (%untailable-because spec "symbolic link")
           nil)
          ((null info)
           (%inaccessible spec fd (if (minusp fd) open-errno (errno)))
           nil)
          ((not (%tailable-type-p (file-status-mode info)))
           (%untailable spec)
           nil)
          ((and (setf (spec-remote spec) (%remotep fd spec))
                (not *disable-inotify*))
           (%untailable-because spec "remote file")
           nil)
          (t
           (setf (spec-errnum spec) 0)
           info))))

(defun %adopt (spec fd info previous)
  "Decide whether FD, with status INFO, is a new file for SPEC, whose errnum
was PREVIOUS.  Closes what is not needed and returns true if it is new."
  (declare (type spec spec)
           (type fixnum fd previous)
           (type file-status info))
  (let ((name (quoteaf-arg (spec-pretty spec))))
    (cond ((and (/= previous 0) (/= previous sb-posix:enoent))
           (diag "~a has become accessible" name)
           t)
          ((minusp (spec-fd spec))
           (diag "~a has appeared;  following new file" name)
           t)
          ((not (and (= (spec-dev spec) (file-status-dev info))
                     (= (spec-ino spec) (file-status-ino info))))
           (diag "~a has been replaced;  following new file" name)
           (%close-spec-fd (spec-fd spec) spec)
           t)
          (t
           (%close-spec-fd fd spec)
           nil))))

(defun %recheck (spec blocking)
  "Open the file of SPEC again and take note of what has happened to it.
BLOCKING is 0 or 1 as reads of it may block or not."
  (declare (type spec spec)
           (type fixnum blocking))
  (let* ((stdin (%stdin-name-p (spec-name spec)))
         (previous (spec-errnum spec))
         (fd (if stdin
                 0
                 (%open (spec-name spec)
                        (if (eql blocking 1) 0 sb-posix:o-nonblock) 0)))
         (open-errno (if (minusp fd) (errno) 0))
         (info (%examine spec fd open-errno)))
    (declare (type fixnum fd previous))
    (setf (spec-tailable spec) (and info t))
    (cond ((null info)
           (%close-spec-fd fd spec)
           (%close-spec-fd (spec-fd spec) spec)
           (setf (spec-fd spec) -1))
          ((%adopt spec fd info previous)
           (%record-open spec fd info (if stdin -1 blocking))))))



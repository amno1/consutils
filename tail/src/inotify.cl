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

;;; This follows tail_forever_inotify in GNU tail.  The watches and the event
;;; loop are those of sb-notify; here is what tail does about each change.
;;; %WATCH-CHANGES returns when inotify cannot do the job, and then the files
;;; are polled.

;;; Code:

(in-package #:tail.driver)

(declaim (optimize (speed 3) (safety 1)))


;;; Reporting

(defun %diag-no-room ()
  "Report that there is no room for another watch."
  (diag "inotify resources exhausted"))

(defun %diag-unwatched (spec errno)
  "Report that the file of SPEC cannot be watched because of ERRNO."
  (declare (type spec spec)
           (type fixnum errno))
  (diag "cannot watch ~a: ~a" (quoteaf-arg (spec-name spec))
        (strerror errno)))

(defun %report-stop (why &optional errno)
  "Report WHY watching the files cannot go on, with ERRNO for an error."
  (case why
    (:overflow (diag "inotify event queue overflowed"))
    (:directory-removed
     (diag "directory containing watched file was removed"))
    (:no-room (%diag-no-room))
    (:error (%die "error reading inotify event: ~a" (strerror errno)))))


;;; Setting up

(defun %watch (watcher spec)
  "Watch the file of SPEC.  Returns :WATCHED, :UNWATCHED, or NIL if the files
have to be polled."
  (declare (type spec spec))
  (multiple-value-bind (state errno)
      (sb-notify:watch-item watcher spec (spec-name spec))
    (case state
      (:no-directory
       (if (eql errno sb-posix:enospc)
           (%diag-no-room)
           (diag "cannot watch parent directory of ~a: ~a"
                 (quoteaf-arg (spec-name spec)) (strerror errno)))
       nil)
      (:no-room
       (%diag-no-room)
       nil)
      (:unwatched
       (unless (eql errno (spec-errnum spec))
         (%diag-unwatched spec errno))
       :unwatched)
      (t :watched))))

(defun %watch-all (watcher specs)
  "Watch the files of SPECS.  Returns false if they must be polled instead."
  (declare (type list specs))
  (let ((by-name (eq (tail-config-follow *config*) :name))
        (watched nil)
        (unwatched nil))
    (loop for spec in specs
          unless (spec-ignore spec)
            do (case (%watch watcher spec)
                 ((nil) (return-from %watch-all nil))
                 (:watched (setf watched t))
                 (t (when (>= (spec-fd spec) 0)
                      (setf unwatched t)))))
    (cond ((and (not by-name) unwatched) nil)
          ((and (not by-name) (not watched)) (throw 'tail-exit 1))
          (t t))))


;;; Changes

(defun %changed (spec change errno)
  "Do what CHANGE, with ERRNO if it failed, means for the file of SPEC."
  (declare (type spec spec)
           (type symbol change))
  (case change
    (:modified (%check-spec spec))
    ((:attributes :renamed) (%recheck spec 0))
    (:taken
     ;; Another name has the file now.  Look once more and let it go.
     (when (eq (tail-config-follow *config*) :name)
       (%recheck spec 0))
     (%close-spec-fd (spec-fd spec) spec))
    (:unwatchable (%diag-unwatched spec errno))))


;;; Waiting

(defun %delay ()
  "Return the milliseconds to wait for events, -1 to wait for ever."
  ;; The milliseconds may be a bignum before they are bounded.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((seconds (tail-config-sleep *config*)))
    (cond ((null (tail-config-pids *config*)) -1)
          ((null *pids*) (throw 'tail-exit 0))
          ((or (not (%some-writers-exist)) (<= seconds 0)) 0)
          ((< seconds 2d6) (values (ceiling (* seconds 1000))))
          (t -1))))

(defun %wait-for-events (watcher)
  "Wait until WATCHER has events to read."
  ;; The output is watched too, to see its reader leave.
  (loop (multiple-value-bind (events output)
            (poll-two (sb-notify:watcher-fd watcher)
                      (if *monitor-output* 1 -1) +pollin+ 0 (%delay))
          (cond ((eq events :error)
                 (%die "error waiting for inotify and output events: ~a"
                       (strerror (errno))))
                (events
                 (when (plusp output)
                   (%die-pipe))
                 (return))))))

(defun %check-files-remain (watcher)
  "Stop if WATCHER has no file left that could give an event."
  (when (and (eq (tail-config-follow *config*) :name)
             (not (tail-config-retry *config*))
             (zerop (sb-notify:watched-count watcher)))
    (%die "no files remaining")))

(defun %replacedp (spec)
  "True if the name of SPEC now means another file than the one that is open."
  (declare (type spec spec))
  ;; The device and inode are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((now (path-status (spec-name spec))))
    (and now
         (not (%same-file-p spec now)))))

(defun %first-look (specs)
  "Catch up with what happened to the files of SPECS before they were watched.
Returns false if they have to be polled instead."
  (declare (type list specs))
  (loop for spec in specs
        unless (spec-ignore spec)
          do (if (eq (tail-config-follow *config*) :name)
                 (%recheck spec 0)
                 (when (and (>= (spec-fd spec) 0) (%replacedp spec))
                   (diag "~a was replaced" (quoteaf-arg (spec-pretty spec)))
                   (return nil)))
             (%check-spec spec)
        finally (return t)))

(defun %watch-changes (watcher specs)
  "Print what is added to the files of SPECS as WATCHER tells of changes.
Returns when they have to be polled instead."
  (declare (type list specs))
  (when (and (%watch-all watcher specs) (%first-look specs))
    (when (tail-config-debug *config*)
      (diag "using notification mode"))
    (flet ((still-some () (%check-files-remain watcher)))
      (flet ((wait ()
               (still-some)
               (%wait-for-events watcher)))
        (multiple-value-call #'%report-stop
          (sb-notify:follow-changes watcher #'%changed
                                    :wait #'wait :before #'still-some))))))

;;; inotify.cl ends here

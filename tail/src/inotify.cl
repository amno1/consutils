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

(in-package #:tail.driver)

(declaim (optimize (speed 3) (safety 1)))

(defstruct (watcher (:copier nil)
                    (:predicate nil)
                    (:constructor make-watcher (fd specs)))
  "The inotify descriptor and what its watches stand for."
  (fd -1 :type fixnum)
  (specs nil :type list)
  (files (make-hash-table) :type hash-table)            ; watch to spec
  (names (make-hash-table :test #'equal) :type hash-table) ; see %NAME-KEY
  (mask sb-notify:+in-modify+ :type (unsigned-byte 32)))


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
  (values (or (sb-notify:add-watch (watcher-fd watcher) name mask) -1)))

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
                      (logior sb-notify:+in-create+ sb-notify:+in-delete+
                              sb-notify:+in-moved-to+ sb-notify:+in-attrib+
                              sb-notify:+in-delete-self+)))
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


;;; Printing

(defun %check-spec (spec previous)
  "Print what was added to the file of SPEC, with a header if PREVIOUS was
another file.  Returns the file printed last."
  (declare (type spec spec))
  (let ((fd (spec-fd spec)))
    (when (minusp fd)
      (return-from %check-spec previous))
    (let ((info (fd-status fd))
          (regular (mode-type-p (spec-mode spec) +s-ifreg+)))
      (when (null info)
        (setf (spec-errnum spec) (errno))
        (%close-spec-fd fd spec)
        (setf (spec-fd spec) -1)
        (return-from %check-spec previous))
      (cond ((and regular (< (file-status-size info) (spec-read-pos spec)))
             (diag "~a: file truncated" (quote-name (spec-pretty spec)))
             (setf (spec-read-pos spec)
                   (or (seek fd 0 sb-posix:seek-set) 0)))
            ((and regular
                  (= (file-status-size info) (spec-read-pos spec))
                  (= (spec-mtime-sec spec) (file-status-mtime-sec info))
                  (= (spec-mtime-nsec spec) (file-status-mtime-nsec info)))
             (return-from %check-spec previous)))
      (%print-added spec fd previous regular))))

(defun %print-added (spec fd previous regular)
  "Do the printing of %CHECK-SPEC, for the file of SPEC open on FD."
  (declare (type spec spec)
           (type fixnum fd))
  (flet ((header ()
           (%write-header (spec-pretty spec))))
    (declare (dynamic-extent #'header))
    (let ((total (%copy-added spec fd +largest-count+
                              (and *headers* (not (eq spec previous))
                                   #'header))))
      (declare (type index total))
      (if (zerop total)
          previous
          (progn
            (when regular
              (setf (spec-read-pos spec)
                    (min +largest-count+ (+ (spec-read-pos spec) total))))
            spec)))))


;;; Events

(defun %forget-watch (watcher spec)
  "Drop the watch on the file of SPEC."
  (declare (type watcher watcher)
           (type spec spec))
  (sb-notify:remove-watch (watcher-fd watcher) (spec-watch spec))
  (remhash (spec-watch spec) (watcher-files watcher)))

(defun %rewatch (watcher spec new)
  "Make NEW the watch of the file of SPEC, which may have been another one."
  (declare (type watcher watcher)
           (type spec spec)
           (type fixnum new))
  (when (>= (spec-watch spec) 0)
    (%forget-watch watcher spec))
  (setf (spec-watch spec) new)
  (unless (minusp new)
    ;; A file that was moved onto the name brings its watch along, and the
    ;; file that had it is then looked at once more and let go.
    (let ((other (gethash new (watcher-files watcher))))
      (remhash new (watcher-files watcher))
      (when (and other (not (eq other spec)))
        (when (eq (tail-config-follow *config*) :name)
          (%recheck other 0))
        (setf (spec-watch other) -1)
        (%close-spec-fd (spec-fd other) other)))
    (setf (gethash new (watcher-files watcher)) spec)))

(defun %name-event (watcher watch mask name)
  "Handle the events MASK on NAME in the directory watched by WATCH.  Returns
the file concerned, NIL if none is, or :POLL."
  (declare (type watcher watcher)
           (type fixnum watch mask)
           (type string name))
  (let ((spec (gethash (%name-key watch name) (watcher-names watcher)))
        (new -1))
    (declare (type fixnum new))
    (unless spec
      (return-from %name-event nil))
    (unless (logtest mask sb-notify:+in-delete+)
      (setf new (%add-watch watcher (spec-name spec) (watcher-mask watcher)))
      (when (minusp new)
        (cond ((member (errno) (list sb-posix:enospc sb-posix:enomem))
               (diag "inotify resources exhausted")
               (return-from %name-event :poll))
              (t (diag "cannot watch ~a: ~a" (quoteaf-arg (spec-name spec))
                       (strerror (errno))))))
      ;; Only the attributes changed if the watch is the same.
      (when (or (minusp (spec-watch spec)) (/= new (spec-watch spec)))
        (%rewatch watcher spec new)
        (when (minusp new)
          (return-from %name-event nil))))
    (when (eq (tail-config-follow *config*) :name)
      (%recheck spec 0))
    spec))

(defun %parent-removed-p (watcher watch)
  "True if WATCH is on the directory of one of the files of WATCHER."
  (declare (type watcher watcher)
           (type fixnum watch))
  (some (lambda (spec) (= watch (spec-parent-watch spec)))
        (watcher-specs watcher)))

(defun %file-event (watcher spec mask previous)
  "Handle the events MASK on the file of SPEC.  Returns the file printed last."
  (declare (type watcher watcher)
           (type spec spec)
           (type fixnum mask))
  (cond ((logtest mask (logior sb-notify:+in-attrib+ sb-notify:+in-delete+
                               sb-notify:+in-delete-self+
                               sb-notify:+in-move-self+))
         (when (or (logtest mask sb-notify:+in-delete-self+)
                   (and (not (tail-config-retry *config*))
                        (logtest mask sb-notify:+in-move-self+)))
           (%forget-watch watcher spec))
         (%recheck spec 0)
         previous)
        (t (%check-spec spec previous))))

(defun %event (watcher watch mask name previous)
  "Handle one event.  Returns the file printed last, or :POLL."
  (declare (type watcher watcher)
           (type fixnum watch mask)
           (type (or null string) name))
  (cond ((logtest mask sb-notify:+in-q-overflow+)
         (diag "inotify event queue overflowed")
         :poll)
        ((and (logtest mask sb-notify:+in-delete-self+) (null name)
              (%parent-removed-p watcher watch))
         (diag "directory containing watched file was removed")
         :poll)
        (t
         (let ((spec (cond ((null name)
                            (gethash watch (watcher-files watcher)))
                           ((eq (tail-config-follow *config*) :name)
                            (%name-event watcher watch mask name)))))
           (case spec
             ((nil) previous)
             (:poll :poll)
             (t (%file-event watcher spec mask previous)))))))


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
  (declare (type watcher watcher))
  ;; The output is watched too, to see its reader leave.
  (loop (multiple-value-bind (events output)
            (poll-two (watcher-fd watcher) (if *monitor-output* 1 -1)
                      +pollin+ 0 (%delay))
          (cond ((eq events :error)
                 (%die "error waiting for inotify and output events: ~a"
                       (strerror (errno))))
                (events
                 (when (plusp output)
                   (%die-pipe))
                 (return))))))

(defun %check-files-remain (watcher)
  "Stop if WATCHER has no file left that could give an event."
  (declare (type watcher watcher))
  (when (and (eq (tail-config-follow *config*) :name)
             (not (tail-config-retry *config*))
             (zerop (hash-table-count (watcher-files watcher))))
    (%die "no files remaining")))

(defun %read-events (watcher previous)
  "Handle the events that have arrived, after waiting for one.  Returns the
file printed last, or :POLL."
  (declare (type watcher watcher))
  (%check-files-remain watcher)
  (%wait-for-events watcher)
  (flet ((handle (watch mask cookie name)
           (declare (type fixnum watch)
                    (type (unsigned-byte 32) mask)
                    (type (or null (simple-array (unsigned-byte 8) (*))) name)
                    (ignore cookie))
           (%check-files-remain watcher)
           (setf previous
                 (%event watcher watch mask
                         (and name (system-string name (length name)))
                         previous))
           (when (eq previous :poll)
             (return-from %read-events :poll))))
    (declare (dynamic-extent #'handle))
    (multiple-value-bind (done errno)
        (sb-notify:read-events (watcher-fd watcher) #'handle)
      (unless done
        (%die "error reading inotify event: ~a" (strerror errno)))))
  previous)

(defun %replacedp (spec)
  "True if the name of SPEC now means another file than the one that is open."
  (declare (type spec spec))
  ;; The device and inode are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((now (path-status (spec-name spec))))
    (and now
         (not (and (= (file-status-dev now) (spec-dev spec))
                   (= (file-status-ino now) (spec-ino spec)))))))

(defun %first-look (watcher)
  "Catch up with what happened before the watches were there.  Returns the file
printed last, or :POLL."
  (declare (type watcher watcher))
  (loop with previous = (car (last (watcher-specs watcher)))
        for spec in (watcher-specs watcher)
        unless (spec-ignore spec)
          do (if (eq (tail-config-follow *config*) :name)
                 (%recheck spec 0)
                 (when (>= (spec-fd spec) 0)
                   (when (%replacedp spec)
                     (diag "~a was replaced" (quoteaf-arg (spec-pretty spec)))
                     (return :poll))))
             (setf previous (%check-spec spec previous))
        finally (return previous)))

(defun %tail-forever-inotify (fd specs)
  "Print what is added to the files of SPECS, watched with the inotify
descriptor FD.  Returns when they have to be polled instead."
  (declare (type fixnum fd)
           (type list specs))
  (let ((watcher (make-watcher fd specs)))
    (when (eq (tail-config-follow *config*) :name)
      (setf (watcher-mask watcher)
            (logior sb-notify:+in-modify+ sb-notify:+in-attrib+
                    sb-notify:+in-delete-self+
                    sb-notify:+in-move-self+)))
    (unless (%watch-all watcher)
      (return-from %tail-forever-inotify nil))
    (let ((previous (%first-look watcher)))
      (when (and (not (eq previous :poll))
                 (tail-config-debug *config*))
        (diag "using notification mode"))
      (loop until (eq previous :poll)
            do (setf previous (%read-events watcher previous))))))

;;; inotify.cl ends here

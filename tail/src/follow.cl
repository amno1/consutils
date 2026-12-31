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

(in-package #:tail.driver)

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
  (let ((errno (conslib.duration:xnanosleep (tail-config-sleep *config*))))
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
  (multiple-value-bind (count kind errno) (copy-available fd 1 limit before)
    (case kind
      (:write (throw-write-failed 'tail-exit errno))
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
                      (throw-write-failed 'tail-exit failed))))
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
          ((not (%same-file-p spec info))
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
                 (%relocate-fd-above-2
                   (%open (spec-name spec)
                          (if (eql blocking 1) 0 sb-posix:o-nonblock)
                          0))))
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


;;; One turn

(defun %match-blocking (spec fd blocking)
  "Make reads of FD, the file of SPEC, block or not as BLOCKING says."
  (declare (type spec spec)
           (type fixnum fd blocking))
  (unless (= (spec-blocking spec) blocking)
    (let* ((old (%fcntl fd sb-posix:f-getfl 0))
           (new (logior old (if (eql blocking 1) 0 sb-posix:o-nonblock))))
      (cond ((or (minusp old)
                 (and (/= new old) (minusp (%fcntl fd sb-posix:f-setfl new))))
             ;; This happens with a file that may only be appended to.
             (unless (and (mode-type-p (spec-mode spec) +s-ifreg+)
                          (= (errno) sb-posix:eperm))
               (%die "~a: cannot change nonblocking mode: ~a"
                     (quote-name (spec-pretty spec)) (strerror (errno)))))
            (t
             (setf (spec-blocking spec) (if (eql blocking 1) 1 0)))))))

(defun %same-mtime-p (spec info)
  "True if the file of SPEC was last modified when INFO says."
  (declare (type spec spec)
           (type file-status info))
  (and (= (spec-mtime-sec spec) (file-status-mtime-sec info))
       (= (spec-mtime-nsec spec) (file-status-mtime-nsec info))))

(defun %unchangedp (spec info)
  "True if INFO says that nothing was done to the file of SPEC."
  (declare (type spec spec)
           (type file-status info))
  (and (= (spec-mode spec) (file-status-mode info))
       (or (not (mode-type-p (file-status-mode info) +s-ifreg+))
           (= (spec-read-pos spec) (file-status-size info)))
       (%same-mtime-p spec info)))

(defun %note-change (spec info)
  "Record in SPEC the status INFO of its changed file."
  (declare (type spec spec)
           (type file-status info))
  (let ((regular (mode-type-p (spec-mode spec) +s-ifreg+)))
    (setf (spec-mtime-sec spec) (file-status-mtime-sec info)
          (spec-mtime-nsec spec) (file-status-mtime-nsec info)
          (spec-mode spec) (file-status-mode info))
    ;; A file that shrank is taken to have been emptied.
    (when (and regular (< (file-status-size info) (spec-read-pos spec)))
      (diag "~a: file truncated" (quote-name (spec-pretty spec)))
      (setf (spec-read-pos spec)
            (or (seek (spec-fd spec) 0 sb-posix:seek-set) 0)))))

(defun %switch-to (spec)
  "Make SPEC the file printed last, with its header if another one was."
  (declare (type spec spec))
  (unless (eq spec *last*)
    (when *headers*
      (%write-header (spec-pretty spec)))
    (setf *last* spec)))

(defun %look (spec fd several)
  "Check the status of FD, the file of SPEC, before reading it.
Returns NIL if there is nothing to read, else what to read: :ALL or a number
of bytes, and whether the file looked unchanged."
  (declare (type spec spec)
           (type fixnum fd))
  ;; The count may be boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((info (fd-status fd))
        (read-unchanged nil))
    (when (null info)
      (setf (spec-fd spec) -1
            (spec-errnum spec) (errno))
      (diag "~a: ~a" (quote-name (spec-pretty spec)) (strerror (errno)))
      (%close fd)
      (return-from %look nil))
    (when (%unchangedp spec info)
      (when (and (<= (tail-config-max-unchanged *config*)
                     (shiftf (spec-unchanged spec) (1+ (spec-unchanged spec))))
                 (eq (tail-config-follow *config*) :name))
        (%recheck spec (spec-blocking spec))
        (setf (spec-unchanged spec) 0))
      (if (or (/= fd (spec-fd spec))
              (mode-type-p (file-status-mode info) +s-ifreg+)
              several)
          (return-from %look nil)
          (setf read-unchanged t)))
    (let ((regular (mode-type-p (spec-mode spec) +s-ifreg+)))
      (unless read-unchanged
        (setf (spec-unchanged spec) 0))
      (%note-change spec info)
      (%switch-to spec)
      ;; A remote file may hold more than its status says.
      (values (if (and regular (spec-remote spec))
                  (max 0 (- (file-status-size info) (spec-read-pos spec)))
                  :all)
              read-unchanged))))

(defun %poll-spec (spec blocking several)
  "Look once at the file of SPEC and print what was added to it.
BLOCKING is 0 or 1 as reads may block or not.  Returns true if it printed."
  (declare (type spec spec)
           (type fixnum blocking))
  (when (spec-ignore spec)
    (return-from %poll-spec nil))
  (let ((fd (spec-fd spec))
        (read-unchanged nil)
        (count 0))
    (declare (type fixnum fd count))
    (when (minusp fd)
      (%recheck spec blocking)
      (return-from %poll-spec nil))
    (%match-blocking spec fd blocking)
    (if (eql (spec-blocking spec) 0)
        (multiple-value-bind (wanted unchanged) (%look spec fd several)
          (unless wanted
            (return-from %poll-spec nil))
          (setf read-unchanged unchanged
                count (%copy-added spec fd (if (eq wanted :all)
                                               +largest-count+
                                               wanted))))
        (setf count (%read-one-buffer spec fd)))
    (when (plusp count)
      (when (mode-type-p (spec-mode spec) +s-ifreg+)
        (%advance spec count))
      (when read-unchanged
        (setf (spec-unchanged spec) 0))
      t)))


;;; One file which is said to have changed

(defun %check-spec (spec)
  "Print what was added to the file of SPEC, after its header if any."
  (declare (type spec spec))
  (let* ((fd (spec-fd spec))
         (info (and (>= fd 0) (fd-status fd)))
         (regular (mode-type-p (spec-mode spec) +s-ifreg+)))
    (cond ((minusp fd))
          ((null info)
           (setf (spec-errnum spec) (errno))
           (%close-spec-fd fd spec)
           (setf (spec-fd spec) -1))
          ((not (and regular
                     (= (spec-read-pos spec) (file-status-size info))
                     (%same-mtime-p spec info)))
           (%note-change spec info)
           (%print-under-header spec fd regular)))))

(defun %print-under-header (spec fd regular)
  "Print what FD, the file of SPEC, has to give.  REGULAR says what it is."
  (declare (type spec spec)
           (type fixnum fd))
  ;; The header comes only if there is something to print.
  (flet ((header () (%switch-to spec)))
    (declare (dynamic-extent #'header))
    (let ((count (%copy-added spec fd +largest-count+ #'header)))
      (declare (type index count))
      (when (and regular (plusp count))
        (%advance spec count)))))


;;; The loop

(defun %any-live-files (specs)
  "True while some file of SPECS may still give data."
  (declare (type list specs))
  (let ((retry (tail-config-retry *config*)))
    (or (and retry (eq (tail-config-follow *config*) :name))
        (some (lambda (spec)
                (or (>= (spec-fd spec) 0)
                    (and retry (not (spec-ignore spec)))))
              specs))))

(defun %blockingp (specs)
  "True if there is one file and reading it may simply wait for data."
  (declare (type list specs))
  (let ((spec (first specs)))
    (and (null *pids*)
         (eq (tail-config-follow *config*) :descriptor)
         (null (rest specs))
         (>= (spec-fd spec) 0)
         (not (mode-type-p (spec-mode spec) +s-ifreg+)))))

(defun %wait-a-turn ()
  "Sleep until the next turn.  Returns false when the watched processes are
gone and there is no more to do."
  (cond ((tail-config-pids *config*)
         (cond ((null *pids*) nil)
               ;; One more turn without sleeping, in case they wrote last.
               ((%some-writers-exist)
                (%pause-between-turns)
                t)
               (t t)))
        (t
         (%pause-between-turns)
         t)))

(defun %tail-forever (specs)
  "Print what is added to the files of SPECS until there is no more to do."
  (declare (type list specs))
  (loop with several = (and (rest specs) t)
        with debugged = nil
        initially (setf *last* (car (last specs)))
        for blocking = (if (%blockingp specs) 1 0)
        for any = nil
        do (when (and (tail-config-debug *config*) (not debugged))
             (setf debugged t)
             (diag "using ~a mode" (if (eql blocking 1) "blocking" "polling")))
           (dolist (spec specs)
             (when (%poll-spec spec blocking several)
               (setf any t)))
           (unless (%any-live-files specs)
             (%die "no files remaining"))
           (%check-output-alive)
           (unless (or any (%wait-a-turn))
             (return))))

;;; follow.cl ends here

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

;;; Execution driver for du: post-order directory traversal, hard-link
;;; deduplication, cycle detection, threshold filtering, quoting, and --total.

;;; Code:

(in-package :du.api)

(declaim (optimize (speed 3) (safety 1)))

(defun %entry-size (config st)
  (declare (type du-config config)
           (type stat-info st))
  ;; The size is a signed word, boxed on return.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (du-config-apparent-size config)
      (if (stat-info-usable-size-p st) (max 0 (stat-info-size st)) 0)
      (the s64 (* (max 0 (stat-info-blocks st)) 512))))

(defun %entry-time (config st)
  (declare (type du-config config)
           (type stat-info st))
  ;; Boxed words, sb-posix directory handles and formatted strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ecase (du-config-time-type config)
    (:mtime (values (stat-info-mtime-sec st) (stat-info-mtime-nsec st)))
    (:atime (values (stat-info-atime-sec st) (stat-info-atime-nsec st)))
    (:ctime (values (stat-info-ctime-sec st) (stat-info-ctime-nsec st)))))

(defun %du-line (config dui path quote-style)
  "Return the bytes du prints for PATH with the totals DUI."
  (declare (type du-config config)
           (type duinfo dui)
           (type string path))
  ;; Boxed words and formatted strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((size (human-readable (if (du-config-inodes config)
                                  (duinfo-inodes dui)
                                  (duinfo-size dui))
                              (du-config-human-opts config)
                              (du-config-block-size config)))
        (time (when (du-config-show-time config)
                (format-time (du-config-time-format config)
                             (duinfo-tmax-sec dui)
                             (duinfo-tmax-nsec dui)))))
    (concatenate
     '(simple-array (unsigned-byte 8) (*))
     (system-octets (if time
                    (format nil "~a~c~a~c" size #\Tab time #\Tab)
                    (format nil "~a~c" size #\Tab)))
     (if quote-style
         (string-bytes (quote-string (system-octets path) quote-style 0 nil
                                     :escape-space nil))
         (system-octets path)))))

(defun %print-du-line (config dui path quote-style &optional (out-fd 1))
  "Write the line for PATH, ended by a newline or NUL, to OUT-FD."
  (declare (type du-config config)
           (type duinfo dui)
           (type string path))
  ;; Boxed words and formatted strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((end (if (du-config-null-terminate config) 0 10))
         (octets (concatenate
                  '(simple-array (unsigned-byte 8) (*))
                  (%du-line config dui path quote-style)
                  (make-array 1 :element-type '(unsigned-byte 8)
                                :initial-contents (list end))))
         (err (write-octets out-fd octets (and (= out-fd 1) *out-stream*))))
    (when err
      (diag-errno err "write error")
      (maybe-exit 1))))

(defun %maybe-print (config dui path level is-dir-p quote-style out-fd)
  "Print the line for PATH if its LEVEL and size ask for one."
  (declare (type du-config config)
           (type duinfo dui)
           (type fixnum level))
  ;; Sizes can exceed a word: generic comparisons are intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((max-depth (du-config-max-depth config)))
    (when (or (zerop level)
              (and (or is-dir-p (du-config-all config))
                   (or (null max-depth) (<= level max-depth))))
      (let ((value (if (du-config-inodes config)
                       (duinfo-inodes dui)
                       (duinfo-size dui)))
            (threshold (du-config-threshold config)))
        (when (if (< threshold 0)
                  (<= value (- threshold))
                  (>= value threshold))
          (%print-du-line config dui path quote-style out-fd))))))

(defun %join-child (parent child)
  (with-cstrings (parent child)
    (if (and (plusp (length parent))
             (char= (char parent (1- (length parent))) #\/))
        (concatenate 'string parent child)
        (concatenate 'string parent "/" child))))

(defun %directory-names (dir)
  "Return the names in the open directory DIR, but for . and .."
  ;; sb-posix directory entries are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for entry = (sb-posix:readdir dir)
        until (or (null entry) (sb-alien:null-alien entry))
        for name = (sb-posix:dirent-name entry)
        unless (or (string= name ".") (string= name ".."))
          collect name))

(defun %read-dir-entries (path)
  "Return (VALUES ENTRY-NAMES NIL) or (VALUES NIL ERRNO) for directory PATH."
  ;; sb-posix directory handles are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((dir (handler-case (sb-posix:opendir path)
               (sb-posix:syscall-error (e)
                 (return-from %read-dir-entries
                   (values nil (sb-posix:syscall-errno e)))))))
    (unwind-protect (values (%directory-names dir) nil)
      (ignore-errors (sb-posix:closedir dir)))))

(defun %emit-cycle-warning (path)
  (let ((err *error-output*))
    (format err "~a: WARNING: Circular directory structure.~%~
                 This almost certainly means that you have a corrupted ~
                 file system.~%~
                 NOTIFY YOUR SYSTEM MANAGER.~%~
                 The following directory is part of the cycle:~%  ~a~%"
            *program-name* (quoteaf-arg path))
    (finish-output err)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (walk-state (:copier nil))
    (config nil :type (or null du-config))
    (hash-all nil :type boolean)
    (seen-inodes (make-hash-table :test #'equal))
    (ancestors (make-hash-table :test #'equal))
    (root-dev 0 :type u64)
    (tot-dui (make-duinfo))
    (quote-style nil)
    (out-fd 1 :type integer)
    (ok t :type boolean)))

(defun %stat-or-report (state path deref-p)
  "Return the status of PATH, or diagnose and return NIL."
  (declare (type walk-state state))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (st err kind) (stat-entry path deref-p)
    (case kind
      (:dangling (diag "cannot access ~a" (quoteaf-arg path)))
      (:error (diag-errno err "cannot access ~a" (quoteaf-arg path))))
    (if (member kind '(:dangling :error))
        (setf (walk-state-ok state) nil)
        st)))

(defun %other-filesystem-p (state st level)
  "Return true if -x leaves out the file of status ST at depth LEVEL."
  (declare (type walk-state state)
           (type stat-info st)
           (type fixnum level))
  ;; Device numbers are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (zerop level)
    (setf (walk-state-root-dev state) (stat-info-dev st)))
  (and (du-config-one-file-system (walk-state-config state))
       (plusp level)
       (/= (stat-info-dev st) (walk-state-root-dev state))))

(defun %counted-before-p (state key st)
  "Note the file KEY of status ST; return true if it was counted already."
  (declare (type walk-state state)
           (type stat-info st))
  ;; Link counts are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (not (du-config-count-links (walk-state-config state)))
             (or (walk-state-hash-all state)
                 (and (not (stat-info-is-dir-p st))
                      (> (stat-info-nlink st) 1))))
    (or (gethash key (walk-state-seen-inodes state))
        (progn (setf (gethash key (walk-state-seen-inodes state)) t)
               nil))))

(defun %cycle-p (state key st path)
  "Return true if the directory PATH is one of its own ancestors."
  (declare (type walk-state state)
           (type stat-info st))
  (when (and (stat-info-is-dir-p st)
             (gethash key (walk-state-ancestors state)))
    (when (eq (du-config-symlink-mode (walk-state-config state)) :logical)
      (%emit-cycle-warning path)
      (setf (walk-state-ok state) nil))
    t))

(defun %add-child (config result entries subdirs)
  "Add the RESULT of walking a child to the sums ENTRIES and SUBDIRS."
  (declare (type du-config config)
           (type duinfo entries)
           (type duinfo subdirs))
  (destructuring-bind (self sum sub dir-p) result
    (cond ((not dir-p) (duinfo-add entries self))
          (t (unless (du-config-separate-dirs config)
               (duinfo-add entries self))
             (duinfo-add subdirs sum)
             (duinfo-add subdirs sub)))))

(defun %walk-children (state path level entries subdirs)
  "Walk what is in the directory PATH, adding to ENTRIES and SUBDIRS."
  (declare (type walk-state state)
           (type fixnum level)
           (type duinfo entries)
           (type duinfo subdirs))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (children err) (%read-dir-entries path)
    (when err
      (diag-errno err "cannot read directory ~a" (quoteaf-arg path))
      (setf (walk-state-ok state) nil))
    (loop for child in children
          for result = (%walk-entry state (%join-child path child) (1+ level))
          when result
            do (%add-child (walk-state-config state) result
                           entries subdirs))))

(defun %account (state path level dir-p self entries subdirs)
  "Add SELF to the grand total and print the line of PATH if wanted."
  (declare (type walk-state state)
           (type fixnum level)
           (type duinfo self)
           (type duinfo entries)
           (type duinfo subdirs))
  (let ((config (walk-state-config state))
        (printed (make-duinfo)))
    (duinfo-add printed self)
    (duinfo-add printed entries)
    (unless (du-config-separate-dirs config)
      (duinfo-add printed subdirs))
    (duinfo-add (walk-state-tot-dui state) self)
    (%maybe-print config printed path level dir-p
                  (walk-state-quote-style state)
                  (walk-state-out-fd state))))

(defun %sum-entry (state path level st key)
  "Walk and print PATH, of status ST and inode KEY; return its sums."
  (declare (type walk-state state)
           (type fixnum level)
           (type stat-info st))
  ;; Sizes and times are boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((config (walk-state-config state))
        (dir-p (stat-info-is-dir-p st))
        (entries (make-duinfo))
        (subdirs (make-duinfo)))
    (multiple-value-bind (sec nsec) (%entry-time config st)
      (let ((self (duinfo-set (make-duinfo) (%entry-size config st)
                              sec nsec)))
        (when dir-p
          (setf (gethash key (walk-state-ancestors state)) t)
          (unwind-protect
               (%walk-children state path level entries subdirs)
            (remhash key (walk-state-ancestors state))))
        (%account state path level dir-p self entries subdirs)
        (list self entries subdirs dir-p)))))

(defun %walk-entry (state path level)
  "Recursively walk PATH at depth LEVEL.

Returns a list of the sums for PATH itself, its files, its subdirectories and
whether it is a directory, or NIL if it is excluded, counted before or cannot
be read."
  (declare (type walk-state state)
           (type fixnum level))
  ;; Inode keys live in hash tables: boxed values are intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((config (walk-state-config state))
         (mode (du-config-symlink-mode config))
         (deref-p (or (eq mode :logical)
                      (and (eq mode :comfollow) (zerop level)))))
    (unless (excluded-file-name-p (du-config-excludes config) path)
      (let ((st (%stat-or-report state path deref-p)))
        (when (and st (not (%other-filesystem-p state st level)))
          (let ((key (cons (stat-info-dev st) (stat-info-ino st))))
            (unless (or (%counted-before-p state key st)
                        (%cycle-p state key st path))
              (%sum-entry state path level st key))))))))

(defun %name-string (buffer)
  "Return the name held by the bytes in BUFFER."
  (declare (type (vector (unsigned-byte 8)) buffer))
  ;; BUFFER is adjustable, so it is copied before decoding.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((octets (coerce buffer '(simple-array (unsigned-byte 8) (*)))))
    (system-string octets (length octets))))

(defun %split-nul (stream)
  "Return the NUL-terminated strings read from the byte stream STREAM."
  (loop with items = nil
        with buffer = (make-array 256 :element-type '(unsigned-byte 8)
                                      :adjustable t :fill-pointer 0)
        for byte = (read-byte stream nil nil)
        do (cond
             ((null byte)
              (when (plusp (length buffer))
                (push (%name-string buffer) items))
              (return (nreverse items)))
             ((zerop byte)
              (push (%name-string buffer) items)
              (setf (fill-pointer buffer) 0))
             (t (vector-push-extend byte buffer)))))

(defun %read-files0 (files-from)
  "Read NUL-terminated strings from FILES-FROM (or stdin if \"-\")."
  ;; The file descriptor is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (string= (cstr files-from) "-")
      (%split-nul (sb-sys:make-fd-stream
                   0 :input t :element-type '(unsigned-byte 8)))
      (handler-case
          (with-open-file (in files-from :direction :input
                                         :element-type '(unsigned-byte 8))
            (%split-nul in))
        (error ()
          (diag-errno sb-posix:enoent "cannot open ~a for reading"
                      (quoteaf-arg files-from))
          (maybe-exit 1)))))

(defun %walk-argument (state files-from name index)
  "Walk the argument NAME, the INDEXth one, unless it cannot be a file name.

FILES-FROM is what --files0-from named, or NIL."
  (declare (type walk-state state)
           (type cstring name)
           (type fixnum index))
  (cond
    ((and files-from (string= (cstr files-from) "-") (string= name "-"))
     (diag "when reading file names from standard input, no file name of ~a ~
            allowed"
           (quoteaf-arg name))
     (setf (walk-state-ok state) nil))
    ((zerop (length name))
     (if files-from
         (diag "~a:~d: invalid zero-length file name"
               (quotef-arg files-from) index)
         (diag "invalid zero-length file name"))
     (setf (walk-state-ok state) nil))
    (t (%walk-entry state name 0))))

(defun %terminal-quoting-style (config out-fd)
  "Return how to quote names, if they go to a terminal on OUT-FD."
  (and (not *out-stream*)
       (not (du-config-null-terminate config))
       (= (%isatty out-fd) 1)
       (let ((style (%default-quoting-style)))
         (if (eq style :literal) nil style))))

(defun run (config &key (out-fd 1))
  "Execute du according to CONFIG; returns exit status."
  ;; Boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((files-from (du-config-files0-from config))
         (inputs (if files-from
                     (%read-files0 files-from)
                     (du-config-files config)))
         (state (make-walk-state
                 :config config
                 :hash-all (or (not (null files-from))
                               (> (length inputs) 1)
                               (eq (du-config-symlink-mode config) :logical))
                 :quote-style (%terminal-quoting-style config out-fd)
                 :out-fd out-fd)))
    (loop for input in inputs
          for index of-type fixnum from 1
          do (%walk-argument state files-from (cstr input) index))
    (when (du-config-total config)
      (%print-du-line config (walk-state-tot-dui state) "total" nil out-fd))
    (if (walk-state-ok state) 0 1)))

;;; driver.cl ends here

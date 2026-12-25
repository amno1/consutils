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
      (* (max 0 (stat-info-blocks st)) 512)))

(defun %entry-time (config st)
  (declare (type du-config config)
           (type stat-info st))
  ;; Boxed words, sb-posix directory handles and formatted strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ecase (du-config-time-type config)
    (:mtime (values (stat-info-mtime-sec st) (stat-info-mtime-nsec st)))
    (:atime (values (stat-info-atime-sec st) (stat-info-atime-nsec st)))
    (:ctime (values (stat-info-ctime-sec st) (stat-info-ctime-nsec st)))))

(defun %join-child (parent child)
  (with-cstrings (parent child)
    (if (and (plusp (length parent))
             (char= (char parent (1- (length parent))) #\/))
        (concatenate 'string parent child)
        (concatenate 'string parent "/" child))))

;;; Output

(defconstant +out-limit+ 32768)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (frame (:copier nil))        ; a directory being walked
    (link nil :type (or null dirlink))
    (names nil :type list)                ; those still to be walked
    (level 0 :type fixnum)
    (path-length 0 :type fixnum)
    (self (make-duinfo) :type duinfo)
    (inside (make-duinfo) :type duinfo)
    (below (make-duinfo) :type duinfo)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (walk-state (:copier nil))
    (config nil :type (or null du-config))
    (hash-all nil :type boolean)
    (excludes nil :type list)             ; the patterns, as bytes
    (seen-inodes (make-hash-table))       ; device -> inodes counted
    (ancestors (make-hash-table))         ; device -> inodes being walked
    (chain nil :type list)                ; (device . inode), innermost first
    (mount-points nil)                    ; made when a cycle is met
    (root-dev 0 :type u64)
    (tot-dui (make-duinfo))
    (scratch (make-duinfo))               ; the sums of a file being printed
    (root-entries (make-duinfo))          ; scratch for depth-0 entry sums
    (root-subdirs (make-duinfo))          ; scratch for depth-0 subdir sums
    (stat-buf (make-stat-info))           ; reused across stat-entry calls
    (exclude-buf nil :type (or null (simple-array (unsigned-byte 8) (*))))
    (decimal-cache (list nil) :type list)
    (quote-style nil)
    (frames nil :type list)               ; innermost first
    (path "" :type string)                ; that of the innermost frame
    (line-buffered nil :type boolean)
    (out-fd 1 :type (signed-byte 32))
    (ok t :type boolean)))

(declaim (inline %child-path))
(defun %child-path (state name path)
  "Return PATH if already joined, else join (WALK-STATE-PATH STATE) and NAME."
  (or path (%join-child (walk-state-path state) name)))

(defun %flush (state)
  "Write what is buffered for the output of STATE."
  (declare (type walk-state state))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((err (flush-output-buffer (walk-state-out-fd state))))
    (when err
      (diag-errno err "write error")
      (maybe-exit 1))))

(defun %fail (state errno control &rest args)
  "Report a problem, after what was printed before it, and remember it."
  (declare (type walk-state state)
           (type (or null (signed-byte 32)) errno)
           (type string control))
  ;; The arguments are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%flush state)
  (apply #'diag-errno errno control args)
  (setf (walk-state-ok state) nil))

(defun %emit-line (state dui path style)
  "Print the line for PATH with the totals DUI, quoted as STYLE says."
  (declare (type walk-state state)
           (type duinfo dui)
           (type string path))
  ;; Sizes and times are boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((config (walk-state-config state)))
    (out-name (human-readable (if (du-config-inodes config)
                                   (duinfo-inodes dui)
                                   (duinfo-size dui))
                               (du-config-human-opts config)
                               (du-config-block-size config)
                               (walk-state-decimal-cache state)))
    (out-byte 9)
    (when (du-config-show-time config)
      (out-name (%format-local-time (du-config-time-format config)
                                     (duinfo-tmax-sec dui)
                                     (duinfo-tmax-nsec dui)))
      (out-byte 9))
    (out-name path style)
    (out-byte (if (du-config-null-terminate config) 0 10))
    (when (or (walk-state-line-buffered state)
              (>= (length *out*) +out-limit+))
      (%flush state))))

(defun %should-print-p (state dui level is-dir-p)
  "Return true if DUI at LEVEL (IS-DIR-P true for directories) should print."
  (declare (type walk-state state)
           (type duinfo dui)
           (type fixnum level))
  ;; Sizes can exceed a word: generic comparisons are intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((config (walk-state-config state))
         (max-depth (du-config-max-depth config)))
    (when (or (zerop level)
              (and (or is-dir-p (du-config-all config))
                   (or (null max-depth) (<= level max-depth))))
      (let ((value (if (du-config-inodes config)
                       (duinfo-inodes dui)
                       (duinfo-size dui)))
            (threshold (du-config-threshold config)))
        (if (< threshold 0)
            (<= value (- threshold))
            (>= value threshold))))))

(defun %maybe-print (state dui path level is-dir-p)
  "Print the line for PATH if its LEVEL and size ask for one."
  (declare (type walk-state state)
           (type duinfo dui)
           (type string path)
           (type fixnum level))
  (when (%should-print-p state dui level is-dir-p)
    (%emit-line state dui path (walk-state-quote-style state))))


;;; Inodes and cycles

(defun %inode-set (sets dev)
  "Return the table of SETS for the device DEV, making it if there is none."
  (declare (type hash-table sets)
           (type u64 dev))
  ;; Device numbers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (gethash dev sets)
      (setf (gethash dev sets) (make-hash-table))))

(defun %counted-before-p (state st)
  "Note the file of status ST; return true if it was counted already."
  (declare (type walk-state state)
           (type stat-info st))
  ;; Link counts and inodes are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (not (du-config-count-links (walk-state-config state)))
             (or (walk-state-hash-all state)
                 (and (not (stat-info-is-dir-p st))
                      (> (stat-info-nlink st) 1))))
    (let ((set (%inode-set (walk-state-seen-inodes state)
                           (stat-info-dev st)))
          (ino (stat-info-ino st)))
      (or (gethash ino set)
          (progn (setf (gethash ino set) t)
                 nil)))))

(defun %mount-points ()
  "Return a table of the (device . inode) of every mount point."
  ;; Statuses are raw structures.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((table (make-hash-table :test #'equal)))
    (with-open-file (in "/proc/self/mounts" :if-does-not-exist nil
                                            :external-format :latin-1)
      (when in
        (loop for line = (read-line in nil)
              while line
              do (multiple-value-bind (device directory)
                     (parse-mount-line line)
                   (declare (ignore device))
                   (when directory
                     (let ((st (stat-entry (cstr directory) t)))
                       (when st
                         (setf (gethash (cons (stat-info-dev st)
                                              (stat-info-ino st))
                                        table)
                               t))))))))
    table))

(defun %mount-in-cycle-p (state key)
  "Return true if a mount point lies on the way from KEY back to itself."
  (declare (type walk-state state)
           (type cons key))
  (let ((table (or (walk-state-mount-points state)
                   (setf (walk-state-mount-points state) (%mount-points)))))
    (or (gethash key table)
        (loop for other in (walk-state-chain state)
              until (equal other key)
              thereis (gethash other table)))))

(defun %emit-cycle-warning (state path)
  (%fail state nil "WARNING: Circular directory structure.~%~
                    This almost certainly means that you have a corrupted ~
                    file system.~%~
                    NOTIFY YOUR SYSTEM MANAGER.~%~
                    The following directory is part of the cycle:~%  ~a~%"
         (quoteaf-arg path)))

(defun %cyclep (state st name path level)
  "Return true if the directory NAME/PATH is one of its own ancestors, warning
where following no links should have made that impossible."
  (declare (type walk-state state)
           (type stat-info st)
           (type string name)
           (type (or null string) path)
           (type fixnum level))
  ;; Inode keys are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((set (gethash (stat-info-dev st) (walk-state-ancestors state))))
    (when (and set (gethash (stat-info-ino st) set))
      (let ((mode (du-config-symlink-mode (walk-state-config state))))
        (when (and (or (eq mode :physical)
                       (and (eq mode :comfollow) (plusp level)))
                   (not (%mount-in-cycle-p
                         state (cons (stat-info-dev st) (stat-info-ino st)))))
          (%emit-cycle-warning state (%child-path state name path))))
      t)))


;;; Walking

(defun %current-link (state)
  "Return the directory being walked, or NIL outside of any."
  (declare (type walk-state state))
  (let ((frame (first (walk-state-frames state))))
    (and frame (frame-link frame))))

(defun %current-fd (state)
  "Return the descriptor that names are looked up in."
  (declare (type walk-state state))
  ;; The descriptor is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((link (%current-link state)))
    (if link (dirlink-fd link) +at-fdcwd+)))

(defun %follows-links-p (state level)
  "Return true if a symbolic link at depth LEVEL stands for what it names."
  (declare (type walk-state state)
           (type fixnum level))
  (let ((mode (du-config-symlink-mode (walk-state-config state))))
    (or (eq mode :logical)
        (and (eq mode :comfollow) (zerop level)))))

(defun %stat-or-report (state name path deref-p)
  "Return the status of NAME in the directory being walked, or diagnose it as
NAME/PATH and return NIL."
  (declare (type walk-state state)
           (type string name)
           (type (or null string) path))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (st err kind)
      (stat-entry name deref-p (%current-fd state) (walk-state-stat-buf state))
    (case kind
      ;; GNU gives no reason for a link that leads nowhere.
      (:dangling (%fail state nil "cannot access ~a"
                        (quoteaf-arg (%child-path state name path))))
      (:error (%fail state err "cannot access ~a"
                     (quoteaf-arg (%child-path state name path)))))
    st))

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

(defun %own-sums (state st dui)
  "Set DUI to what the file of status ST adds by itself, and add it to the
grand total."
  (declare (type walk-state state)
           (type stat-info st)
           (type duinfo dui))
  ;; Sizes and times are boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((config (walk-state-config state)))
    (multiple-value-bind (sec nsec) (%entry-time config st)
      (duinfo-set dui (%entry-size config st) sec nsec))
    (duinfo-add (walk-state-tot-dui state) dui)
    dui))

(defun %finish-directory (state frame path entries subdirs)
  "Print the directory of FRAME, of path PATH, and add its sums to those of
its parent, ENTRIES and SUBDIRS."
  (declare (type walk-state state)
           (type frame frame)
           (type string path)
           (type duinfo entries)
           (type duinfo subdirs))
  (let ((separate (du-config-separate-dirs (walk-state-config state)))
        (self (frame-self frame))
        (inside (frame-inside frame))
        (printed (duinfo-reset (walk-state-scratch state))))
    (duinfo-add (duinfo-add printed self) inside)
    (unless separate
      (duinfo-add printed (frame-below frame))
      (duinfo-add entries self))
    (duinfo-add (duinfo-add subdirs inside) (frame-below frame))
    (%maybe-print state printed path (frame-level frame) t)))

(defun %open-link (state st name path level)
  "Open the directory NAME of status ST and depth LEVEL; return it, or
diagnose it as PATH and return NIL."
  (declare (type walk-state state)
           (type stat-info st)
           (type string name path)
           (type fixnum level))
  ;; Descriptors, inodes and the errno are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((follow-p (%follows-links-p state level))
         (fd (%open-directory (%current-fd state) name follow-p)))
    (if (< fd 0)
        (progn (%fail state (errno) "cannot read directory ~a"
                      (quoteaf-arg path))
               nil)
        (let ((link (make-dirlink :fd fd :name name :follow-p follow-p
                                  :parent (%current-link state)
                                  :dev (stat-info-dev st)
                                  :ino (stat-info-ino st))))
          (%close-far-ancestor link)
          link))))

(defun %note-walking (state link walking-p)
  "Record in STATE that the directory LINK is or is no longer being walked."
  (declare (type walk-state state)
           (type dirlink link))
  ;; Inode keys are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((set (%inode-set (walk-state-ancestors state) (dirlink-dev link))))
    (cond (walking-p
           (setf (gethash (dirlink-ino link) set) t)
           (push (cons (dirlink-dev link) (dirlink-ino link))
                 (walk-state-chain state)))
          (t (remhash (dirlink-ino link) set)
             (pop (walk-state-chain state))))))

(defun %start-directory (state st name path level entries subdirs)
  "Begin on the directory NAME, of path PATH and status ST.  Its entries are
walked later; if it cannot be read it is finished at once."
  (declare (type walk-state state)
           (type stat-info st)
           (type string name path)
           (type fixnum level)
           (type duinfo entries)
           (type duinfo subdirs))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((self (%own-sums state st (make-duinfo)))
         (link (%open-link state st name path level))
         (frame (make-frame :link link :level level :self self
                            :path-length (length path))))
    (if (null link)
        (%finish-directory state frame path entries subdirs)
        (multiple-value-bind (names err) (%directory-entries link)
          (when err
            (%fail state err "cannot read directory ~a" (quoteaf-arg path)))
          (setf (frame-names frame) names
                (walk-state-path state) path)
          (push frame (walk-state-frames state))
          (%note-walking state link t)))))

(defun %end-directory (state)
  "Go back from the directory being walked and finish it."
  (declare (type walk-state state))
  ;; Paths are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((frame (pop (walk-state-frames state)))
         (link (frame-link frame))
         (path (walk-state-path state))
         (parent (first (walk-state-frames state))))
    (%note-walking state link nil)
    (unless (and (>= (dirlink-fd link) 0)
                 (%reopen-parent link))
      (%fail state nil "cannot return from directory ~a" (quoteaf-arg path)))
    (%close-directory link)
    (if parent
        (progn
          (setf (walk-state-path state)
                (subseq path 0 (frame-path-length parent)))
          (%finish-directory state frame path (frame-inside parent)
                             (frame-below parent)))
        (%finish-directory state frame path
                           (duinfo-reset (walk-state-root-entries state))
                           (duinfo-reset (walk-state-root-subdirs state))))))

(defun %visit (state name path level entries subdirs)
  "Count NAME, of optional path PATH and at depth LEVEL, adding to the sums of
its parent, ENTRIES and SUBDIRS."
  (declare (type walk-state state)
           (type string name)
           (type (or null string) path)
           (type fixnum level)
           (type duinfo entries)
           (type duinfo subdirs))
  (let ((excludes (walk-state-excludes state)))
    (when excludes
      (setf path (%child-path state name path))
      (multiple-value-bind (excluded-p new-buf)
          (%excludedp excludes path (walk-state-exclude-buf state))
        (setf (walk-state-exclude-buf state) new-buf)
        (when excluded-p
          (return-from %visit nil)))))
  (let ((st (%stat-or-report state name path
                             (%follows-links-p state level))))
    (when (and st
               (not (%other-filesystem-p state st level))
               (not (%cyclep state st name path level))
               (not (%counted-before-p state st)))
      (if (stat-info-is-dir-p st)
          (%start-directory state st name (%child-path state name path)
                            level entries subdirs)
          (let ((self (%own-sums state st (walk-state-scratch state))))
            (duinfo-add entries self)
            (when (%should-print-p state self level nil)
              (%emit-line state self (%child-path state name path)
                          (walk-state-quote-style state))))))))

(defun %walk-next (state)
  "Take one step in the innermost directory being walked."
  (declare (type walk-state state))
  (let* ((frame (first (walk-state-frames state)))
         (link (frame-link frame)))
    ;; The walk of a directory below may have left no way back here.
    (if (and (frame-names frame) (>= (dirlink-fd link) 0))
        (let ((name (pop (frame-names frame))))
          (%visit state name nil
                  (1+ (frame-level frame))
                  (frame-inside frame) (frame-below frame)))
        (%end-directory state))))

(defun %walk-tree (state name)
  "Walk and print the argument NAME and everything below it."
  (declare (type walk-state state)
           (type string name))
  (unwind-protect
       (progn
         (%visit state name name 0
                 (duinfo-reset (walk-state-root-entries state))
                 (duinfo-reset (walk-state-root-subdirs state)))
         (loop while (walk-state-frames state)
               do (%walk-next state)))
    (dolist (frame (walk-state-frames state))
      (%close-directory (frame-link frame)))))


;;; Arguments and --files0-from

(defun %walk-argument (state files-from name index)
  "Walk the argument NAME, the INDEXth one, unless it cannot be a file name.

FILES-FROM is what --files0-from named, or NIL."
  (declare (type walk-state state)
           (type string name)
           (type fixnum index))
  ;; Names are strings of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((and files-from (string= files-from "-") (string= name "-"))
     (%fail state nil "when reading file names from standard input, no file ~
                       name of ~a allowed"
            (quoteaf-arg name)))
    ((zerop (length name))
     (if files-from
         (%fail state nil "~a:~d: invalid zero-length file name"
                (quotef-arg files-from) index)
         (%fail state nil "invalid zero-length file name")))
    (t (%walk-tree state name))))

(defun %open-files0 (name)
  "Return the descriptor to read the names in the file NAME from, or exit."
  (declare (type string name))
  ;; The descriptor and the errno are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (string= name "-")
      0
      (handler-case (sb-posix:open name sb-posix:o-rdonly)
        (sb-posix:syscall-error (e)
          (diag-errno (sb-posix:syscall-errno e)
                      "cannot open ~a for reading" (quoteaf-arg name))
          (maybe-exit 1)))))

(defun %flush-pending (state name pending index)
  "Walk the NUL-terminated bytes buffered in PENDING and return updated INDEX."
  (declare (type walk-state state)
           (type string name)
           (type (and (vector (unsigned-byte 8)) (not simple-array)) pending)
           (type fixnum index))
  ;; Underlying storage of adjustable vector.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((len (length pending))
        (octets (the (simple-array (unsigned-byte 8) (*))
                     (sb-kernel:%array-data pending))))
    (setf (fill-pointer pending) 0)
    (%walk-argument state name (system-string octets len) (incf index))
    index))

(defun %walk-chunk (state name chunk end pending index)
  "Walk the names that end within the first END bytes of CHUNK.  PENDING holds
the start of the first one.  Returns INDEX plus the number of names."
  (declare (type walk-state state)
           (type string name)
           (type (simple-array (unsigned-byte 8) (*)) chunk)
           (type fixnum end index)
           (type (and (vector (unsigned-byte 8)) (not simple-array)) pending))
  ;; The buffers are of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop for i fixnum from 0 below end
        for byte = (aref chunk i)
        do (if (zerop byte)
               (setf index (%flush-pending state name pending index))
               (vector-push-extend byte pending)))
  index)

(defun %walk-names-from (state name fd)
  "Walk the NUL-terminated names read from FD, the file NAME, as they come."
  (declare (type walk-state state)
           (type string name)
           (type (signed-byte 32) fd))
  ;; The buffer is read into through a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((chunk (make-array 65536 :element-type '(unsigned-byte 8)))
        (pending (make-array 256 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0))
        (index 0))
    (loop
      (let ((n (sb-sys:with-pinned-objects (chunk)
                 (%read fd (sb-sys:vector-sap chunk) (length chunk)))))
        (cond ((plusp n)
               (setf index
                     (%walk-chunk state name chunk n pending index)))
              ((zerop n) (return))
              ((/= (errno) sb-posix:eintr)
               (%fail state (errno) "~a: read error" (quotef-arg name))
               (return-from %walk-names-from)))))
    ;; The last name does not need a terminating NUL.
    (when (plusp (length pending))
      (%flush-pending state name pending index))))

(defun %walk-files0 (state name)
  "Walk the names that the file NAME, or standard input if \"-\", lists."
  (declare (type walk-state state)
           (type string name))
  ;; The descriptor is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fd (%open-files0 name)))
    (when fd
      (unwind-protect (%walk-names-from state name fd)
        (unless (string= name "-")
          (sb-posix:close fd))))))

(defun %terminal-quoting-style (config out-fd)
  "Return how to quote names, if they go to a terminal on OUT-FD."
  (and (not *out-stream*)
       (not (du-config-null-terminate config))
       (listing-quoting-style nil out-fd)))

(defun %new-state (config out-fd)
  "Return the state with which to walk as CONFIG says, printing to OUT-FD."
  (declare (type du-config config)
           (type (signed-byte 32) out-fd))
  ;; The descriptor and lists are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (make-walk-state
   :config config
   :hash-all (or (not (null (du-config-files0-from config)))
                 (not (null (rest (du-config-files config))))
                 (eq (du-config-symlink-mode config) :logical))
   :excludes (mapcar (lambda (pattern)
                       (sb-ext:string-to-octets
                        pattern :external-format (name-external-format)
                                :null-terminate t))
                     (du-config-excludes config))
   :quote-style (%terminal-quoting-style config out-fd)
   :line-buffered (and (not *out-stream*) (= (%isatty out-fd) 1))
   :out-fd out-fd))

(defun run (config &key (out-fd 1))
  "Execute du according to CONFIG; returns exit status."
  ;; Boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((files-from (du-config-files0-from config))
        (state (%new-state config out-fd))
        (*out* (make-array (* 2 +out-limit+) :element-type '(unsigned-byte 8)
                                             :adjustable t :fill-pointer 0)))
    (%tzset)
    (if files-from
        (%walk-files0 state files-from)
        (loop for name in (du-config-files config)
              for index of-type fixnum from 1
              do (%walk-argument state nil name index)))
    (when (du-config-total config)
      ;; GNU du intentionally prints "total" unquoted regardless of quoting style.
      (%emit-line state (walk-state-tot-dui state) "total" nil))
    (%flush state)
    (if (walk-state-ok state) 0 1)))

;;; driver.cl ends here

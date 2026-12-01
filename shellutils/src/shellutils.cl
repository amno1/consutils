;;; shellutils.cl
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

;;; High-level programmatic Common Lisp API for the GNU-compatible shellutils
;;; collection. Each exported function corresponds to its shell utility and
;;; accepts arguments and keyword options matching its CLI options, delegating
;;; to the underlying :<prog>.api subsystem without loading CLI option parsers
;;; or calling sb-ext:exit inside the host Lisp image.

;;; Code:

(in-package #:shellutils)

(declaim (optimize (speed 3) (safety 1)))

(declaim (inline %c-signal))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("signal" %c-signal) sb-sys:system-area-pointer
    (signum sb-alien:int)
    (handler sb-sys:system-area-pointer)))


;;; Internal helpers

(defun %ensure-list (x)
  (cond ((null x) nil)
        ((listp x) x)
        (t (list x))))

(defun %octets-string (octets)
  "Return the bytes OCTETS, which may be adjustable, as a Latin-1 string."
  ;; Public Lisp API: the vector is whatever was collected or passed in.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (consutils.common:byte-string
   (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun %emit-text (text stream &optional newline)
  (when stream
    (write-string text stream)
    (when newline
      (write-char (if (eq newline :zero) #\Nul #\Newline) stream)))
  text)

(defun %fork-and-wait (child-thunk)
  "Run CHILD-THUNK in a forked child process and return its exit status."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((pid (sb-posix:fork)))
    (cond
      ((zerop pid)
       (handler-case
           (progn
             (funcall child-thunk)
             (sb-ext:exit :code 0 :abort t))
         (error (e)
           (declare (ignore e))
           (sb-ext:exit :code 125 :abort t))))
      (t
       (multiple-value-bind (_pid status) (sb-posix:waitpid pid 0)
         (declare (ignore _pid))
         (cond
           ((sb-posix:wifexited status) (sb-posix:wexitstatus status))
           ((sb-posix:wifsignaled status) (+ 128 (sb-posix:wtermsig status)))
           (t 1)))))))

(defun %byte-input (fd)
  "Return a stream that reads bytes from the descriptor FD."
  (sb-sys:make-fd-stream fd :input t :element-type '(unsigned-byte 8)
                            :auto-close nil))

(defun %call-with-output-fd (stream fn)
  "Invoke FN with a POSIX output file descriptor, copying into STREAM when
STREAM is not backed by an fd (such as a string output stream)."
  ;; Public Lisp API: accepts arbitrary Lisp stream targets.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((null stream)
     (funcall fn 1))
    ((and (typep stream 'sb-sys:fd-stream)
          (ignore-errors (sb-sys:fd-stream-fd stream)))
     (finish-output stream)
     (funcall fn (sb-sys:fd-stream-fd stream)))
    (t
     (multiple-value-bind (rfd wfd) (sb-posix:pipe)
       (let* ((char-p (subtypep (stream-element-type stream) 'character))
              (reader (sb-thread:make-thread
                       (lambda ()
                         (let ((in (%byte-input rfd))
                               (buf (make-array
                                     65536 :element-type '(unsigned-byte 8))))
                           (loop for n = (read-sequence buf in)
                                 while (plusp n)
                                 do (if char-p
                                        (dotimes (i n)
                                          (write-char (code-char (aref buf i))
                                                      stream))
                                        (write-sequence buf stream :end n)))))
                       :name "shellutils-pipe-reader")))
         (unwind-protect
              (prog1 (funcall fn wfd)
                (sb-posix:close wfd)
                (setf wfd -1))
           (when (>= wfd 0)
             (ignore-errors (sb-posix:close wfd)))
           (ignore-errors (sb-thread:join-thread reader))
           (ignore-errors (sb-posix:close rfd))))))))


;;; Utilities (A-Z + [)

(defun arch (&key stream)
  "Report machine hardware architecture name (equivalent to `uname -m').
If STREAM is non-nil, write the result followed by a newline to STREAM."
  (multiple-value-bind (machine err) (arch.api:machine-architecture)
    (when err
      (error "arch: uname failed (~a)" (sb-int:strerror err)))
    (%emit-text machine stream t)))

(defun basename (names &key suffix multiple zero quote stream)
  "Strip directory prefix and optional SUFFIX from NAMES.
When NAMES is a string and MULTIPLE is NIL, returns the stripped string.
When NAMES is a list or MULTIPLE is true, processes each name and returns
the list of results. If STREAM is non-nil, writes output formatted according
to ZERO (NUL terminator) and QUOTE (shell quoting)."
  (if (and (stringp names) (not multiple))
      (if stream
          (basename.api:output-basename names
                                        :suffix suffix :zero zero
                                        :quote quote :stream stream)
          (basename.api:basename names :suffix suffix))
      (let* ((list (%ensure-list names))
             (results
              (mapcar (lambda (n) (basename.api:basename n :suffix suffix))
                      list)))
        (when stream
          (basename.api:basename-batch list
                                       :suffix suffix :zero zero
                                       :quote quote :stream stream))
        results)))

(defun basenc (infile &key (encoding :base64)
                           base64 base64url base32 base32hex base16
                           base2msbf base2lsbf z85 base58
                           decode ignore-garbage (wrap 76)
                           (stream *standard-output*)
                        (error-stream *error-output*))
  "Encode or decode INFILE (path or \"-\") according to GNU basenc options,
writing output to STREAM. Uses basenc's streaming/SIMD path; returns 0 or 1."
  (%call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:basenc (or infile "-")
                        :encoding encoding
                        :base64 base64 :base64url base64url
                        :base32 base32 :base32hex base32hex
                        :base16 base16
                        :base2msbf base2msbf :base2lsbf base2lsbf
                        :z85 z85 :base58 base58
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))))

(defun base64 (infile &key decode ignore-garbage (wrap 76)
                           (stream *standard-output*)
                        (error-stream *error-output*))
  "Base64 encode or decode INFILE (path or \"-\") to STREAM. Returns 0 or 1."
  (%call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:base64 (or infile "-")
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))))

(defun base32 (infile &key decode ignore-garbage (wrap 76)
                           (stream *standard-output*)
                        (error-stream *error-output*))
  "Base32 encode or decode INFILE (path or \"-\") to STREAM. Returns 0 or 1."
  (%call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:base32 (or infile "-")
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))))

(defun cat (files &key number number-nonblank nonblank squeeze squeeze-blank
                       show-ends ends show-nonprinting vmode show-tabs tabs
                       show-all all implementation threads
                       (chunk-size cat.api:+default-chunk-size+)
                       (stream *standard-output*))
  "Concatenate FILES to STREAM according to GNU cat options, using cat's
zero-copy/streaming/parallel SIMD path. Returns exit status (0 or 1)."
  (%call-with-output-fd
   stream
   (lambda (fd)
     (cat.api:cat (%ensure-list files)
                  :number number
                  :number-nonblank number-nonblank :nonblank nonblank
                  :squeeze squeeze :squeeze-blank squeeze-blank
                  :show-ends show-ends :ends ends
                  :show-nonprinting show-nonprinting :vmode vmode
                  :show-tabs show-tabs :tabs tabs
                  :show-all show-all :all all
                  :implementation implementation
                  :threads threads
                  :chunk-size chunk-size
                  :out-fd fd))))

;; The ids a chrooted command is to run with.
(defstruct (chroot-ids (:copier nil))
  (uid nil)
  (gid nil)
  (username nil)
  (gid-inferred nil)
  (gids nil)
  (gids-p nil))

(defun %chroot-from-passwd (ids groups)
  "Fill in the group and user name of IDS from the passwd entry."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (chroot-ids-uid ids)
             (or (null groups) (null (chroot-ids-gid ids))))
    (let ((pw (consutils.common:lookup-pwuid (chroot-ids-uid ids))))
      (when pw
        (unless (chroot-ids-gid ids)
          (setf (chroot-ids-gid ids) (sb-posix:passwd-gid pw)
                (chroot-ids-gid-inferred ids) t))
        (setf (chroot-ids-username ids) (sb-posix:passwd-name pw))))))

(defun %chroot-groups (ids groups required-p)
  "Note in IDS the supplementary groups.

REQUIRED-P says to give up if GROUPS are bad and none were found before."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((and groups (plusp (length groups)))
     (multiple-value-bind (gids ok)
         (chroot.api:parse-additional-groups groups :show-errors nil)
       (cond (ok (setf (chroot-ids-gids ids) gids
                       (chroot-ids-gids-p ids) t))
             ((and required-p (not (chroot-ids-gids-p ids)))
              (sb-ext:exit :code chroot.api:+exit-canceled+ :abort t)))))
    ((and (null groups) (chroot-ids-gid ids) (chroot-ids-username ids))
     (let ((gids (chroot.api:user-groups (chroot-ids-username ids)
                                         (chroot-ids-gid ids))))
       (unless (eq gids :error)
         (setf (chroot-ids-gids ids) gids
               (chroot-ids-gids-p ids) t))))))

(defun %chroot-before (ids userspec groups)
  "Look up what can be told before the change of root."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when userspec
    (multiple-value-bind (uid gid err) (chroot.api:parse-user-spec userspec)
      (unless err
        (setf (chroot-ids-uid ids) uid
              (chroot-ids-gid ids) gid))))
  (%chroot-from-passwd ids groups)
  (%chroot-groups ids groups nil))

(defun %chroot-after (ids userspec groups)
  "Look the ids up again inside the new root."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when userspec
    (multiple-value-bind (uid gid err warn)
        (chroot.api:parse-user-spec userspec)
      (when (and err (not warn))
        (sb-ext:exit :code chroot.api:+exit-canceled+ :abort t))
      (setf (chroot-ids-uid ids) uid
            (chroot-ids-gid ids) gid)))
  (%chroot-from-passwd ids groups)
  (%chroot-groups ids groups t))

(defun %chroot-become (ids userspec groups)
  "Take on the groups and user of IDS."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((gids (chroot-ids-gids ids)))
    (when (or (and (chroot-ids-gid-inferred ids) (or gids groups))
              (and (null userspec) groups)
              (chroot-ids-gids-p ids))
      (unless (chroot.api:apply-setgroups gids)
        (sb-ext:exit :code chroot.api:+exit-canceled+ :abort t))))
  (when (chroot-ids-gid ids)
    (sb-posix:setgid (chroot-ids-gid ids)))
  (when (chroot-ids-uid ids)
    (sb-posix:setuid (chroot-ids-uid ids))))

(defun chroot (newroot &key command userspec groups skip-chdir)
  "Run COMMAND (default \"$SHELL -i\") with root directory set to NEWROOT
in a child process. USERSPEC specifies USER[:GROUP], GROUPS specifies
comma-separated supplementary groups, and SKIP-CHDIR skips `chdir(\"/\")'
when NEWROOT is `/'. Returns the child exit status."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((command (or (%ensure-list command)
                     (list (or (sb-ext:posix-getenv "SHELL") "/bin/sh") "-i")))
        (old-root (chroot.api:is-root-p newroot)))
    (when (and (not old-root) skip-chdir)
      (error "chroot: --skip-chdir is only permitted when NEWROOT is \"/\""))
    (%fork-and-wait
     (lambda ()
       (let ((ids (make-chroot-ids)))
         (unless old-root
           (%chroot-before ids userspec groups))
         (sb-posix:chroot newroot)
         (unless skip-chdir
           (sb-posix:chdir "/"))
         (%chroot-after ids userspec groups)
         (%chroot-become ids userspec groups)
         (sb-ext:exit :code (chroot.api:exec-command command) :abort t))))))

(defun %date-resolve-format (format iso-8601 rfc-email rfc-3339 resolution)
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    (format format)
    (rfc-email "%a, %d %b %Y %H:%M:%S %z")
    (iso-8601
     (ecase (if (eq iso-8601 t) :date
                (intern (string-upcase (string iso-8601)) :keyword))
       (:date "%Y-%m-%d")
       (:hours "%Y-%m-%dT%H%:z")
       (:minutes "%Y-%m-%dT%H:%M%:z")
       (:seconds "%Y-%m-%dT%H:%M:%S%:z")
       (:ns "%Y-%m-%dT%H:%M:%S,%N%:z")))
    (rfc-3339
     (ecase (intern (string-upcase (string rfc-3339)) :keyword)
       (:date "%Y-%m-%d")
       (:seconds "%Y-%m-%d %H:%M:%S%:z")
       (:ns "%Y-%m-%d %H:%M:%S.%N%:z")))
    (resolution "%s.%N")
    (t (date.api:default-date-format))))

(defun date (&key date file format iso-8601 rfc-email rfc-3339 reference
                  resolution set utc debug tz (stream *standard-output*))
  "Display or set the system date and time.
Supports -d DATE, -f FILE, +FORMAT, -I ISO-8601, -R RFC-EMAIL, --rfc-3339,
-r REFERENCE, --resolution, -s SET, and -u UTC. Returns the formatted string
(or list of strings when FILE is given) and prints to STREAM if non-nil."
  (declare (ignore debug))
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((raw-fmt
          (%date-resolve-format format iso-8601 rfc-email rfc-3339 resolution))
         (fmt (date.api:adjust-resolution raw-fmt))
         (use-c (not (null rfc-email)))
         (eff-tz (or tz (when utc "UTC0") (sb-ext:posix-getenv "TZ"))))
    (labels ((emit-ts (sec nsec)
               (let ((txt
                      (or (date.api:format-date fmt sec nsec eff-tz use-c) "")))
                 (%emit-text txt stream t))))
      (cond
        (file
         (let ((in-stdin (string= file "-"))
               (out nil))
           (let ((in (if in-stdin
                         *standard-input*
                         (open file :direction :input :external-format
                               :utf-8))))
             (unwind-protect
                  (loop for line = (read-line in nil nil)
                        while line
                        do (multiple-value-bind (s ns valid)
                               (date.api:parse-datetime line eff-tz)
                             (unless valid
                               (error "date: invalid date ~s" line))
                             (push (emit-ts s ns) out)))
               (unless in-stdin (close in))))
           (nreverse out)))
        (reference
         (multiple-value-bind (s ns err) (date.api:file-mtime reference)
           (when err
             (error "date: ~a: ~a" reference (sb-int:strerror err)))
           (emit-ts s ns)))
        (resolution
         (multiple-value-bind (s ns) (date.api:time-resolution)
           (emit-ts s ns)))
        ((or date set)
         (let ((ds (or set date)))
           (multiple-value-bind (s ns valid) (date.api:parse-datetime ds eff-tz)
             (unless valid
               (error "date: invalid date ~s" ds))
             (when set
               (let ((err (date.api:set-system-time s ns)))
                 (when err
                   (error "date: cannot set date: ~a" (sb-int:strerror err)))))
             (emit-ts s ns))))
        (t
         (multiple-value-bind (s ns) (date.api:current-time)
           (emit-ts s ns)))))))

(defun dirname (names &key zero quote stream)
  "Strip the last non-slash component and trailing slashes from NAMES.
Returns a string when NAMES is a string, or a list of strings when NAMES is a
list. If STREAM is non-nil, writes formatted output to STREAM."
  (if (stringp names)
      (if stream
          (dirname.api:output-dirname names :zero zero :quote quote
                                      :stream stream)
          (dirname.api:dirname names))
      (let ((results (mapcar #'dirname.api:dirname names)))
        (when stream
          (dirname.api:dirname-batch names :zero zero :quote quote
                                     :stream stream))
        results)))

(defun %du-block-size (block-size human-options)
  "Return the block size BLOCK-SIZE asks for and the options for it."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((integerp block-size) (values block-size human-options))
    (t (multiple-value-bind (size options err)
           (du.api:parse-block-size (princ-to-string block-size))
         (when err
           (error "du: invalid block size ~s" block-size))
         (values size (or options human-options))))))

(defun %du-sizes (bytes human-readable si block-size)
  "Return the block size and human-readable options for DU."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((options (cond (bytes nil)
                       (human-readable '(:autoscale t :si t :base-1024 t))
                       (si '(:autoscale t :si t :base-1024 nil)))))
    (cond ((or bytes human-readable si) (values 1 options))
          (block-size (%du-block-size block-size options))
          (t (values 1024 options)))))

(defun %du-threshold (threshold)
  "Return THRESHOLD as a number."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((null threshold) 0)
        ((integerp threshold) threshold)
        (t (multiple-value-bind (value err)
               (du.api:parse-threshold (princ-to-string threshold))
             (when err
               (error "du: invalid threshold ~s" threshold))
             value))))

(defun %du-time-format (style)
  "Return the time format the time style STYLE stands for."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((null style) "%Y-%m-%d %H:%M")
        ((string= style "full-iso") "%Y-%m-%d %H:%M:%S.%N %z")
        ((string= style "long-iso") "%Y-%m-%d %H:%M")
        ((string= style "iso") "%Y-%m-%d")
        ((zerop (length style)) "%Y-%m-%d %H:%M")
        ((char= (char style 0) #\+) (subseq style 1))
        (t style)))

(defun du (&key (files '(".")) all apparent-size block-size bytes count-links
                dereference dereference-args exclude files0-from human-readable
                inodes max-depth null one-file-system separate-dirs show-time
                si summarize threshold time-style time-type total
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
       (du.api:make-du-config
        :null-terminate (not (null null))
        :all (not (null all))
        :apparent-size (not (null (or apparent-size bytes)))
        :block-size size
        :human-opts human-options
        :total (not (null total))
        :max-depth (if summarize 0 max-depth)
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
        :excludes (%ensure-list exclude)
        :files0-from files0-from
        :files (%ensure-list files))))))

(defun echo (args &key no-newline escapes (stream *standard-output*))
  "Output ARGS separated by spaces and followed by a newline unless NO-NEWLINE
is true. If ESCAPES is true, backslash escapes (and \\c truncation) are
interpreted. Writes to STREAM if non-nil and returns the emitted string."
  (let* ((list (mapcar #'princ-to-string (%ensure-list args)))
         (joined (with-output-to-string (s)
                   (loop for (item . more) on list
                         do (write-string item s)
                            (when more (write-char #\Space s)))))
         (stop nil)
         (result
           (if escapes
               (let ((out (make-array 64 :element-type '(unsigned-byte 8)
                                         :adjustable t :fill-pointer 0)))
                 (setf stop
                       (echo.api:interpret-escapes (consutils.common:string-bytes joined) out))
                 (%octets-string out))
               joined))
         (final (if (or no-newline stop)
                    result
                    (concatenate 'string result (string #\Newline)))))
    (when stream
      (write-string final stream))
    final))

(defun %env-start (ignore-environment env0-from base)
  "Return the environment ENV starts from."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((and ignore-environment env0-from)
     (env.api:read-env0-file env0-from))
    (ignore-environment nil)
    (env0-from
     (let ((current (copy-list base)))
       (dolist (e (env.api:read-env0-file env0-from) current)
         (setf current (if (find #\= e)
                           (env.api:env-vector-set current e)
                           (append current (list e)))))))
    (t (copy-list base))))

(defun %env-listing-style (quoting-style)
  "Return the quoting style QUOTING-STYLE asks for, NIL for none."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((style
          (cond
            ((null quoting-style) nil)
            ((keywordp quoting-style) quoting-style)
            (t (multiple-value-bind (found problem)
                   (env.api:match-quoting-style (string quoting-style))
                 (when problem
                   (error "env: ~a" problem))
                 found)))))
    (if (eq style :literal) nil style)))

(defun %env-print (environment style null stream)
  "Write ENVIRONMENT to STREAM, if any, quoted in STYLE."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when stream
    (let ((end (if null #\Nul #\Newline)))
      (dolist (entry environment)
        (write-string (if style
                          (env.api:format-entry (consutils.common:string-bytes entry) style)
                          entry)
                      stream)
        (write-char end stream)))))

(defun %env-mark (table signals value)
  "Set the entry of TABLE for each of SIGNALS to VALUE."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (dolist (s (%ensure-list signals))
    (setf (aref table (env.api:parse-signal-spec (princ-to-string s)))
          value)))

(defun %env-exec (program argv environment chdir default ignore block)
  "In the child: set up signals and directory, then execute PROGRAM."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (not (or default ignore block))
      (progn
        (when chdir (sb-posix:chdir chdir))
        (env.api:exec-with-env program argv environment nil))
      (let ((modes (make-array 65 :initial-element nil))
            (blocked (make-array 65 :initial-element nil))
            (unblocked (make-array 65 :initial-element nil)))
        (%env-mark modes default :default)
        (%env-mark modes ignore :ignore)
        (%env-mark blocked block t)
        (when chdir (sb-posix:chdir chdir))
        (env.api:apply-signal-mask blocked unblocked)
        (env.api:exec-with-env program argv environment
                               (env.api:reset-signal-handlers modes)))))

(defun env (&key command ignore-environment unset set chdir null argv0
                 quoting-style default-signal ignore-signal block-signal
                 list-signal-handling debug env0-from
              (stream *standard-output*))
  "Report modified environment (when COMMAND is NIL) or execute COMMAND in a
forked child with modified environment, working directory, signal handling,
and argv[0]. Returns the resulting environment list (when COMMAND is NIL) or
child exit status (when COMMAND is provided)."
  (declare (ignore debug))
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((env.api:*exit-on-error* nil)
        (command (%ensure-list command))
        (base (sb-ext:posix-environ)))
    (when (and null command)
      (error "env: cannot specify --null with command"))
    (when (and (or chdir argv0) (null command))
      (error "env: --chdir and --argv0 require a command"))
    (let ((environment (%env-start ignore-environment env0-from base)))
      (when (or (not ignore-environment) env0-from)
        (dolist (name (%ensure-list unset))
          (setf environment (env.api:env-vector-unset environment name))))
      (dolist (assignment (%ensure-list set))
        (setf environment (env.api:env-vector-set environment assignment)))
      (when list-signal-handling
        (env.api:list-signal-handling))
      (cond
        ((null command)
         (%env-print environment (%env-listing-style quoting-style) null
                     stream)
         environment)
        (t
         (%fork-and-wait
          (lambda ()
            (%env-exec (first command)
                       (if argv0 (cons argv0 (rest command)) command)
                       environment chdir default-signal ignore-signal
                       block-signal))))))))

(defun expr (&rest tokens)
  "Evaluate an expression given as TOKENS (atoms are coerced to strings; a
single list argument is also accepted). Returns an integer or string."
  (let* ((consutils.common:*program-name* "expr")
         (expr.api:*exit-on-error* nil)
         (flat (if (and (= (length tokens) 1) (listp (first tokens)))
                   (first tokens)
                   tokens))
         (strs (mapcar #'princ-to-string flat))
         (val (expr.api:evaluate-expr strs)))
    (ecase (expr.api:expr-value-type val)
      (:int (expr.api:expr-value-int val))
      (:str (expr.api:expr-value-str val)))))

(defun %expand-factors (factor-alist)
  (loop for (p . e) in factor-alist
        nconc (make-list e :initial-element p)))

(defun factor (numbers &key exponents debug (stream *standard-output*))
  "Factorize integer(s) NUMBERS into prime factors.
If NUMBERS is a single integer or string, returns the flat list of prime
factors (or an alist ((prime . exponent) ...) when EXPONENTS is true). If
NUMBERS is a list, returns a list of factorizations. If NUMBERS is NIL, reads
lines from *STANDARD-INPUT*. Writes formatted lines to STREAM when non-nil."
  (declare (ignore debug))
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((factor.api:*exit-on-error* nil)
        (factor.api:*out-stream* stream)
        (factor.api:*stdout-tty* nil)
        (single-p (and numbers (not (listp numbers)))))
    (flet ((factor-one (x)
             (let* ((n (if (integerp x)
                           (if (< x 0)
                               (error
                                "factor: ~d is not a valid positive integer" x)
                               x)
                           (factor.api:parse-positive-integer
                            (princ-to-string x))))
                    (fs (factor.api:factorize n)))
               (when stream
                 (factor.api:lbuf-write-line
                  (factor.api:format-factors-line n fs exponents))
                 (factor.api:lbuf-flush))
               (if exponents fs (%expand-factors fs)))))
      (cond
        (single-p (factor-one numbers))
        (numbers (mapcar #'factor-one numbers))
        (t
         (let ((res nil))
           (loop for line = (read-line *standard-input* nil nil)
                 while line
                 do (let ((trimmed
                           (string-trim '(#\Space #\Tab #\Return) line)))
                      (when (plusp (length trimmed))
                        (push (factor-one trimmed) res))))
           (nreverse res)))))))

(defun false (&rest args)
  "Do nothing, unsuccessfully; always returns NIL."
  (declare (ignore args))
  nil)

(defun groups (&key users (stream *standard-output*))
  "Return and optionally print group memberships for the current process or
specified USERS (string or list of strings)."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (labels ((names-for-gids (gids)
             (mapcar
              (lambda (g) (or (groups.api:group-name g) (princ-to-string g)))
              gids))
           (for-user (username)
             (let* ((rgid nil) (egid nil) (pw-gid nil) (ruid nil))
               (cond
                 (username
                  (multiple-value-bind (uid gid)
                      (groups.api:lookup-user username)
                    (unless uid (error "groups: ~s: no such user" username))
                    (setf ruid uid rgid gid egid gid)
                    (let ((pw (consutils.common:lookup-pwuid ruid)))
                      (when pw (setf pw-gid (sb-posix:passwd-gid pw))))))
                 (t
                  (setf rgid (sb-posix:getgid) egid (sb-posix:getegid))))
               (let ((extra (if username
                                (groups.api:user-groups username
                                                        (or pw-gid egid))
                                (groups.api:process-groups egid))))
                 (when (eq extra :error)
                   (error "groups: failed to get groups"))
                 (let ((gids (list rgid)))
                   (when (/= egid rgid) (push egid gids))
                   (dolist (g extra)
                     (when (and (/= g rgid) (/= g egid))
                       (push g gids)))
                   (names-for-gids (nreverse gids)))))))
    (cond
      ((null users)
       (let ((gs (for-user nil)))
         (when stream
           (format stream "~{~a~^ ~}~%" gs))
         gs))
      ((stringp users)
       (let ((gs (for-user users)))
         (when stream
           (format stream "~a : ~{~a~^ ~}~%" users gs))
         gs))
      (t
       (loop for u in users
             for gs = (for-user u)
             do (when stream (format stream "~a : ~{~a~^ ~}~%" u gs))
             collect (cons u gs))))))

(defun hostid (&key stream)
  "Return the hexadecimal numeric identifier for the current host."
  (%emit-text (hostid.api:format-host-id (hostid.api:host-id)) stream t))

;;; id

;; Public Lisp API: ids, names and streams are whatever callers and the system
;; give, so the notes about generic arguments are muffled.
(defun %id-numbers (username)
  "Return the real and effective user and group IDs of USERNAME or of us."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if username
      (multiple-value-bind (uid gid ok) (id.api:lookup-user-spec username)
        (unless ok
          (error "id: ~s: no such user" username))
        (values uid uid gid gid))
      (values (sb-posix:getuid) (sb-posix:geteuid)
              (sb-posix:getgid) (sb-posix:getegid))))

(defun %id-gids (username ruid egid rgid)
  "Return the group IDs of USERNAME, or of us, the real and effective first."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((extra (if username
                   (let ((pw (consutils.common:lookup-pwuid ruid)))
                     (id.api:user-groups
                      username (if pw (sb-posix:passwd-gid pw) egid)))
                   (id.api:process-groups egid))))
    (when (eq extra :error)
      (error "id: failed to get groups"))
    (let ((gids (list rgid)))
      (when (/= egid rgid)
        (push egid gids))
      (dolist (g extra)
        (when (and (/= g rgid) (/= g egid))
          (push g gids)))
      (nreverse gids))))

(defun %id-group-or-number (gid)
  "Return the name of the group GID, or GID as a string if it has none."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (id.api:group-name gid) (princ-to-string gid)))

(defun %id-user-or-number (uid)
  "Return the name of the user UID, or UID as a string if it has none."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (id.api:user-name uid) (princ-to-string uid)))

(defun %id-emit-one (value stream end-byte)
  "Print VALUE and END-BYTE if there is a STREAM; return VALUE."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when stream
    (id.api:out (princ-to-string value))
    (id.api:out-byte end-byte)
    (id.api:flush-output-buffer))
  value)

(defun %id-emit-list (values stream delim-byte end-byte)
  "Print VALUES if there is a STREAM; return VALUES."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when stream
    (loop for (value . more) on values
          do (id.api:out (princ-to-string value))
             (id.api:out-byte (if more delim-byte end-byte)))
    (id.api:flush-output-buffer))
  values)

(defun %id-print-record (ruid euid rgid egid gids names end-byte)
  "Print the line id shows by default.

NAMES is a list of the names of the real user and group."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (id.api:out (format nil "uid=~d~@[(~a)~] gid=~d~@[(~a)~]"
                      ruid (first names) rgid (second names)))
  (when (/= euid ruid)
    (id.api:out (format nil " euid=~d~@[(~a)~]"
                        euid (id.api:user-name euid))))
  (when (/= egid rgid)
    (id.api:out (format nil " egid=~d~@[(~a)~]"
                        egid (id.api:group-name egid))))
  (id.api:out " groups=")
  (loop for (g . more) on gids
        do (id.api:out (format nil "~d~@[(~a)~]" g (id.api:group-name g)))
           (when more
             (id.api:out ",")))
  (id.api:out-byte end-byte)
  (id.api:flush-output-buffer))

(defun %id-record (username stream end-byte)
  "Return, and print to STREAM, everything id tells about USERNAME or us."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (ruid euid rgid egid) (%id-numbers username)
    (let* ((user (id.api:user-name ruid))
           (group (id.api:group-name rgid))
           (gids (%id-gids username ruid egid rgid)))
      (when stream
        (%id-print-record ruid euid rgid egid gids (list user group)
                          end-byte))
      (list :uid ruid :user user :gid rgid :group group
            :euid euid :egid egid
            :groups (mapcar (lambda (g) (cons g (id.api:group-name g)))
                            gids)))))

(defun %id-one (username choice name real stream zero)
  "Do for USERNAME, or for us, what CHOICE asks.

CHOICE is :USER, :GROUP, :GROUPS or NIL for everything.  NAME, REAL, STREAM
and ZERO are as for ID."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((end-byte (if zero 0 10)))
    (if (null choice)
        (%id-record username stream end-byte)
        (multiple-value-bind (ruid euid rgid egid) (%id-numbers username)
          (case choice
            (:user
             (let ((uid (if real ruid euid)))
               (%id-emit-one (if name (%id-user-or-number uid) uid)
                             stream end-byte)))
            (:group
             (let ((gid (if real rgid egid)))
               (%id-emit-one (if name (%id-group-or-number gid) gid)
                             stream end-byte)))
            (t
             (let ((gids (%id-gids username ruid egid rgid)))
               (%id-emit-list (if name
                                  (mapcar #'%id-group-or-number gids)
                                  gids)
                              stream (if zero 0 32) end-byte))))))))

(defun id (&key target context group groups name real user zero
                (stream *standard-output*))
  "Return and/or print real and effective user and group IDs.
Supports TARGET (user string or list), -Z CONTEXT, -g GROUP, -G GROUPS,
-n NAME, -r REAL, -u USER, and -z ZERO."
  (declare (ignore context))
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (> (count-if #'identity (list group groups user)) 1)
    (error "id: cannot print \"only\" of more than one choice"))
  (when (and (or name real) (not (or group groups user)))
    (error "id: cannot print only names or real IDs in default format"))
  (let ((id.api:*out-stream* stream)
        (choice (cond (user :user) (group :group) (groups :groups))))
    (flet ((run-one (username)
             (%id-one username choice name real stream zero)))
      (cond ((null target) (run-one nil))
            ((stringp target) (run-one target))
            (t (mapcar #'run-one target))))))

(defun link (file1 file2)
  "Create a hard link FILE2 pointing to FILE1. Returns T."
  (link.api:link-file file1 file2)
  t)

(defun logname (&key stream)
  "Return the current user's login name (via getlogin())."
  (let ((name (logname.api:login-name)))
    (unless name
      (error "logname: no login name"))
    (%emit-text name stream t)))

(defun nice (&key command adjustment)
  "Get current scheduling niceness (when COMMAND is NIL), or run COMMAND in a
forked child with niceness adjusted by ADJUSTMENT (default 10)."
  (let ((cmd-list (%ensure-list command)))
    (when (null cmd-list)
      (multiple-value-bind (prio err) (nice.api:get-niceness)
        (when err
          (error "nice: cannot get niceness: ~a" (sb-int:strerror err)))
        (return-from nice prio)))
    (let ((adj (cond ((null adjustment) 10)
                     ((integerp adjustment) adjustment)
                     (t (multiple-value-bind (val err)
                            (nice.api:parse-adjustment
                             (princ-to-string adjustment))
                          (when err (error "nice: ~a" err))
                          val)))))
      (%fork-and-wait
       (lambda ()
         (nice.api:adjust-niceness adj)
         (let ((rc (nice.api:exec-command cmd-list)))
           (sb-ext:exit :code rc :abort t)))))))

(defun nohup (command &optional home-dir)
  "Run COMMAND in a forked child immune to SIGHUP, redirecting TTY stdout/stderr
to nohup.out and TTY stdin from /dev/null. Returns the child exit status."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((cmd-list (%ensure-list command)))
    (unless cmd-list
      (error "nohup: missing operand"))
    (%fork-and-wait
     (lambda ()
       (%c-signal sb-posix:sighup (sb-sys:int-sap 1))
       (when (plusp (sb-unix:unix-isatty 0))
         (let ((in-fd (sb-posix:open "/dev/null" sb-posix:o-rdonly)))
           (when (/= in-fd 0)
             (sb-posix:dup2 in-fd 0)
             (sb-posix:close in-fd))))
       (when (plusp (sb-unix:unix-isatty 1))
         (let ((out-fd (nohup.api:open-nohup-out t home-dir)))
           (unless out-fd (sb-ext:exit :code 125 :abort t))
           (when (/= out-fd 1)
             (sb-posix:dup2 out-fd 1)
             (sb-posix:close out-fd))
           (when (plusp (sb-unix:unix-isatty 2))
             (sb-posix:dup2 1 2))))
       (let ((rc (nohup.api:exec-command cmd-list)))
         (sb-ext:exit :code rc :abort t))))))

(defun nproc (&key all (ignore 0) (environment #'sb-ext:posix-getenv) stream)
  "Return the number of installed (when ALL) or available processing units,
minus IGNORE (clamped to at least 1)."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((count (nproc.api:num-processors (if all :all :current)
                                         :environment environment)))
    (setf count (max 1 (- count ignore)))
    (when stream
      (format stream "~d~%" count))
    count))

(defun pathchk (names &key portability extra-portability)
  "Validate filename(s) NAMES for validity and optional POSIX (-p) and
leading-hyphen/empty (-P) portability. Returns (VALUES OK-P INVALID-NAMES)."
  (let ((consutils.common:*program-name* "pathchk")
        (bad nil))
    (dolist (name (%ensure-list names))
      (unless
          (pathchk.api:validate-file-name name portability extra-portability)
        (push name bad)))
    (setf bad (nreverse bad))
    (values (null bad) bad)))

(defun pinky (&key users long omit-heading omit-fullname omit-where
                   omit-idle omit-home-shell omit-project omit-plan lookup
                   (utmp-file pinky.api:+utmp-file+)
                   (stream *standard-output*))
  "Lightweight finger utility. Runs pinky with the specified options writing to
STREAM and returns the exit status."
  (let* ((cfg (pinky.api:make-pinky-config
               :short-format-p (not long)
               :include-heading-p (not omit-heading)
               :include-fullname-p (not omit-fullname)
               :include-where-p (not omit-where)
               :include-idle-p (not omit-idle)
               :include-home-shell-p (not omit-home-shell)
               :include-project-p (not omit-project)
               :include-plan-p (not omit-plan)
               :do-lookup-p (not (null lookup))
               :users (%ensure-list users)))
         (*standard-output* (or stream *standard-output*)))
    (pinky.api:run cfg utmp-file)))

(defun printenv (&key variables null quoting-style
                      (environment (sb-ext:posix-environ))
                      (stream *standard-output*))
  "Query environment variables. With no VARIABLES, returns ENVIRONMENT (list
of \"VAR=VAL\" strings). With a single string variable, returns its value
string (or NIL if unset). With a list of variables, returns an alist of
`(NAME . VALUE)` pairs. Writes output to STREAM if non-nil."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((qs (cond
              ((null quoting-style) nil)
              ((keywordp quoting-style) quoting-style)
              (t (multiple-value-bind (st prob)
                     (printenv.api:match-quoting-style (string quoting-style))
                   (when prob (error "printenv: ~a" prob))
                   st))))
        (term (if null #\Nul #\Newline)))
    (when (eq qs :literal) (setf qs nil))
    (flet ((emit-entry (str)
             (when stream
               (write-string (if qs
                                 (printenv.api:format-entry (consutils.common:string-bytes str)
                                                            qs)
                                 str)
                             stream)
               (write-char term stream))))
      (cond
        ((null variables)
         (dolist (entry environment)
           (emit-entry entry))
         environment)
        ((stringp variables)
         (let ((vals (printenv.api:lookup-variable variables environment)))
           (dolist (v vals) (emit-entry v))
           (first vals)))
        (t
         (loop for name in variables
               for vals = (printenv.api:lookup-variable name environment)
               do (dolist (v vals) (emit-entry v))
               collect (cons name (first vals))))))))

(defun printf (format-string &rest arguments)
  "Format and print ARGUMENTS according to C/POSIX printf FORMAT-STRING to
*STANDARD-OUTPUT*. Returns the formatted string."
  (let ((s (with-output-to-string (out)
             (let ((printf.api:*out-stream* out))
               (printf.api:run format-string
                               (mapcar #'princ-to-string arguments))))))
    (write-string s *standard-output*)
    s))

(defun pwd (&key logical physical stream)
  "Return the current working directory string. If LOGICAL is true (and
PHYSICAL is false), respects a valid $PWD."
  (let* ((use-logical (and logical (not physical)))
         (path (pwd.api:current-directory :logical use-logical)))
    (%emit-text path stream t)))

(defun readlink (files &key canonicalize canonicalize-existing
                            canonicalize-missing no-newline zero verbose
                            quoting-style stream)
  "Read symlink value or canonicalized path for FILES (string or list). Returns
the resolved string (or list of strings, or signals an error on failure)."
  (declare (ignore verbose))
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((mode (cond (canonicalize-missing readlink.api:+can-missing+)
                    (canonicalize-existing readlink.api:+can-existing+)
                    (canonicalize readlink.api:+can-all-but-last+)
                    (t nil)))
        (qs (cond
              ((null quoting-style) nil)
              ((keywordp quoting-style) quoting-style)
              (t (multiple-value-bind (st prob)
                     (readlink.api:match-quoting-style (string quoting-style))
                   (when prob (error "readlink: ~a" prob))
                   st))))
        (single-p (stringp files)))
    (when (eq qs :literal) (setf qs nil))
    (labels ((resolve-one (file emit-term)
               (multiple-value-bind (val err)
                   (if mode
                       (readlink.api:canonicalize-path file mode)
                       (readlink.api:read-symlink file))
                 (when err
                   (error "readlink: ~a: ~a" file (sb-int:strerror err)))
                 (when stream
                   (write-string (if qs
                                     (readlink.api:quote-string
                                      (consutils.common:string-bytes val) qs)
                                     val)
                                 stream)
                   (when emit-term
                     (write-char (if zero #\Nul #\Newline) stream)))
                 val)))
      (if single-p
          (resolve-one files (not no-newline))
          (mapcar (lambda (f) (resolve-one f t)) (%ensure-list files))))))

(defun runcon (&key context command role type user range compute)
  "Print current SELinux context (when called with no arguments), or run
COMMAND with a modified or explicit SELinux security context in a
child process."
  (let ((runcon.api:*exit-on-error* nil))
    (when (and (null context) (null command)
               (null role) (null type) (null user) (null range) (not compute))
      (multiple-value-bind (ctx err) (runcon.api:get-current-context)
        (when err
          (error "runcon: failed to get current context: ~a"
                 (sb-int:strerror err)))
        (return-from runcon ctx)))
    (let ((cmd-list (%ensure-list command)))
      (unless cmd-list
        (error "runcon: no command specified"))
      (%fork-and-wait
       (lambda ()
         (setf runcon.api:*exit-on-error* nil)
         (runcon.api:apply-selinux-context role type user range
                                           compute context (first cmd-list))
         (let ((rc (runcon.api:exec-command cmd-list)))
           (sb-ext:exit :code rc :abort t)))))))

(defun seq (last-or-args &key first increment format equal-width
                              (separator (string #\Newline))
                              (stream *standard-output*))
  "Print numbers from FIRST to LAST in steps of INCREMENT to STREAM.
LAST-OR-ARGS may be LAST (number or string) or a list (FIRST LAST) or
(FIRST INCREMENT LAST). Returns T."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((seq.api:*exit-on-error* nil)
         (seq.api:*out-stream* stream)
         (args
          (cond ((listp last-or-args) (mapcar #'princ-to-string last-or-args))
                (increment (list (princ-to-string (or first 1))
                                 (princ-to-string increment)
                                 (princ-to-string last-or-args)))
                (first (list (princ-to-string first)
                             (princ-to-string last-or-args)))
                (t (list (princ-to-string last-or-args)))))
         (nargs (length args)))
    (multiple-value-bind (first-str step-str last-str)
        (case nargs
          (1 (values "1" "1" (first args)))
          (2 (values (first args) "1" (second args)))
          (3 (values (first args) (second args) (third args)))
          (t (error "seq: expected 1..3 operands, got ~d" nargs)))
      (let* ((fmt (when format (seq.api:validate-format format)))
             (first-op (seq.api:scan-arg first-str))
             (step-op (seq.api:scan-arg step-str))
             (last-op (seq.api:scan-arg last-str)))
        (when (zerop (seq.api:seq-operand-value step-op))
          (error "seq: invalid zero increment value: ~s" step-str))
        (cond
          ((and (null fmt)
                (not equal-width)
                (string= step-str "1")
                (seq.api:all-digits-p first-str)
                (or (string-equal last-str "inf")
                    (seq.api:all-digits-p last-str))
                (= (length separator) 1))
           (seq.api:seq-fast first-str last-str 1
                             (char-code (char separator 0))))
          (t
           (seq.api:print-numbers first-op step-op last-op
                                  fmt equal-width separator)))))
    t))

(defun sleep (&rest intervals)
  "Pause execution for the sum of INTERVALS (numbers or GNU duration strings
like \"0.5s\", \"2m\", \"1h\"). Returns T."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((total 0.0d0))
    (dolist (arg intervals)
      (if (numberp arg)
          (progn
            (when (< arg 0) (error "sleep: invalid negative interval ~s" arg))
            (incf total (coerce arg 'double-float)))
          (let ((secs (sleep.api:parse-duration (princ-to-string arg))))
            (unless secs
              (error "sleep: invalid time interval ~s" arg))
            (incf total secs))))
    (let ((err (sleep.api:xnanosleep total)))
      (when err
        (error "sleep: cannot read realtime clock: ~a" (sb-int:strerror err))))
    t))

(defun %stat-fs-format ()
  "Return the default format for a file system."
  (format nil
          "  File: \"%n\"~%    ID: %-8i ~
                                               Namelen: %-7l Type: %T~%Block ~
                                               size: %-10s Fundamental block ~
                                               size: %S~%Blocks: Total: %-10b ~
                                               Free: %-10f Available: ~
                                               %a~%Inodes: Total: %-10c Free: ~
                                               %d"))

(defun %stat-device-format ()
  "Return the default format for a device file."
  (format nil
          "  File: %N~%  Size: %-10s~CBlocks: %-10b ~
                                      IO Block: %-6o %F~%Device: ~
                                      %Hd,%Ld~CInode: %-11i Links: %-5h Device ~
                                      type: %Hr,%Lr~%Access: (%04a/%10.10A)  ~
                                      Uid: (%5u/%8U)   Gid: (%5g/%8G)~%Access: ~
                                      %x~%Modify: %y~%Change: %z~% Birth: %w"
          #\Tab #\Tab))

(defun %stat-file-format ()
  "Return the default format for any other file."
  (format nil
          "  File: %N~%  Size: %-10s~CBlocks: %-10b ~
                                      IO Block: %-6o %F~%Device: ~
                                      %Hd,%Ld~CInode: %-11i Links: %h~%Access: ~
                                      (%04a/%10.10A)  Uid: (%5u/%8U)   Gid: ~
                                      (%5g/%8G)~%Access: %x~%Modify: ~
                                      %y~%Change: %z~% Birth: %w"
          #\Tab #\Tab))

(defun %stat-one-fs (file format terse escapes-p delim dereference)
  "Print the status of the file system of FILE; return true on success."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((info (stat.api:query-statfs file)))
    (and info
         (not (stat.api:print-formatted
               (or format
                   (if terse
                       "%n %i %l %t %s %S %b %f %a %c %d"
                       (%stat-fs-format)))
               t escapes-p delim -1 file info dereference)))))

(defun %stat-format-for (info format terse)
  "Return the format to print the file of status INFO with."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((type (logand (stat.api:statx-info-mode info) stat.api:+s-ifmt+)))
    (cond (format format)
          (terse "%n %s %b %f %u %g %D %i %h %t %T %X %Y %Z %W %o")
          ((or (= type stat.api:+s-ifblk+) (= type stat.api:+s-ifchr+))
           (%stat-device-format))
          (t (%stat-file-format)))))

(defun %stat-one-file (file format terse escapes-p delim dereference cached)
  "Print the status of FILE; return true on success."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (info fd)
      (stat.api:query-statx
       file dereference (or cached :default)
       (if format (stat.api:format-to-mask format) #x7ff))
    (and info
         (not (stat.api:print-formatted
               (%stat-format-for info format terse)
               nil escapes-p delim fd file info dereference)))))

(defun stat (files &key dereference file-system format printf terse cached
                        (stream *standard-output*))
  "Display file or file system status for FILES (string or list of strings) to
STREAM. Supports -L DEREFERENCE, -f FILE-SYSTEM, -c FORMAT, --printf PRINTF,
-t TERSE, and --cached. Returns T if all files succeeded."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((stat.api:*exit-on-error* nil)
        (stat.api:*out-stream* stream)
        (escapes-p (not (null printf)))
        (chosen (or printf format))
        (delim (if printf "" (string #\Newline)))
        (ok t))
    (dolist (file (%ensure-list files))
      (unless (if file-system
                  (%stat-one-fs file chosen terse escapes-p delim dereference)
                  (%stat-one-file file chosen terse escapes-p delim
                                  dereference cached))
        (setf ok nil)))
    (stat.api:out-flush)
    ok))

(defun stdbuf (command &key input output error program-path)
  "Run COMMAND in a forked child with modified stdio buffering for
stdin/stdout/stderr (`\"0\"', `\"L\"', or integer/size string). Returns the
child exit status."
  (let* ((cmd-list (%ensure-list command))
         (in-mode (when input (stdbuf.api:parse-size (princ-to-string input))))
         (out-mode
          (when output (stdbuf.api:parse-size (princ-to-string output))))
         (err-mode (when error (stdbuf.api:parse-size (princ-to-string error))))
         (prog-path (or program-path (stdbuf.api:find-program-path "stdbuf")))
         (lib-path (stdbuf.api:locate-libstdbuf prog-path)))
    (unless cmd-list
      (error "stdbuf: missing command operand"))
    (unless lib-path
      (error "stdbuf: failed to find libstdbuf.so"))
    (%fork-and-wait
     (lambda ()
       (stdbuf.api:set-libstdbuf-options in-mode out-mode err-mode)
       (stdbuf.api:set-ld-preload lib-path)
       (let ((rc (stdbuf.api:exec-command cmd-list)))
         (sb-ext:exit :code rc :abort t))))))

(defun stty (&key all save file settings (stream *standard-output*))
  "Display or change terminal line settings on standard input (or FILE).
SETTINGS is a list of stty setting strings (e.g. '(\"sane\") or '(\"-echo\")).
Returns T."
  (let ((stty.api:*program-name* "stty")
        (stty.api:*exit-on-error* nil)
        (stty.api:*out-stream* stream)
        (dev (or file "standard input"))
        (svec
         (coerce (mapcar #'princ-to-string (%ensure-list settings)) 'vector))
        (fd 0)
        (opened-fd -1))
    (setf stty.api:*tcsetattr-options* stty.api:+tcsadrain+)
    (when (and (plusp (length svec)) (not all) (not save))
      (let ((check (stty.api:make-termios-buf)))
        (stty.api:apply-settings t dev svec check)))
    (unwind-protect
         (progn
           (when file
             (setf opened-fd (sb-posix:open file (logior sb-posix:o-rdonly
                                                         sb-posix:o-nonblock)))
             (setf fd opened-fd))
           (let ((mode (stty.api:make-termios-buf)))
             (let ((err (stty.api:read-termios fd mode)))
               (when err (error "stty: ~a: ~a" dev (sb-int:strerror err))))
             (cond
               ((or all save (zerop (length svec)))
                (stty.api:display-settings
                 (cond (save :recoverable) (all :all) (t :changed))
                 mode dev)
                (stty.api:out-flush))
               (t
                (let ((need-set (stty.api:apply-settings nil dev svec mode)))
                  (stty.api:out-flush)
                  (when need-set
                    (let ((err (stty.api:write-termios
                                fd stty.api:*tcsetattr-options* mode)))
                      (when err
                        (error "stty: ~a: ~a" dev (sb-int:strerror err))))))))))
      (when (>= opened-fd 0)
        (ignore-errors (sb-posix:close opened-fd))))
    t))

(defun tee (files &key input append ignore-interrupts output-error
                       (stream *standard-output*))
  "Copy INPUT (string, octet vector, stream, or fd 0 when NIL) to STREAM and
each file in FILES. Supports -a APPEND, -i IGNORE-INTERRUPTS, and
--output-error. Returns T on success."
  (declare (ignore ignore-interrupts))
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((file-list (%ensure-list files))
         (if-exists (if append :append :supersede))
         (ok t)
         (octets
           (cond
             ((stringp input) (consutils.common:string-bytes input))
             ((typep input '(simple-array (unsigned-byte 8) (*))) input)
             ((streamp input)
              (let ((buf (make-array 4096 :element-type '(unsigned-byte 8)
                                          :adjustable t :fill-pointer 0)))
                (loop for b = (read-byte input nil nil)
                      while b do (vector-push-extend b buf))
                buf))
             ((null input)
              (let ((fd-in (sb-sys:make-fd-stream
                            0 :input t :element-type '(unsigned-byte 8)))
                    (buf (make-array 4096 :element-type '(unsigned-byte 8)
                                          :adjustable t :fill-pointer 0)))
                (loop for b = (read-byte fd-in nil nil)
                      while b do (vector-push-extend b buf))
                buf)))))
    (when output-error
      (multiple-value-bind (mode err)
          (tee.api:match-output-error (string output-error))
        (declare (ignore mode))
        (when err (error "tee: ~a" err))))
    (when stream
      (if (subtypep (stream-element-type stream) 'character)
          (write-string (%octets-string octets) stream)
          (write-sequence octets stream)))
    (dolist (path file-list)
      (handler-case
          (with-open-file (out path :direction :output
                                    :if-exists if-exists
                                    :if-does-not-exist :create
                                    :element-type '(unsigned-byte 8))
            (write-sequence octets out))
        (error () (setf ok nil))))
    ok))

(defun test (&rest args)
  "Evaluate a POSIX test expression passed as ARGS. Returns T or NIL."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((lbracket.api:*exit-on-error* nil)
         (flat (if (and (= (length args) 1) (listp (first args)))
                   (first args)
                   args))
         (vec (map 'vector #'princ-to-string flat)))
    (lbracket.api:eval-test-args vec)))

(defun [ (&rest args)
  "Synonym for `test' requiring a trailing \"]\" token."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((lbracket.api:*exit-on-error* nil)
         (flat (if (and (= (length args) 1) (listp (first args)))
                   (first args)
                   args))
         (strs (mapcar #'princ-to-string flat)))
    (when (or (null strs) (string/= (car (last strs)) "]"))
      (error "[: missing `]'"))
    (lbracket.api:eval-test-args (coerce (butlast strs) 'vector))))

(defun timeout (duration command &key foreground kill-after preserve-status
                                      signal verbose)
  "Start COMMAND and send SIGNAL (default SIGTERM) if still running after
DURATION (seconds or duration string).

Returns the child or timeout exit status."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((dur (if (numberp duration)
                  (coerce duration 'double-float)
                  (or (timeout.api:parse-duration (princ-to-string duration))
                      (error "timeout: invalid time interval ~s" duration))))
         (ka (cond ((null kill-after) 0.0d0)
                   ((numberp kill-after) (coerce kill-after 'double-float))
                   (t (or
                       (timeout.api:parse-duration (princ-to-string kill-after))
                       (error "timeout: invalid kill-after ~s" kill-after)))))
         (sig (cond ((null signal) 15)
                    ((integerp signal) signal)
                    (t (or (timeout.api:operand-to-sig (princ-to-string signal))
                           (error "timeout: invalid signal ~s" signal)))))
         (cmd-list (%ensure-list command)))
    (unless cmd-list
      (error "timeout: missing command"))
    (%fork-and-wait
     (lambda ()
       (sb-ext:exit :code (timeout.api:run-timeout dur ka sig foreground
                                                   preserve-status verbose
                                                   cmd-list)
                    :abort t)))))

(defun true (&rest args)
  "Do nothing, successfully; always returns T."
  (declare (ignore args))
  t)

(defun tty (&key silent (fd 0) stream)
  "Return (VALUES TTY-NAME-OR-NIL TERMINAL-P). Prints TTY name (or \"not a
tty\") to STREAM when non-nil and SILENT is false."
  (let ((is-tty (tty.api:terminalp fd))
        (name (tty.api:terminal-name fd)))
    (when (and stream (not silent))
      (write-line (if is-tty (or name "unknown") "not a tty") stream))
    (values name is-tty)))

(defun uname (&key all kernel-name nodename kernel-release kernel-version
                   machine processor hardware-platform operating-system
                   labeled stream)
  "Return system identification string according to selected fields (default
:KERNEL-NAME T when no fields are given). Second return value is the alist of
(FIELD . VALUE) pairs. Writes to STREAM when non-nil."
  (let* ((fields nil))
    (when kernel-name (push :sysname fields))
    (when nodename (push :nodename fields))
    (when kernel-release (push :release fields))
    (when kernel-version (push :version fields))
    (when machine (push :machine fields))
    (when processor (push :processor fields))
    (when hardware-platform (push :hardware-platform fields))
    (when operating-system (push :operating-system fields))
    (when all
      (setf fields uname.api:+all-fields+))
    (when (null fields)
      (setf fields '(:sysname)))
    (let* ((pairs (uname.api:uname-fields (if all fields (nreverse fields))
                                          :all-p all))
           (text (with-output-to-string (s)
                   (loop for (pair . more) on pairs
                         do (write-string (cdr pair) s)
                            (when more (write-char #\Space s))))))
      (when stream
        (uname.api:output-uname (mapcar #'car pairs) :labeled labeled
                                                     :all-p all
                                                     :stream stream))
      (values text pairs))))

(defun unlink (file)
  "Remove directory entry FILE via unlink(2). Returns T."
  (unlink.api:unlink-file file)
  t)

(defun uptime (&key (utmp-file uptime.api:+utmp-file+) check-pids
                    (stream *standard-output*))
  "Report system uptime, logged-in user count, and load averages to STREAM.
Returns the exit status (0 on success)."
  (uptime.api:uptime-driver utmp-file check-pids :stream stream))

(defun users (&key (utmp-file users.api:+utmp-file+) check-pids
                   (stream *standard-output*))
  "Return a sorted list of login names of currently logged-in users and
optionally print them to STREAM."
  (multiple-value-bind (entries err)
      (users.api:read-utmp utmp-file :check-pids check-pids
                           :user-process-only t)
    (when err
      (error "users: cannot read ~a: ~a" utmp-file (sb-int:strerror err)))
    (let ((names (users.api:collect-user-names entries)))
      (when stream
        (users.api:list-entries-users entries :stream stream))
      names)))

(defun wc (files &key lines words chars bytes utf8-strict
                      (implementation :auto)
                      (threads (min 8 (wordcount.api:ncpus)))
                      (chunk-size wordcount.api:+default-chunk-size+)
                      debug stream)
  "Count lines, words, characters, and bytes in FILES (path or list, NIL for
stdin) according to GNU wc options. Defaults to lines, words, and bytes when no
count flag is given. Returns (VALUES RESULTS ANY-ERRORS-P), and prints
formatted lines to STREAM when non-nil."
  ;; Public Lisp API: accepts designators/lists/streams.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((file-list (mapcar #'princ-to-string (%ensure-list files)))
         (default-p (not (or lines words chars bytes)))
         (cl (or default-p lines))
         (cw (or default-p words))
         (cc chars)
         (cb (or default-p bytes))
         (char-mode (if utf8-strict :chars-strict (if cc :chars nil))))
    (multiple-value-bind (results any-errors)
        (wordcount.api:wc file-list
                          :count-lines cl
                          :count-words cw
                          :count-characters cc
                          :count-bytes cb
                          :char-mode char-mode
                          :implementation (or implementation :auto)
                          :number-threads threads
                          :chunk-size chunk-size
                          :debug debug
                          :close-fd (not (null (cdr file-list))))
      (when stream
        (dolist (row results)
          (let ((counts (butlast row))
                (path (car (last row))))
            (format stream "~{~d~^ ~}~@[ ~a~]~%"
                    counts (and path (plusp (length path)) path)))))
      (values results any-errors))))

(defun who (&key (utmp-file who.api:+utmp-file+)
                 all boot dead heading idle login lookup mesg process
                 runlevel short time users writable am-i
                 (stream *standard-output*))
  "Report information about currently logged-in users to STREAM, supporting GNU
who options (-a -b -d -H -u -l --lookup -T -p -r -q -t -w -m). Returns 0."
  (let* ((short-out (or short nil))
         (need-boottime (or all boot))
         (need-deadprocs (or all dead))
         (need-login (or all login))
         (need-initspawn (or all process))
         (need-clockchange (or all time))
         (need-runlevel (or all runlevel))
         (need-users (or all users (and (not boot) (not dead) (not login)
                                        (not process) (not time)
                                        (not runlevel))))
         (cfg (who.api:make-who-config
               :do-lookup (not (null lookup))
               :short-list (not (null users))
               :short-output (or short-out
                                 (and (not all) (not idle) (not heading)
                                      (not mesg) (not writable)
                                      (not boot) (not dead) (not login)
                                      (not process) (not time) (not runlevel)))
               :include-idle (not (null (or all idle)))
               :include-heading (not (null heading))
               :include-mesg (not (null (or all mesg writable)))
               :include-exit (not (null (or all dead)))
               :need-boottime need-boottime
               :need-deadprocs need-deadprocs
               :need-login need-login
               :need-initspawn need-initspawn
               :need-clockchange need-clockchange
               :need-runlevel need-runlevel
               :need-users need-users
               :my-line-only (not (null am-i))))
         (*standard-output* (or stream *standard-output*)))
    (who.api:who cfg utmp-file (or users need-deadprocs))
    0))

(defun whoami (&key stream)
  "Return the effective username of the current user, writing to STREAM if
non-nil."
  (let ((name (whoami.api:current-user-name)))
    (unless name
      (error "whoami: cannot find name for user ID ~d"
             (whoami.api:effective-uid)))
    (%emit-text name stream t)))

(defun yes (&key (operands '("y")) count (stream *standard-output*))
  "Output OPERANDS (default \"y\") repeatedly (COUNT times when COUNT is given,
otherwise indefinitely) to STREAM."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((list (if operands (mapcar #'princ-to-string (%ensure-list operands))
                   '("y")))
         (line (concatenate 'string
                            (with-output-to-string (s)
                              (loop for (item . more) on list
                                    do (write-string item s)
                                       (when more (write-char #\Space s))))
                            (string #\Newline))))
    (cond
      (count
       (dotimes (_ count t)
         (write-string line stream)))
      ((and (null count) stream)
       (loop (write-string line stream)))
      (t
       (yes.api:write-forever (yes.api:build-yes-pattern list))))))

;;; shellutils.cl ends here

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


;;; Internal helpers

(defun %ensure-list (x)
  (cond ((null x) nil)
        ((listp x) x)
        (t (list x))))

(defun %operands (args)
  "Return ARGS, or the list that is all of them."
  (declare (type list args))
  (if (and (= (length args) 1) (listp (first args)))
      (first args)
      args))

(defun %quoting-style (program style matcher)
  "Return the quoting style STYLE asks for, NIL for none.

MATCHER looks up the name of a style for PROGRAM."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((found
          (cond
            ((null style) nil)
            ((keywordp style) style)
            (t (multiple-value-bind (found problem)
                   (funcall matcher (string style))
                 (when problem
                   (error "~a: ~a" program problem))
                 found)))))
    (if (eq found :literal) nil found)))

(defun %emit-text (text stream &optional newline)
  (when stream
    (write-string text stream)
    (when newline
      (write-char (if (eq newline :zero) #\Nul #\Newline) stream)))
  text)


;;; Utilities (A-Z + [)

(defun arch (&key stream)
  "Report machine hardware architecture name (equivalent to `uname -m').
If STREAM is non-nil, write the result followed by a newline to STREAM."
  (multiple-value-bind (machine err) (arch.api:machine-architecture)
    (when err
      (error "arch: uname failed (~a)" (strerror err)))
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
  (call-with-output-fd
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
                        :wrap wrap :out-fd fd :error-stream error-stream))
   (list infile)))

(defun base64 (infile &key decode ignore-garbage (wrap 76)
                           (stream *standard-output*)
                        (error-stream *error-output*))
  "Base64 encode or decode INFILE (path or \"-\") to STREAM. Returns 0 or 1."
  (call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:base64 (or infile "-")
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))
   (list infile)))

(defun base32 (infile &key decode ignore-garbage (wrap 76)
                           (stream *standard-output*)
                        (error-stream *error-output*))
  "Base32 encode or decode INFILE (path or \"-\") to STREAM. Returns 0 or 1."
  (call-with-output-fd
   stream
   (lambda (fd)
     (basenc.api:base32 (or infile "-")
                        :decode decode :ignore-garbage ignore-garbage
                        :wrap wrap :out-fd fd :error-stream error-stream))
   (list infile)))

(defun cat (files &key number number-nonblank nonblank squeeze squeeze-blank
                       show-ends ends show-nonprinting vmode show-tabs tabs
                       show-all all implementation threads
                       (chunk-size cat.api:+default-chunk-size+)
                       (stream *standard-output*))
  "Concatenate FILES to STREAM according to GNU cat options, using cat's
zero-copy/streaming/parallel SIMD path. Returns exit status (0 or 1)."
  (call-with-output-fd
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
                  :out-fd fd))
   (%ensure-list files)))

(defun chroot (newroot &key command userspec groups skip-chdir program-path)
  "Run COMMAND (default \"$SHELL -i\") with root directory set to NEWROOT
in a child process. USERSPEC specifies USER[:GROUP], GROUPS specifies
comma-separated supplementary groups, and SKIP-CHDIR skips `chdir(\"/\")'
when NEWROOT is `/'. Returns the child exit status."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((conslib.common:*program-name* "chroot"))
    (multiple-value-bind (status code)
        (chroot.api:spawn-chroot newroot
                                 :command (%ensure-list command)
                                 :userspec userspec
                                 :groups groups
                                 :skip-chdir skip-chdir
                                 :program-path program-path
                                 :wait t)
      (or status code))))

(defun %cut-octets (value utf8-p)
  "Convert a delimiter designator (string, char, or octet vector) to a
simple octet vector."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((typep value '(simple-array (unsigned-byte 8) (*))) value)
    ((typep value '(array (unsigned-byte 8) (*)))
     (make-array (length value) :element-type '(unsigned-byte 8)
                                :initial-contents value))
    ((or (characterp value) (stringp value))
     (let ((s (if (characterp value) (string value) value)))
       (if utf8-p
           (conslib.common:to-octets s)
           (conslib.common:string-bytes s))))
    (t (error "cut: invalid delimiter designator ~s" value))))

(defun %cut-whitespace-mode (whitespace)
  "Normalize WHITESPACE option to NIL, :UNTRIMMED, or :TRIMMED."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((null whitespace) nil)
    ((or (eq whitespace t) (eq whitespace :untrimmed)) :untrimmed)
    ((eq whitespace :trimmed) :trimmed)
    ((and (stringp whitespace) (string-equal whitespace "trimmed")) :trimmed)
    (t (error "cut: invalid whitespace mode ~s (expected NIL, T, ~
               :UNTRIMMED, or :TRIMMED)"
              whitespace))))

(defun %cut-mode (bytes chars fields)
  "Return :BYTES, :CHARS or :FIELDS, for the one list that is given."
  (let ((count (+ (if bytes 1 0) (if chars 1 0) (if fields 1 0))))
    (cond
      ((zerop count)
       (error "cut: you must specify a list of bytes, characters, or fields"))
      ((> count 1) (error "cut: only one list may be specified"))
      (bytes :bytes)
      (chars :chars)
      (t :fields))))

(defun %cut-or-nul (octets)
  "Return OCTETS, or one NUL byte if they are empty."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (if (zerop (length octets))
      (make-array 1 :element-type '(unsigned-byte 8) :initial-element 0)
      octets))

(defun %cut-delimiter (delimiter utf8-p)
  "Return the bytes of the input DELIMITER, or NIL if none is given."
  ;; Public Lisp API: the delimiter is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when delimiter
    (let ((octets (%cut-octets delimiter utf8-p)))
      (unless (cut.api:single-char-bytes-p octets utf8-p)
        (error "cut: the delimiter must be a single character"))
      (%cut-or-nul octets))))

(defun %cut-out-delimiter (output-delimiter utf8-p fields-p delim-bytes delim)
  "Return the bytes to write between the selected parts, or NIL for none.
Without OUTPUT-DELIMITER, fields are separated by the input delimiter, which is
DELIM-BYTES if it is longer than one byte, and DELIM otherwise."
  ;; Public Lisp API: the delimiter is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    (output-delimiter (%cut-or-nul (%cut-octets output-delimiter utf8-p)))
    (fields-p (or delim-bytes
                  (make-array 1 :element-type '(unsigned-byte 8)
                                :initial-element delim)))))

(defun %cut-check-options (delimiter-p whitespace-p fields-p only-delimited)
  "Signal an error if the options about delimiters do not go together."
  (when (and delimiter-p whitespace-p)
    (error "cut: delimiter and whitespace are mutually exclusive"))
  (when (and (or delimiter-p whitespace-p) (not fields-p))
    (error
     "cut: an input delimiter makes sense only when operating on fields"))
  (when (and only-delimited (not fields-p))
    (error "cut: only-delimited makes sense only when operating on fields")))

(defun %cut-ranges (list-spec fields-p out-delim complement)
  "Return the ranges that LIST-SPEC selects."
  ;; Public Lisp API: the list is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((ranges (handler-case
                    (cut.api:parse-range-list
                     (conslib.common:cstr (princ-to-string list-spec))
                     fields-p (null out-delim))
                  (cut.api:list-error (e)
                    (error "cut: ~a" (cut.api:list-error-text e))))))
    (if complement (cut.api:complement-ranges ranges) ranges)))

(defun %cut-merge-p (fields-p ws-mode delim-bytes delim out-delim)
  "Return true if the output delimiter is the same as the input delimiter."
  (declare (type (or null (simple-array (unsigned-byte 8) (*)))
                 delim-bytes out-delim)
           (type (unsigned-byte 8) delim))
  (and fields-p
       (null ws-mode)
       (if delim-bytes
           (equalp out-delim delim-bytes)
           (and (= (length out-delim) 1)
                (= (aref out-delim 0) delim)))))

(defun %cut-scanner (fields-p ws-mode delim-bytes delim line-delim utf8-p)
  "Return the SIMD tier to scan with, or NIL if it cannot be used."
  (declare (type (or null (simple-array (unsigned-byte 8) (*))) delim-bytes)
           (type (unsigned-byte 8) delim line-delim))
  (and (null delim-bytes)
       (or (not fields-p)
           ws-mode
           (and (/= delim line-delim)
                (or (not utf8-p) (< delim 128))))
       (cut.api:simd-tier)))

(defun %cut-build-plan (bytes chars fields delimiter output-delimiter
                        only-delimited complement zero whitespace no-partial
                        &key (utf8 (conslib.common:utf8-locale-p)))
  "Build a CUT.API:CUT-PLAN from keyword options, signaling ERROR on invalid
combinations or range lists."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((mode (%cut-mode bytes chars fields))
         (fields-p (eq mode :fields))
         (utf8-p (not (null utf8)))
         (ws-mode (%cut-whitespace-mode whitespace))
         (delim-vec (%cut-delimiter delimiter utf8-p))
         (delim-bytes (and delim-vec (> (length delim-vec) 1) delim-vec))
         (delim (cond (delim-bytes 0)
                      (delim-vec (aref delim-vec 0))
                      (t 9)))
         (line-delim (if zero 0 10))
         (out-delim (%cut-out-delimiter output-delimiter utf8-p fields-p
                                        delim-bytes delim)))
    (%cut-check-options delim-vec ws-mode fields-p only-delimited)
    (cut.api:make-cut-plan
     :ranges (%cut-ranges (or bytes chars fields) fields-p out-delim
                          complement)
     :fields-p fields-p
     :chars-p (and utf8-p (eq mode :chars))
     :no-partial (and utf8-p (eq mode :bytes) (not (null no-partial)))
     :utf8 utf8-p
     :delim delim
     :delim-bytes delim-bytes
     :out-delim out-delim
     :suppress (not (null only-delimited))
     :line-delim line-delim
     :whitespace ws-mode
     :merge (%cut-merge-p fields-p ws-mode delim-bytes delim out-delim)
     :scanner (%cut-scanner fields-p ws-mode delim-bytes delim line-delim
                            utf8-p))))

(defun cut (files &key bytes chars fields delimiter output-delimiter
                       only-delimited complement zero whitespace
                       no-partial threads (stream *standard-output*))
  "Select bytes, characters, or fields from each line of FILES (a path, list of
paths, or NIL / \"-\" for stdin) and write to STREAM. Returns exit status (0 or
1). Signals ERROR on invalid options or range lists.

Specify exactly one of :BYTES, :CHARS, or :FIELDS (e.g. \"2,4\", \"1-3\").
:WHITESPACE may be NIL, T / :UNTRIMMED, or :TRIMMED (GNU -w / -w=trimmed).
Uses cut's streaming SIMD/SWAR/parallel engine."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((plan (%cut-build-plan bytes chars fields delimiter output-delimiter
                               only-delimited complement zero whitespace
                               no-partial))
        (file-list (or (%ensure-list files) '("-"))))
    (call-with-output-fd
     stream
     (lambda (out-fd)
       (cut.api:with-outbuf (out out-fd)
         (let ((ok t))
           (dolist (item file-list)
             (let* ((name (if (pathnamep item)
                              (namestring item)
                              (string item)))
                    (fd (if (string= name "-")
                            0
                            (handler-case
                                (sb-posix:open name sb-posix:o-rdonly)
                              (sb-posix:syscall-error (e)
                                (cut.api:outbuf-flush out)
                                (format *error-output* "cut: ~a: ~a~%"
                                        name
                                        (strerror (sb-posix:syscall-errno e)))
                                (setf ok nil)
                                nil)))))
               (when fd
                 (unwind-protect
                      (let ((errno (cut.api:cut-fd plan fd out
                                                   :threads threads)))
                        (when errno
                          (cut.api:outbuf-flush out)
                          (format *error-output* "cut: ~a: ~a~%"
                                  name (strerror errno))
                          (setf ok nil)))
                   (unless (zerop fd)
                     (sb-posix:close fd))))))
           (let ((werr (cut.api:outbuf-flush out)))
             (when werr
               (format *error-output* "cut: write error: ~a~%" (strerror werr))
               (setf ok nil)))
           (if ok 0 1))))
     file-list)))

(defun cut-string (input &key bytes chars fields delimiter output-delimiter
                              only-delimited complement zero whitespace
                              no-partial (utf8 (conslib.common:utf8-locale-p)))
  "Cut bytes, characters, or fields from in-memory string or octet vector INPUT
using cut's SIMD/SWAR engine (no temporary files or FDs). Returns a string when
INPUT is a string, or a (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)) when INPUT is an
octet vector.

Specify exactly one of :BYTES, :CHARS, or :FIELDS (e.g. \"2,4\", \"1-3\").
:WHITESPACE may be NIL, T / :UNTRIMMED, or :TRIMMED (GNU -w / -w=trimmed)."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((plan (%cut-build-plan bytes chars fields delimiter output-delimiter
                                only-delimited complement zero whitespace
                                no-partial :utf8 utf8))
         (octets (etypecase input
                   ((simple-array (unsigned-byte 8) (*)) input)
                   ((vector (unsigned-byte 8))
                    (make-array (length input) :element-type '(unsigned-byte 8)
                                               :initial-contents input))
                   (string
                    (if utf8
                        (conslib.common:to-octets input)
                        (conslib.common:string-bytes input)))))
         (result (cut.api:cut-octets plan octets)))
    (if (stringp input)
        (%decode result (if utf8 :utf-8 :latin-1))
        result)))

(defun %date-spec (name specs)
  "Return the format that NAME, a string or symbol, stands for in SPECS."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (cdr (assoc (string name) specs :test #'string-equal))
      (error "date: invalid format name ~s" name)))

(defun %date-resolve-format (format iso-8601 rfc-email rfc-3339 resolution)
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    (format format)
    (rfc-email date.api:*rfc-email-format*)
    (iso-8601 (%date-spec (if (eq iso-8601 t) :date iso-8601)
                          date.api:*iso-specs*))
    (rfc-3339 (%date-spec rfc-3339 date.api:*rfc-3339-specs*))
    (resolution "%s.%N")
    (t (date.api:default-date-format))))

(defun %date-of-lines (file tz emit)
  "Call EMIT with the seconds and nanoseconds of each date line of FILE, where
\"-\" is standard input, read in the time zone TZ.  Return the list of what EMIT
returns."
  (declare (type function emit))
  (let* ((stdin-p (equal file "-"))
         (in (if stdin-p
                 *standard-input*
                 (open file :direction :input :external-format :utf-8))))
    (unwind-protect
         (loop for line = (read-line in nil nil)
               while line
               collect (multiple-value-bind (s ns valid)
                           (date.api:parse-datetime line tz)
                         (unless valid
                           (error "date: invalid date ~s" line))
                         (funcall emit s ns)))
      (unless stdin-p (close in)))))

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
               (let ((txt (or (date.api:format-date fmt sec nsec
                                                    eff-tz use-c)
                              "")))
                 (%emit-text txt stream t))))
      (cond
        (file
         (%date-of-lines file eff-tz #'emit-ts))
        (reference
         (multiple-value-bind (s ns err) (date.api:file-mtime reference)
           (when err
             (error "date: ~a: ~a" reference (strerror err)))
           (emit-ts s ns)))
        (resolution
         (multiple-value-bind (s ns) (date.api:time-resolution)
           (emit-ts s ns)))
        ((or date set)
         (let ((ds (or set date)))
           (multiple-value-bind (s ns valid)
               (date.api:parse-datetime ds eff-tz)
             (unless valid
               (error "date: invalid date ~s" ds))
             (when set
               (let ((err (date.api:set-system-time s ns)))
                 (when err
                   (error "date: cannot set date: ~a" (strerror err)))))
             (emit-ts s ns))))
        (t
         (multiple-value-bind (s ns) (date.api:current-time)
           (emit-ts s ns)))))))

(defun dirname (names &key zero quote stream)
  "Strip the last non-slash component and trailing slashes from NAMES.
Returns a string when NAMES is a string or pathname, or a list of strings when
NAMES is a list. If STREAM is non-nil, writes formatted output to STREAM."
  (if (or (stringp names) (pathnamep names))
      (let ((name (if (pathnamep names) (namestring names) names)))
        (if stream
            (dirname.api:output-dirname name :zero zero :quote quote
                                        :stream stream)
            (dirname.api:dirname name)))
      (let* ((list (mapcar (lambda (n) (if (pathnamep n) (namestring n) n))
                           names))
             (results (mapcar #'dirname.api:dirname list)))
        (when stream
          (dirname.api:dirname-batch list :zero zero :quote quote
                                     :stream stream))
        results)))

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
        :excludes (%ensure-list exclude)
        :files0-from files0-from
        :files (%ensure-list files)))))))

(defun %echo-escapes (text)
  "Return TEXT with its escapes interpreted, and true if \\c ended it."
  ;; Public Lisp API: the string is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((format (%text-format text))
         (out (make-array 64 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0))
         (stop (echo.api:interpret-escapes (%encode text format) out)))
    (values (%decode (coerce out '(simple-array (unsigned-byte 8) (*)))
                     format)
            stop)))

(defun echo (args &key no-newline escapes (stream *standard-output*))
  "Output ARGS separated by spaces and followed by a newline unless NO-NEWLINE
is true. If ESCAPES is true, backslash escapes (and \\c truncation) are
interpreted. Writes to STREAM if non-nil and returns the emitted string."
  ;; Public Lisp API: arguments are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((joined (format nil "~{~a~^ ~}" (%ensure-list args))))
    (multiple-value-bind (result stop)
        (if escapes (%echo-escapes joined) (values joined nil))
      (let ((final (if (or no-newline stop)
                       result
                       (concatenate 'string result (string #\Newline)))))
        (when stream
          (write-string final stream))
        final))))

(defun %env-start (ignore-environment env0-from base)
  "Return the environment ENV starts from."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ((and ignore-environment env0-from)
     (env.api:read-env0-file env0-from))
    (ignore-environment nil)
    (env0-from
     (let ((current (copy-list base))
           ;; Entries without `=' not yet appended, last first.
           (bare nil))
       (dolist (e (env.api:read-env0-file env0-from))
         (if (find #\= e)
             (setf current (env.api:env-vector-set
                            (nconc current (nreverse (shiftf bare nil))) e))
             (push e bare)))
       (nconc current (nreverse bare))))
    (t (copy-list base))))

(defun %env-print (environment style null stream)
  "Write ENVIRONMENT to STREAM, if any, quoted in STYLE."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when stream
    (let ((end (if null #\Nul #\Newline)))
      (dolist (entry environment)
        (write-string (if style
                          (%quoted-text
                           entry (lambda (octets)
                                   (env.api:format-entry octets style)))
                          entry)
                      stream)
        (write-char end stream)))))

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
      (cond
        ((null command)
         (when list-signal-handling
           (env.api:list-signal-handling))
         (%env-print environment (%quoting-style
                                  "env" quoting-style
                                  #'env.api:match-quoting-style) null
                     stream)
         environment)
        (t
         ;; Parsed here, so that a bad signal is the caller's error.
         (multiple-value-bind (dfl-mask ign-mask blk-mask)
             (env.api:env-signals->masks default-signal ignore-signal
                                         block-signal)
           (let ((conslib.common:*program-name* "env"))
             (multiple-value-bind (status code)
                 (env.api:spawn-env command
                                    :environment environment
                                    :argv0 argv0
                                    :chdir chdir
                                    :default-signals dfl-mask
                                    :ignore-signals ign-mask
                                    :block-signals blk-mask
                                    :list-signal-handling list-signal-handling
                                    :wait t)
               (or status code)))))))))

(defun expr (&rest tokens)
  "Evaluate an expression given as TOKENS (atoms are coerced to strings; a
single list argument is also accepted). Returns an integer or string."
  (let* ((conslib.common:*program-name* "expr")
         (expr.api:*exit-on-error* nil)
         (strs (mapcar #'princ-to-string (%operands tokens)))
         (val (expr.api:evaluate-expr strs)))
    (ecase (expr.api:expr-value-type val)
      (:int (expr.api:expr-value-int val))
      (:str (expr.api:expr-value-str val)))))

(defun %expand-factors (factor-alist)
  (loop for (p . e) in factor-alist
        nconc (make-list e :initial-element p)))

(defun %words (line)
  "Return the parts of LINE that blanks separate."
  (declare (type string line))
  ;; The positions are of a string of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (flet ((blankp (c) (member c '(#\Space #\Tab #\Return))))
    (loop for start = (position-if-not #'blankp line)
            then (and end (position-if-not #'blankp line :start end))
          for end = (and start (position-if #'blankp line :start start))
          while start
          collect (subseq line start end))))

(defun factor (numbers &key exponents debug (stream *standard-output*))
  "Factorize integer(s) NUMBERS into prime factors.
If NUMBERS is a single integer or string, returns the flat list of prime
factors (or an alist ((prime . exponent) ...) when EXPONENTS is true). If
NUMBERS is a list, returns a list of factorizations. If NUMBERS is NIL, reads
numbers separated by blanks or newlines from *STANDARD-INPUT*. Writes
formatted lines to STREAM when non-nil."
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
                           (or (factor.api:parse-positive-integer
                                (princ-to-string x))
                               (error "factor: ~s is not a valid positive ~
                                       integer" x))))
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
         (loop for line = (read-line *standard-input* nil nil)
               while line
               nconc (mapcar #'factor-one (%words line))))))))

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
  (flet ((for-user (username)
           (multiple-value-bind (rgid egid)
               (if username
                   (multiple-value-bind (uid gid)
                       (groups.api:lookup-user username)
                     (unless uid
                       (error "groups: ~s: no such user" username))
                     (values gid gid))
                   (values (sb-posix:getgid) (sb-posix:getegid)))
             (let ((gids (groups.api:group-ids username rgid egid)))
               (when (eq gids :error)
                 (error "groups: failed to get groups"))
               (mapcar #'groups.api:group-label gids)))))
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

;;; head

(defun %head-one (name fd out count delim elide)
  "Copy the asked-for part of FD to OUT.  Returns true unless it failed."
  (multiple-value-bind (kind errno)
      (head.api:head-fd fd out count delim elide)
    (when kind
      (format *error-output* "head: ~a: ~a~%" name (strerror errno)))
    (not kind)))

(defun %head-file (item out header count delim elide)
  "Open ITEM and copy its part to OUT, after HEADER if there is one.  Returns
true unless it failed."
  ;; ITEM is whatever the caller passed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((name (if (pathnamep item) (namestring item) (string item)))
         (fd (if (string= name "-")
                 0
                 (handler-case (sb-posix:open name sb-posix:o-rdonly)
                   (sb-posix:syscall-error (e)
                     (format *error-output* "head: ~a: ~a~%" name
                             (strerror (sb-posix:syscall-errno e)))
                     (return-from %head-file nil))))))
    (unwind-protect
         (progn
           (when header
             (conslib.common:write-string-fd
              out (format nil "~a==> ~a <==~%" header
                          (conslib.common:quote-name
                           (if (eql fd 0) "standard input" name)))))
           (%head-one name fd out count delim elide))
      (unless (eql fd 0)
        (sb-posix:close fd)))))

(defun head (files &key lines bytes quiet verbose zero-terminated
                        (stream *standard-output*))
  "Write the first part of FILES to STREAM and return the exit status, 0 or 1.

FILES           is a path, a list of paths, or NIL or \"-\" for standard input.
LINES           is how many lines to write, 10 if neither it nor BYTES is given.
BYTES           is how many bytes to write instead.
QUIET           means to write no headers and VERBOSE to always write them.
ZERO-TERMINATED means that lines end in NUL.

A negative LINES or BYTES writes all but the last that many."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((items (or (%ensure-list files) '("-")))
         (number (or bytes lines 10))
         (delim (and (not bytes) (if zero-terminated 0 10)))
         (headers (or verbose (and (not quiet) (rest items))))
         (status 0))
    (call-with-output-fd
     stream
     (lambda (out)
       (loop for item in items
             for header = (and headers "") then (and headers (string #\Newline))
             unless (%head-file item out header
                                (min (abs number) most-positive-fixnum)
                                delim (minusp number))
               do (setf status 1))
       status))))

;;; id

;; Public Lisp API: ids, names and streams are whatever callers and the system
;; give, so the notes about generic arguments are muffled.
(defun %id-numbers (username)
  "Return the real and effective user and group IDs of USERNAME or of us.  Also
return the name whose groups should be looked up."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if username
      (multiple-value-bind (uid gid name) (id.api:lookup-user-spec username)
        (unless name
          (error "id: ~s: no such user" username))
        (values uid uid gid gid name))
      (values (sb-posix:getuid) (sb-posix:geteuid)
              (sb-posix:getgid) (sb-posix:getegid) nil)))

(defun %id-gids (name egid rgid)
  "Return the group IDs of the user NAME, or of us when NAME is NIL.  The real
and effective group IDs come first."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((extra (if name
                   (id.api:user-groups name rgid)
                   (id.api:process-groups egid))))
    (when (eq extra :error)
      (error "id: failed to get groups"))
    (conslib.common:order-group-ids rgid egid extra)))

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
  (multiple-value-bind (ruid euid rgid egid name) (%id-numbers username)
    (let* ((user (id.api:user-name ruid))
           (group (id.api:group-name rgid))
           (gids (%id-gids name egid rgid)))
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
        (multiple-value-bind (ruid euid rgid egid login) (%id-numbers username)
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
             (let ((gids (%id-gids login egid rgid)))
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
  (let ((errno (link.api:link-file file1 file2)))
    (when errno
      (error "link: cannot create link ~a to ~a: ~a"
             file2 file1 (strerror errno))))
  t)

(defun logname (&key stream)
  "Return the current user's login name (via getlogin())."
  (let ((name (logname.api:login-name)))
    (unless name
      (error "logname: no login name"))
    (%emit-text name stream t)))

(defun nice (&key command adjustment)
  "Get current scheduling niceness (when COMMAND is NIL), or spawn COMMAND in
a child process with niceness adjusted by ADJUSTMENT (default 10)."
  (let ((cmd-list (%ensure-list command)))
    (when (null cmd-list)
      (multiple-value-bind (prio err) (nice.api:get-niceness)
        (when err
          (error "nice: cannot get niceness: ~a" (strerror err)))
        (return-from nice prio)))
    (let ((adj (cond ((null adjustment) 10)
                     ((integerp adjustment) adjustment)
                     (t (or (nice.api:parse-adjustment
                             (princ-to-string adjustment))
                            (error "nice: invalid adjustment ~s"
                                   adjustment))))))
      (let ((conslib.common:*program-name* "nice"))
        (multiple-value-bind (status code)
            (nice.api:spawn-nice cmd-list :adjustment adj :wait t)
          (or status code))))))

(defun nohup (command &optional home-dir)
  "Spawn COMMAND in a child immune to SIGHUP, redirecting TTY stdout/stderr
to nohup.out (or HOME-DIR/nohup.out) and TTY stdin from /dev/null. Returns the
child exit status."
  (let ((cmd-list (%ensure-list command)))
    (unless cmd-list
      (error "nohup: missing operand"))
    (let ((conslib.common:*program-name* "nohup"))
      (multiple-value-bind (status code)
          (nohup.api:spawn-nohup cmd-list :home-dir home-dir :wait t)
        (or status code)))))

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
  (let ((conslib.common:*program-name* "pathchk")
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
         (*standard-output* (or stream (make-broadcast-stream))))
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
  (let ((qs (%quoting-style "printenv" quoting-style
                            #'printenv.api:match-quoting-style))
        (term (if null #\Nul #\Newline)))
    (flet ((emit-entry (str)
             (when stream
               (write-string (if qs
                                 (%quoted-text
                                  str (lambda (octets)
                                        (printenv.api:format-entry octets qs)))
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

(defun %printf-stream (arguments)
  "ARGUMENTS may end with :STREAM and a stream.  Return that stream and the
arguments before it."
  (declare (type list arguments))
  ;; The arguments are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((n (length arguments)))
    (if (and (>= n 2)
             (eq (nth (- n 2) arguments) :stream)
             (typep (car (last arguments)) '(or null stream)))
        (values (car (last arguments)) (butlast arguments 2))
        (values *standard-output* arguments))))

(defun printf (format-string &rest arguments)
  "Format and print ARGUMENTS according to C/POSIX printf FORMAT-STRING.
ARGUMENTS may end in :STREAM and a stream to write to in place of
*STANDARD-OUTPUT*, or NIL to write nowhere. Returns the formatted string."
  ;; Public Lisp API: arguments are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (stream arguments) (%printf-stream arguments)
    (let* ((strings (mapcar #'princ-to-string arguments))
           (format (apply #'%text-format format-string strings)))
      (flet ((as-name (string)
               ;; Where names are bytes, give wider text to printf as UTF-8.
               (if (eq format (conslib.common:name-external-format))
                   string
                   (%decode (%encode string format) :latin-1))))
        (let* ((bytes (with-output-to-string (out)
                        (let ((printf.api:*out-stream* out))
                          (printf.api:run (as-name format-string)
                                          (mapcar #'as-name strings)))))
               ;; a stream of characters has taken wide text already decoded
               (text (if (some (lambda (char) (> (char-code char) 255)) bytes)
                         bytes
                         (%decode (conslib.common:string-bytes bytes)
                                  format))))
          (when stream
            (write-string text stream))
          text)))))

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
        (qs (%quoting-style "readlink" quoting-style
                            #'readlink.api:match-quoting-style))
        (single-p (stringp files)))
    (labels ((resolve-one (file emit-term)
               (multiple-value-bind (val err)
                   (if mode
                       (readlink.api:canonicalize-path file mode)
                       (readlink.api:read-symlink file))
                 (when err
                   (error "readlink: ~a: ~a" file (strerror err)))
                 (when stream
                   (write-string
                  (if qs
                      (%quoted-text
                       val (lambda (octets)
                             (readlink.api:quote-string octets qs)))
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
                 (strerror err)))
        (return-from runcon ctx)))
    (let ((cmd-list (%ensure-list command)))
      (unless cmd-list
        (error "runcon: no command specified"))
      (let ((conslib.common:*program-name* "runcon"))
        (multiple-value-bind (status code)
            (runcon.api:spawn-runcon cmd-list
                                     :role role
                                     :type type
                                     :user user
                                     :range range
                                     :compute compute
                                     :context context
                                     :wait t)
          (or status code))))))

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
                (= (length separator) 1)
                (< (char-code (char separator 0)) 128))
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
        (error "sleep: cannot read realtime clock: ~a" (strerror err))))
    t))

(defun %stat-one-fs (file format escapes-p delim dereference)
  "Print the status of the file system of FILE; return true on success."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((info (stat.api:query-statfs file)))
    (and info
         (not (stat.api:print-formatted
               format t escapes-p delim file info dereference)))))

(defun %stat-one-file (file formats mask escapes-p delim dereference cached)
  "Print the status of FILE; return true on success.

FORMATS is a cons of the format for most files and the one for devices."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((info (stat.api:query-statx file dereference (or cached :default)
                                    mask)))
    (and info
         (let ((type (stat.api:mode-type (stat.api:statx-info-mode info))))
           (not (stat.api:print-formatted
                 (if (or (= type stat.api:+s-ifblk+)
                         (= type stat.api:+s-ifchr+))
                     (cdr formats)
                     (car formats))
                 nil escapes-p delim file info dereference))))))

(defun stat (files &key dereference file-system format printf terse cached
                        (stream *standard-output*))
  "Display file or file system status for FILES (string or list of strings) to
STREAM. Supports -L DEREFERENCE, -f FILE-SYSTEM, -c FORMAT, --printf PRINTF,
-t TERSE, and --cached. Returns T if all files succeeded."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((stat.api:*exit-on-error* nil)
        (stat.api:*out-stream* stream)
        (chosen (or printf format))
        ;; The default formats end their own lines.
        (delim (if (and format (not printf)) (string #\Newline) ""))
        (ok t))
    (stat.api:with-run-caches
      (let* ((plain (or chosen
                        (stat.api:default-format file-system terse nil)))
             (formats (cons plain
                            (or chosen
                                (stat.api:default-format
                                 file-system terse t))))
             (mask (stat.api:format-to-mask plain)))
        (dolist (file (%ensure-list files))
          (unless (if file-system
                      (%stat-one-fs file plain (not (null printf)) delim
                                    dereference)
                      (%stat-one-file file formats mask (not (null printf))
                                      delim dereference cached))
            (setf ok nil)))))
    (stat.api:out-flush)
    ok))

(defun %stdbuf-mode (stream value)
  "Return the buffering mode that VALUE asks for on STREAM, or NIL when VALUE
is NIL."
  ;; Public Lisp API: the value is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when value
    (multiple-value-bind (mode problem)
        (stdbuf.api:parse-mode stream (princ-to-string value))
      (when problem
        (error "stdbuf: ~a for ~(~a~): ~s"
               (case problem
                 (:line-buffered-input "line buffering is meaningless")
                 (:overflow "size too large")
                 (t "invalid mode"))
               stream value))
      mode)))

(defun stdbuf (command &key input output error program-path)
  "Run COMMAND cleanly in a child process with modified stdio buffering for
stdin/stdout/stderr (`\"0\"', `\"L\"', or integer/size string). Returns the
child exit status."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((cmd-list (%ensure-list command))
         (modes (list (%stdbuf-mode :input input)
                      (%stdbuf-mode :output output)
                      (%stdbuf-mode :error error)))
         (prog-path (or program-path (stdbuf.api:find-program-path "stdbuf")))
         (lib-path (stdbuf.api:locate-libstdbuf prog-path)))
    (unless cmd-list
      (error "stdbuf: missing command operand"))
    (unless (some #'identity modes)
      (error "stdbuf: you must specify a buffering mode option"))
    (unless lib-path
      (error "stdbuf: failed to find libstdbuf.so"))
    (let ((conslib.common:*program-name* "stdbuf"))
      (multiple-value-bind (status code)
          (stdbuf.api:spawn-stdbuf cmd-list
                                   :input (first modes)
                                   :output (second modes)
                                   :error (third modes)
                                   :lib-path lib-path
                                   :wait t)
        (or status code)))))

(defun %stty-check (errno device)
  "Signal an error about DEVICE if ERRNO is one."
  ;; Public Lisp API: the device is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when errno
    (error "stty: ~a: ~a" device (strerror errno))))

(defun %stty-change (fd mode settings device)
  "Apply SETTINGS to the terminal on FD, whose settings are MODE."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((need-set (stty.api:apply-settings nil device settings mode)))
    (stty.api:out-flush)
    (when need-set
      (%stty-check (stty.api:write-termios fd stty.api:*tcsetattr-options*
                                           mode)
                   device)
      (let ((taken (stty.api:make-termios-buf)))
        (%stty-check (stty.api:read-termios fd taken) device)
        (unless (stty.api:eq-mode mode taken)
          (error "stty: ~a: unable to perform all requested operations"
                 device))))))

(defun stty (&key all save file settings (stream *standard-output*))
  "Display or change terminal line settings on standard input (or FILE).
SETTINGS is a list of stty setting strings (e.g. '(\"sane\") or '(\"-echo\")).
Returns T."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((stty.api:*program-name* "stty")
        (stty.api:*exit-on-error* nil)
        (stty.api:*out-stream* stream)
        (stty.api:*tcsetattr-options* stty.api:+tcsadrain+)
        (stty.api:*device-fd* 0)
        (device (or file "standard input"))
        (svec
         (coerce (mapcar #'princ-to-string (%ensure-list settings)) 'vector))
        (opened-fd -1))
    (when (and (plusp (length svec)) (not all) (not save))
      (stty.api:apply-settings t device svec (stty.api:make-termios-buf)))
    (unwind-protect
         (progn
           (when file
             (setf opened-fd (sb-posix:open file (logior sb-posix:o-rdonly
                                                         sb-posix:o-nonblock))
                   stty.api:*device-fd* opened-fd))
           (let ((fd stty.api:*device-fd*)
                 (mode (stty.api:make-termios-buf)))
             (%stty-check (stty.api:read-termios fd mode) device)
             (cond
               ((or all save (zerop (length svec)))
                (stty.api:display-settings
                 (cond (save :recoverable) (all :all) (t :changed))
                 mode device)
                (stty.api:out-flush))
               (t (%stty-change fd mode svec device)))))
      (when (>= opened-fd 0)
        (ignore-errors (sb-posix:close opened-fd))))
    t))

(defun %tee-once (octets)
  "Return a source that gives the bytes of OCTETS."
  ;; The vector and its end are returned boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((rest octets))
    (lambda ()
      (when rest
        (values (shiftf rest nil) (length octets))))))

(defun %tee-source (input)
  "Return a function that gives the bytes of INPUT a piece at a time.  Each
call returns a vector and how much of it to use, or NIL when there are no
more."
  ;; Public Lisp API: the input is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (etypecase input
    (null (%tee-fd-source 0))
    (string (%tee-once (%encode input (%text-format input))))
    (vector (%tee-once (coerce input '(simple-array (unsigned-byte 8) (*)))))
    (stream
     (if (subtypep (stream-element-type input) 'integer)
         (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
           (lambda ()
             (let ((n (read-sequence buffer input)))
               (when (plusp n)
                 (values buffer n)))))
         (let ((text (make-string 16384)))
           (lambda ()
             (let ((n (read-sequence text input)))
               (when (plusp n)
                 (let* ((part (subseq text 0 n))
                        (octets (%encode part (%text-format part))))
                   (values octets (length octets)))))))))))

(defun %tee-fd-source (fd)
  "Return a source reading the descriptor FD."
  ;; The descriptor is read into a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (lambda ()
      (loop
        (multiple-value-bind (n errno)
            (sb-sys:with-pinned-objects (buffer)
              (sb-unix:unix-read fd (sb-sys:vector-sap buffer) 65536))
          (cond ((and n (plusp n)) (return (values buffer n)))
                (n (return nil))
                ((/= errno sb-posix:eintr)
                 (error "tee: read error: ~a"
                        (strerror errno)))))))))

(defun %tee-open (paths append fail)
  "Return streams for those of PATHS that open, calling FAIL on the others.
Closes any already-opened streams if FAIL performs a non-local exit."
  ;; Public Lisp API: the paths are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((opened nil)
        (done nil))
    (unwind-protect
         (progn
           (dolist (path paths)
             (let ((out (handler-case
                            (open (if (stringp path)
                                      (sb-ext:parse-native-namestring path)
                                      path)
                                  :direction :output
                                  :element-type '(unsigned-byte 8)
                                  :if-exists (if append :append :supersede)
                                  :if-does-not-exist :create)
                          (error (e) (funcall fail e) nil))))
               (when out (push out opened))))
           (setf done t)
           (nreverse opened))
      (unless done
        (mapc #'close opened)))))

(defun %tee-copy (source fd files fail)
  "Write what SOURCE gives to the descriptor FD and to the streams FILES."
  ;; Public Lisp API: the streams are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop
    (multiple-value-bind (octets end) (funcall source)
      (unless octets
        (return))
      (when fd
        (let ((errno (conslib.common:write-all fd octets 0 end)))
          (when errno
            (setf fd nil)
            (funcall fail (strerror errno)))))
      (dolist (file files)
        (when (open-stream-p file)
          (handler-case (progn (write-sequence octets file :end end)
                               (finish-output file))
            (error (e)
              (close file :abort t)
              (funcall fail e))))))))

(defun tee (files &key input append ignore-interrupts output-error
                       (stream *standard-output*))
  "Copy INPUT (string, octet vector, stream, or fd 0 when NIL) to STREAM and
each file in FILES. Supports -a APPEND, -i IGNORE-INTERRUPTS, and
--output-error, whose exit modes signal an error at the first failure. Returns
T when everything was written."
  (declare (ignore ignore-interrupts))
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((ok t)
        (mode nil)
        (outputs nil))
    (when output-error
      (multiple-value-bind (found err)
          (tee.api:match-output-error (string-downcase output-error))
        (when err (error "tee: ~a" err))
        (setf mode found)))
    (flet ((fail (problem)
             (setf ok nil)
             (when (member mode '(:exit :exit-nopipe))
               (error "tee: ~a" problem))))
      (call-with-output-fd
       stream
       (lambda (fd)
         (unwind-protect
              (progn
                (setf outputs
                      (%tee-open (%ensure-list files) append #'fail))
                (%tee-copy (%tee-source input) fd outputs #'fail))
           (mapc #'close outputs)))))
    ok))

(defun test (&rest args)
  "Evaluate a POSIX test expression passed as ARGS. Returns T or NIL."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((lbracket.api:*exit-on-error* nil)
         (vec (map 'vector #'princ-to-string (%operands args))))
    (lbracket.api:eval-test-args vec)))

(defun [ (&rest args)
  "Synonym for `test' requiring a trailing \"]\" token."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((lbracket.api:*exit-on-error* nil)
         (strs (mapcar #'princ-to-string (%operands args))))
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
                   (t (or (timeout.api:parse-duration
                           (princ-to-string kill-after))
                           (error "timeout: invalid kill-after ~s"
                                  kill-after)))))
         (sig (cond ((null signal) 15)
                    ((integerp signal) signal)
                    (t (or (timeout.api:operand-to-sig
                            (princ-to-string signal))
                           (error "timeout: invalid signal ~s" signal)))))
         (cmd-list (%ensure-list command)))
    (unless (>= dur 0)
      (error "timeout: invalid time interval ~s" duration))
    (unless (>= ka 0)
      (error "timeout: invalid kill-after ~s" kill-after))
    (unless cmd-list
      (error "timeout: missing command"))
    (let ((conslib.common:*program-name* "timeout"))
      (values
       (timeout.api:spawn-timeout dur cmd-list
                                  :kill-after ka
                                  :signal sig
                                  :foreground foreground
                                  :preserve-status preserve-status
                                  :verbose verbose)))))

(defun true (&rest args)
  "Do nothing, successfully; always returns T."
  (declare (ignore args))
  t)

(defun tty (&key silent (fd 0) stream)
  "Return (VALUES TTY-NAME-OR-NIL TERMINAL-P). Prints TTY name (or \"not a
tty\") to STREAM when non-nil. SILENT prints nothing and does not look up the
name, which is then NIL."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (status text)
      (tty.api:tty-status :silent silent :fd fd)
    (let ((is-tty (/= status tty.api:+exit-stdin-not-tty+)))
      (when (and stream (not silent))
        (write-line (or text "unknown") stream))
      (values (and is-tty text) is-tty))))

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
           (text (format nil "~{~a~^ ~}" (mapcar #'cdr pairs))))
      (when stream
        (uname.api:write-uname pairs :labeled labeled :stream stream))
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
      (error "users: cannot read ~a: ~a" utmp-file (strerror err)))
    ;; Both return the sorted names.
    (if stream
        (users.api:list-entries-users entries :stream stream)
        (users.api:collect-user-names entries))))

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

(defun %who-config (options)
  "Return the who configuration that the option keys OPTIONS ask for."
  ;; Public Lisp API: the keys are characters or keywords.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((config (who.api:make-who-config))
        (assumptions t))
    (dolist (key options)
      (when (eq (who.api:apply-who-option config key) :assumptions-off)
        (setf assumptions nil)))
    (who.api:finish-who-config config assumptions)
    config))

(defun who (&key (utmp-file who.api:+utmp-file+)
                 all boot dead heading idle login lookup mesg process
                 runlevel short time users writable count am-i
                 (stream *standard-output*))
  "Report information about currently logged-in users to STREAM, supporting GNU
who options (-a -b -d -H -u -l --lookup -T -p -r -q -s -t -w -m).  USERS and
IDLE
both stand for -u, COUNT for -q. Returns 0."
  ;; Public Lisp API: arguments are whatever the caller passes.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((config (%who-config
                 (loop for (given key)
                         in (list (list all #\a) (list boot #\b)
                                  (list dead #\d) (list heading #\H)
                                  (list (or users idle) #\u)
                                  (list login #\l) (list lookup :lookup)
                                  (list (or mesg writable) #\T)
                                  (list process #\p) (list runlevel #\r)
                                  (list count #\q) (list short #\s)
                                  (list time #\t) (list am-i #\m))
                       when given collect key)))
        (*standard-output* (or stream (make-broadcast-stream))))
    ;; As GNU, only the records of the system's own file are checked.
    (who.api:who config utmp-file
                 (equal (princ-to-string utmp-file) who.api:+utmp-file+))
    0))

(defun whoami (&key stream)
  "Return the effective username of the current user, writing to STREAM if
non-nil."
  ;; Public Lisp API: the stream is of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (name errno uid) (whoami.api:current-user-name)
    (unless name
      (error "whoami: cannot find name for user ID ~d~@[: ~a~]"
             uid (and (plusp errno) (strerror errno))))
    (%emit-text name stream t)))

(defun %yes-lines (line count stream)
  "Write LINE to STREAM COUNT times, or without end when COUNT is NIL."
  ;; Public Lisp API: the count and stream are of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((filled (yes.api:build-filled-buffer line))
         (per-write (floor (length filled) (length line))))
    (if count
        (multiple-value-bind (writes rest) (floor (max 0 count) per-write)
          (dotimes (i writes)
            (write-string filled stream))
          (write-string filled stream :end (* rest (length line)))
          t)
        (loop (write-string filled stream)))))

(defun yes (&key (operands '("y")) count (stream *standard-output*))
  "Output OPERANDS (default \"y\") repeatedly (COUNT times when COUNT is given,
otherwise indefinitely) to STREAM. Without COUNT, writing to standard output
ends only when it fails, and returns the errno."
  ;; Public Lisp API: arguments are whatever the caller passes (strings,
  ;; designators, numbers, streams).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless stream
    (return-from yes nil))
  (let ((line (yes.api:build-yes-pattern
               (or (mapcar #'princ-to-string (%ensure-list operands))
                   '("y"))))
        (target (resolve-stream stream)))
    (if (and (null count)
             (typep target 'sb-sys:fd-stream)
             (eql (sb-sys:fd-stream-fd target) 1))
        (progn
          (finish-output target)
          (yes.api:write-forever (%encode line (%text-format line))))
        (%yes-lines line count stream))))

;;; shellutils.cl ends here

;; cli-options.cl
;; Copyright (C) 2026  Arthur Miller

;; Author: Arthur Miller <arthur.miller@live.com>
;; Keywords:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Code:

(in-package #:wordcount.driver)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +min-chunk-size+ (* 1024))             ; 1 KB
(defconstant +max-chunk-size+ (* 1024 1024 1024))   ; 1 GB
(defconstant +max-number-threads+ 1024)
;; +default-chunk-size+ is defined in common.cl

(defstruct (cli-config (:copier nil))
  (files nil :type list)
  (files0-from-file nil)
  (files0-from-supplied-p nil :type boolean)
  (files0-from-count 0 :type fixnum)
  (files0-from-err nil :type boolean)
  (files0-from-pipe-p nil :type boolean)
  (count-lines nil :type boolean)
  (count-words nil :type boolean)
  (count-chars nil :type boolean)
  (count-bytes nil :type boolean)
  (utf8-strict nil :type boolean)
  (encoding nil)
  (total-mode :auto)               ; :auto, :always, :never, :only
  (print-per-file t :type boolean)
  (implementation nil)
  (debug nil :type boolean)
  (chunk-size +default-chunk-size+ :type fixnum)
  (number-threads (min 8 (ncpus)) :type fixnum))

(defun parse-cli-integer (string min max option-name)
  (declare (type fixnum min max))
  "Parse STRING as an integer, ensure it lies in [MIN, MAX].
   On failure, print an error and exit."
  (handler-case
      (let ((n (parse-integer string :junk-allowed nil)))
        (unless (and (typep n 'fixnum) (<= min n max))
          (print-help-and-quit "~a must be between ~a and ~a"
                               option-name min max))
        n)
    (error ()
      (print-help-and-quit "~a must be an integer" option-name))))


(defun read-files0-from (filename)
  "Read NUL-terminated filenames from a file or stdin."
  (multiple-value-bind (files err-p n-tokens pipe-p)
      (read-files0-from-spec filename)
    (declare (ignore err-p n-tokens pipe-p))
    files))

(defun %regular-stat-p (st)
  "Return true if the stat structure ST, which may be NIL, is of a file."
  (and st (mode-type-p (file-status-mode st) +s-ifreg+)))

(defun %files0-stream (from-file)
  "Open FROM-FILE, - being standard input, to read names from.

Returns the stream, the descriptor if it is ours, and whether standard input is
not a regular file."
  ;; The name is compared once, with the general STRING=.
  (declare (notinline string=))
  (flet ((bytes-from (fd)
           (sb-sys:make-fd-stream fd :input t
                                     :element-type '(unsigned-byte 8)
                                     :buffering :full))
         (give-up (why)
           (format *error-output* "wc: cannot open '~a' for reading: ~a~%"
                   from-file why)
           (sb-ext:exit :code 1 :abort t)))
    (if (string= from-file "-")
        (let ((st (fd-status 0)))
          (values (bytes-from 0) nil (not (%regular-stat-p st))))
        (handler-case
            (let ((fd (sb-posix:open from-file sb-posix:o-rdonly)))
              (values (bytes-from fd) fd nil))
          (sb-posix:syscall-error (e)
            (give-up (sb-int:strerror (sb-posix:syscall-errno e))))
          (error (e) (give-up e))))))

(defun %files0-name (octets from-file)
  "Return the file name that OCTETS spell.  If they cannot be a file name,
print a message and return NIL."
  ;; A name is read once per file, so the general functions are fast enough.
  (declare (notinline coerce length string=))
  (let ((name (system-string (coerce octets
                                     '(simple-array (unsigned-byte 8) (*)))
                             (length octets))))
    (cond ((and (string= from-file "-") (string= name "-"))
           (format *error-output* "wc: when reading file names from standard ~
                                   input, no file name of '-' allowed~%")
           nil)
          (t name))))

(defun %read-names (stream from-file)
  "Read NUL-terminated names from STREAM, which is FROM-FILE.

Returns the names, whether any was bad, and how many there were."
  (loop with files = nil
        with bad = nil
        with count of-type fixnum = 0
        with octets = (make-array 1024 :element-type '(unsigned-byte 8)
                                       :fill-pointer 0 :adjustable t)
        for byte = (read-byte stream nil nil)
        do (cond
             ((and byte (/= byte 0)) (vector-push-extend byte octets))
             ((and (null byte) (zerop (length octets)))
              (return (values (nreverse files) bad count)))
             (t
              (incf count)
              (if (zerop (length octets))
                  (progn
                    (format *error-output*
                            "wc: ~a:~d: invalid zero-length file name~%"
                            from-file count)
                    (setf bad t))
                  (let ((name (%files0-name octets from-file)))
                    (if name
                        (push name files)
                        (setf bad t))))
              (setf (fill-pointer octets) 0)
              (unless byte
                (return (values (nreverse files) bad count)))))))

(defun read-files0-from-spec (from-file)
  "Read NUL-terminated filenames from FROM-FILE or stdin.
Returns (VALUES FILES ERR-P N-TOKENS PIPE-P)."
  (with-cstrings (from-file)
    (multiple-value-bind (stream fd pipe-p) (%files0-stream from-file)
      (unwind-protect
           (multiple-value-bind (files bad count)
               (%read-names stream from-file)
             (values files bad count pipe-p))
        (when fd
          (ignore-errors (close stream)))))))

(defparameter *long-options*
  '(("lines" #\l) ("words" #\w) ("bytes" #\c) ("chars" #\m)
    ("utf8-strict" :utf8-strict) ("encoding" :required :encoding)
    ("ascii" :ascii) ("debug" :debug) ("help" :help)
    ("version" :version) ("chunk-size" :required :chunk-size)
    ("number-threads" :required :number-threads)
    ("implementation" :required :implementation)
    ("total" :required :total) ("files0-from" :required :files0-from)))

(defun %parse-implementation (name)
  (cond ((string-equal name "generic") :generic)
        ((string-equal name "avx2")    :avx2)
        ((string-equal name "avx512")  :avx512)
        (t (print-help-and-quit
            "Unknown implementation: ~a (must be generic, avx2, or avx512)"
            name))))

(defun %parse-total-mode (name)
  (cond ((string-equal name "auto")   :auto)
        ((string-equal name "always") :always)
        ((string-equal name "never")  :never)
        ((string-equal name "only")   :only)
        (t (print-help-and-quit
            "Unknown total mode: ~a (must be auto, always, only, or never)"
            name))))

(defun %apply-option (config key value)
  "Record in CONFIG the option KEY with its argument VALUE."
  (case key
    (#\l (setf (cli-config-count-lines config) t))
    (#\w (setf (cli-config-count-words config) t))
    (#\c (setf (cli-config-count-bytes config) t))
    (#\m (setf (cli-config-count-chars config) t))
    (:utf8-strict (setf (cli-config-count-chars config) t
                        (cli-config-utf8-strict config) t
                        (cli-config-encoding config) :utf8-strict))
    (:ascii (setf (cli-config-encoding config) :ascii))
    (:encoding
     (setf (cli-config-encoding config)
           (cond ((string-equal value "auto") nil)
                 ((string-equal value "ascii") :ascii)
                 ((string-equal value "utf8") :utf8)
                 ((string-equal value "utf-8") :utf8)
                 ((string-equal value "utf8-strict")
                  (setf (cli-config-utf8-strict config) t)
                  :utf8-strict)
                 (t (print-help-and-quit
                     "Unknown encoding: ~a (must be auto, ascii, utf8, or ~
                      utf8-strict)"
                     value)))))
    (:debug (setf (cli-config-debug config) t))
    (:help (print-help) (sb-ext:exit :code 0))
    (:version (print-version) (sb-ext:exit :code 0))
    (:chunk-size
     (setf (cli-config-chunk-size config)
           (parse-cli-integer value +min-chunk-size+ +max-chunk-size+
                              "--chunk-size")))
    (:number-threads
     (setf (cli-config-number-threads config)
           (parse-cli-integer value 1 +max-number-threads+
                              "--number-threads")))
    (:implementation
     (setf (cli-config-implementation config) (%parse-implementation value)))
    (:total
     (setf (cli-config-total-mode config) (%parse-total-mode value)))
    (:files0-from
     (setf (cli-config-files0-from-supplied-p config) t
           (cli-config-files0-from-file config) value))))

(defun %read-file-list (config)
  "Take CONFIG's file names from its --files0-from source."
  (when (cli-config-files config)
    (usage-fail "wc" "wc" 1
                "extra operand '~a'~%~
                 file operands cannot be combined with --files0-from"
                (first (cli-config-files config))))
  (multiple-value-bind (files err-p n-tokens pipe-p)
      (read-files0-from-spec (cli-config-files0-from-file config))
    (setf (cli-config-files config) files
          (cli-config-files0-from-err config) err-p
          (cli-config-files0-from-count config) n-tokens
          (cli-config-files0-from-pipe-p config) pipe-p)))

(defun parse-cli-args (argv)
  "Parse command-line arguments ARGV (excluding argv[0]).
Returns a populated CLI-CONFIG structure."
  (let ((config (make-cli-config)))
    (setf (cli-config-files config)
          (with-cli-args (argv :long *long-options*
                               :short "lwcm"
                               :diag-long-arg-p t
                               :fail #'print-help-and-quit
                               :key key
                               :value value)
            (t (%apply-option config key value))))
    (when (cli-config-files0-from-supplied-p config)
      (%read-file-list config))
    (setf (cli-config-print-per-file config)
          (not (eq (cli-config-total-mode config) :only)))
    config))

(defun print-help (&optional (stream *standard-output*))
  (format stream "Usage: wc [OPTION]... [FILE]...
Print newline, word, character, and byte counts for each FILE.

Options:
  -c, --bytes            print the byte counts
  -m, --chars            print the character counts (UTF-8)
  -l, --lines            print the newline counts
  -w, --words            print the word counts
      --utf8-strict      enable strict UTF-8 character validation
      --implementation=X select counting kernel: generic, avx2, or avx512
      --debug            print which implementation was used
      --chunk-size=BYTES set read buffer size (1 KB – 1 GB, default 1 MB)
      --number-threads=N use N worker threads (default: min(8, CPU cores))
      --total=WHEN       when to print total: auto, always, only, never
      --files0-from=F    read input from NUL-terminated filenames in F
      --help             display this help and exit
      --version          print program version

Values for options taking arguments can be given as --option=VALUE or --option ~
                  VALUE.
~%~?" *help-header* '("wc")))

(defun print-version (&optional (stream *standard-output*))
  (print-version-info "wc" "Paul Rubin and David MacKenzie" stream))

(defun print-help-and-quit (format-string &rest args)
  (terpri *error-output*)
  (apply #'format *error-output* format-string args)
  (terpri *error-output*)
  (print-help *error-output*)
  (terpri *error-output*)
  (sb-ext:exit :code 1))

;;; cli-options.cl ends here

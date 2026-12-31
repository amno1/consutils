;;; api.cl -- write a file with its records in reverse order, for tac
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

;;; A REVERSER holds the settings of tac.  Call START-REVERSING first, then
;;; REVERSE-FD once for each input, FINISH-REVERSING to write what is left,
;;; and STOP-REVERSING at the end.
;;;
;;; A regular file is mapped into memory and gone through from its end.
;;; Anything else is first copied to a temporary file, as GNU tac does.

;;; Code:

(in-package #:tac.api)

(declaim (optimize (speed 3) (safety 1)))

;; The number of bytes that are searched for separators in one call.
(defconstant +batch+ 4096)
;; GNU tac reads files in pieces of this size, from the end.
(defconstant +gnu-read-size+ 8192)

;; The constructor and accessors box the raw words.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (reverser (:copier nil))
    "Settings and current state of one run of tac."
    ;; The bytes between records.  It is not used if REGEXP is set.
    (separator (make-array 1 :element-type '(unsigned-byte 8)
                             :initial-element 10)
     :type octets)
    ;; True if a separator belongs to the record after it.
    (before nil :type boolean)
    (regexp nil)
    ;; True if REGEXP can only match where a line starts.
    (line-start nil :type boolean)
    ;; The slots below change while tac runs.
    (registers nil)
    (positions (make-array +batch+ :element-type '(unsigned-byte 32))
     :type (simple-array (unsigned-byte 32) (*)))
    (out nil)))


;;; Records

;; A pattern that begins with ^ can only match where a line starts, unless it
;; has an alternative.
(defun %line-anchored-p (pattern)
  "Return true if PATTERN can only match at the start of a line."
  (declare (type octets pattern))
  ;; The result of SEARCH is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (and (plusp (length pattern))
       (= (aref pattern 0) 94)                          ; ^
       (not (search #(92 124) pattern))))               ; \|

;; An empty separator means a NUL byte, as in GNU tac.
(defun make-string-reverser (separator before)
  "Return a reverser that splits at a string of bytes.

SEPARATOR  holds the bytes between records.  If it is empty, a NUL byte is used.
BEFORE     is true if a separator belongs to the record after it."
  (declare (type octets separator))
  ;; The constructor boxes its arguments.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (make-reverser :before (and before t)
                 :separator (if (zerop (length separator))
                                (make-array 1 :element-type '(unsigned-byte 8)
                                              :initial-element 0)
                                separator)))

(defun make-regexp-reverser (pattern utf8 before)
  "Return a reverser that splits at the matches of a regexp.

PATTERN  holds the bytes of a regular expression in the Emacs syntax.
UTF8     is true if the pattern and the input are UTF-8.
BEFORE   is true if a match belongs to the record after it."
  (declare (type octets pattern))
  ;; The constructor boxes its arguments.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (make-reverser :before (and before t)
                 :line-start (and (%line-anchored-p pattern) t)
                 :regexp (compile-regexp pattern :dialect :emacs :utf8 utf8
                                                 :multiline t :longest t)))

(declaim (inline %put-record))
(defun %put-record (out sap start end)
  "Add the bytes from START to END of SAP to OUT.  Stop if a write fails."
  (declare (type outbuf out)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start)
           (type fixnum end))
  (outbuf-put-span out sap start end)
  (when (outbuf-error out)
    (throw 'stop (values :write (outbuf-error out)))))

(declaim (inline %rest-matches-p))
(defun %rest-matches-p (sap at separator)
  "Return true if SEPARATOR is at AT in SAP.  Its first byte is known to be."
  (declare (type sb-sys:system-area-pointer sap)
           (type fixnum at)
           (type octets separator))
  (loop for i of-type fixnum from 1 below (length separator)
        always (= (sb-sys:sap-ref-8 sap (+ at i)) (aref separator i))))

;; The first byte of the separator is searched for in batches, from the end of
;; the file, and the places found are tried from the last one.
(defun %reverse-records (reverser sap size)
  "Write the SIZE bytes at SAP, the last record first."
  (declare (type reverser reverser)
           (type sb-sys:system-area-pointer sap)
           (type fixnum size))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with separator = (reverser-separator reverser)
        with skip of-type fixnum = (if (reverser-before reverser)
                                       0
                                       (length separator))
        with positions = (reverser-positions reverser)
        with out = (reverser-out reverser)
        ;; PAST is the end of what is not written yet.  A separator has to
        ;; end at LIMIT or before, so that two of them do not overlap.
        with past of-type fixnum = size
        with limit of-type fixnum = size
        for top of-type fixnum = size then base
        for base of-type fixnum = (max 0 (- top +batch+))
        while (plusp top)
        do (loop for k of-type fixnum
                   downfrom (1- (simd-find-all-u8-sap
                                 sap base top (aref separator 0) positions))
                   to 0
                 for at of-type fixnum = (+ base (aref positions k))
                 when (and (<= (+ at (length separator)) limit)
                           (%rest-matches-p sap at separator))
                   do (%put-record out sap (+ at skip) past)
                      (setf past (+ at skip)
                            limit at))
        finally (%put-record out sap 0 past)))

;; Each search goes backwards and may not reach into the separator that was
;; found before, which is how GNU tac searches.
(defun %reverse-matches (reverser sap size)
  "Write the SIZE bytes at SAP, the last record first, using the regexp."
  (declare (type reverser reverser)
           (type sb-sys:system-area-pointer sap)
           (type fixnum size))
  ;; The match positions are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with regexp = (reverser-regexp reverser)
        with registers = (reverser-registers reverser)
        with before = (reverser-before reverser)
        with out = (reverser-out reverser)
        with past of-type fixnum = size
        with at of-type fixnum = size
        for start = (and (plusp at)
                         (search-sap regexp sap (1- at) 0 0 at at registers))
        while start
        do (let ((cut (if before start (aref registers 1))))
             (declare (type fixnum cut))
             (%put-record out sap cut past)
             (setf past cut
                   at start))
        finally (%put-record out sap 0 past)))


(declaim (inline %try-line))
(defun %try-line (reverser sap start at past)
  "Write a record if the regexp matches at START, the start of a line.

AT    is where the match found before starts.
PAST  is the end of what is not written yet.
Returns the new values of AT and PAST."
  (declare (type reverser reverser)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start)
           (type fixnum at)
           (type fixnum past))
  (let ((registers (reverser-registers reverser)))
    (declare (type (simple-array fixnum (*)) registers))
    (cond ((and (< start at)
                (search-sap (reverser-regexp reverser) sap start start 0 at at
                            registers))
           (let ((cut (if (reverser-before reverser)
                          start
                          (aref registers 1))))
             (declare (type fixnum cut))
             (%put-record (reverser-out reverser) sap cut past)
             (values start cut)))
          (t (values at past)))))

;; The same as %REVERSE-MATCHES, but the regexp is only tried where a line
;; starts, and those places are found as %REVERSE-RECORDS finds separators.
(defun %reverse-line-matches (reverser sap size)
  "Write the SIZE bytes at SAP in reverse, for a regexp anchored with ^."
  (declare (type reverser reverser)
           (type sb-sys:system-area-pointer sap)
           (type fixnum size))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with positions = (reverser-positions reverser)
        with at of-type fixnum = size
        with past of-type fixnum = size
        for top of-type fixnum = size then base
        for base of-type fixnum = (max 0 (- top +batch+))
        while (plusp top)
        do (loop for k of-type fixnum
                   downfrom (1- (simd-find-all-u8-sap sap base top 10
                                                      positions))
                   to 0
                 do (multiple-value-setq (at past)
                      (%try-line reverser sap (+ base (aref positions k) 1)
                                 at past)))
        finally (multiple-value-setq (at past)
                  (%try-line reverser sap 0 at past))
                (%put-record (reverser-out reverser) sap 0 past)))


;;; Input

(defun %reverse-mapped (reverser fd size)
  "Map the SIZE bytes of the file open on FD and write them in reverse.
Return false if the file cannot be mapped."
  (declare (type reverser reverser)
           (type fixnum fd)
           (type fixnum size))
  ;; The address and the size are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sap (handler-case (sb-posix:mmap nil size sb-posix:prot-read
                                          sb-posix:map-private fd 0)
               (sb-posix:syscall-error () nil))))
    (when sap
      (unwind-protect
           (cond ((reverser-line-start reverser)
                  (%reverse-line-matches reverser sap size))
                 ((reverser-regexp reverser)
                  (%reverse-matches reverser sap size))
                 (t (%reverse-records reverser sap size)))
        (sb-posix:munmap sap size))
      t)))

(defun %spool-directory ()
  "Return the directory for temporary files, which is TMPDIR or /tmp."
  ;; The mode is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((name (sb-ext:posix-getenv "TMPDIR")))
    (if (and name
             (handler-case
                 (sb-posix:s-isdir (sb-posix:stat-mode (sb-posix:stat name)))
               (sb-posix:syscall-error () nil)))
        name
        "/tmp")))

(defun %copy-and-reverse (reverser fd spool name)
  "Copy what FD holds to SPOOL, a temporary file called NAME, and write that in
reverse.  The values are those of REVERSE-FD."
  (declare (type reverser reverser)
           (type fixnum fd)
           (type fixnum spool)
           (type string name))
  ;; The errno and the size are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (kind errno)
      (copy-descriptor fd spool most-positive-fixnum)
    (case kind
      (:read (values :read errno))
      (:write (values :spool errno name))
      (t (let ((size (sb-posix:lseek spool 0 sb-posix:seek-end)))
           (when (and (plusp size)
                      (not (%reverse-mapped reverser spool size)))
             (values :read (errno))))))))

(defun %reverse-spooled (reverser fd)
  "Write what FD holds in reverse, by way of a temporary file."
  (declare (type reverser reverser)
           (type fixnum fd))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((directory (%spool-directory)))
    (multiple-value-bind (spool name)
        (handler-case
            (sb-posix:mkstemp (format nil "~a/tacXXXXXX" directory))
          (sb-posix:syscall-error (e)
            (return-from %reverse-spooled
              (values :create (sb-posix:syscall-errno e) directory))))
      (sb-posix:unlink name)
      ;; A closed standard descriptor must not be taken by the file.
      (setf spool (%relocate-fd-above-2 spool))
      (unwind-protect (%copy-and-reverse reverser fd spool name)
        (sb-posix:close spool)))))


;;; Running

(defun start-reversing (reverser out)
  "Prepare REVERSER.  OUT is the descriptor to write to."
  (declare (type reverser reverser)
           (type fixnum out))
  (let ((regexp (reverser-regexp reverser)))
    (when regexp
      (setf (reverser-registers reverser) (make-regexp-registers regexp))))
  (setf (reverser-out reverser) (make-outbuf out)))

(defun finish-reversing (reverser)
  "Write what is left.  Return NIL, or the errno of a write that failed."
  (declare (type reverser reverser))
  (outbuf-flush (reverser-out reverser)))

(defun stop-reversing (reverser)
  "Free the output buffer of REVERSER."
  (declare (type reverser reverser))
  (free-outbuf (reverser-out reverser))
  (setf (reverser-out reverser) nil))

(defun reverse-fd (reverser fd)
  "Write the records read from the descriptor FD, the last one first.

Returns NIL if that worked.  If not, the first value is :READ or :WRITE with the
errno of the call that failed, :CREATE with the errno and the directory where no
temporary file could be made, or :SPOOL with the errno and the name of the
temporary file that could not be written."
  (declare (type reverser reverser)
           (type fixnum fd))
  ;; The errno and the size are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (catch 'stop
    (let ((status (fd-status fd)))
      ;; A file in /proc has the size 0 and is copied like a pipe.
      (if (and status
               (sb-posix:s-isreg (file-status-mode status))
               (plusp (file-status-size status))
               (%reverse-mapped reverser fd (file-status-size status)))
          ;; Leave the position where GNU tac leaves it.
          (progn (sb-posix:lseek fd (min (file-status-size status)
                                         +gnu-read-size+)
                                 sb-posix:seek-set)
                 nil)
          (%reverse-spooled reverser fd)))))

;;; api.cl ends here

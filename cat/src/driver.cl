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

;;; Opens the operands one after another, picks the path for each (plain
;;; copy, sequential formatting, parallel formatting), and reports errors
;;; the way cat does: a file that cannot be read is reported and skipped
;;; and makes the exit status 1; a failed write ends the program.
;;;
;;; RUN does not exit the process; it returns the status.

;;; Code:

(in-package :cat.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +parallel-min-size+ (* 4 1024 1024)
  "Below this many bytes a regular file is not worth waking threads for
   (unless the user asked for threads explicitly).")

(defun %stat (fd)
  "fstat(2) of FD; return the result, or NIL and the errno."
  (let ((status (fd-status fd)))
    (if status
        (values status 0)
        (values nil (errno)))))

(defun %lseek (fd offset whence)
  "lseek(2), or NIL if it fails (pipes, terminals)."
  ;; The file offset is a boxed word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case (sb-posix:lseek fd offset whence)
    (sb-posix:syscall-error () nil)))

(defun %input-is-output-p (in-fd in-st out-st)
  "cat.c's guard against `cat file >> file' and `cat file 1<> file': the
   input and the output are the same regular file and reading from the
   current position could chase or corrupt the data being written."
  ;; Device and inode numbers are unsigned words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and out-st
             (sb-posix:s-isreg (file-status-mode out-st))
             in-st
             (= (file-status-dev in-st) (file-status-dev out-st))
             (= (file-status-ino in-st) (file-status-ino out-st)))
    (let ((in-pos (%lseek in-fd 0 sb-posix:seek-cur)))
      (and in-pos (< in-pos (file-status-size in-st))))))

(defun %report (name kind errno)
  (ecase kind
    (:read (diag "~a: ~a" (quote-name name) (strerror errno)))
    (:write (diag "write error: ~a" (strerror errno)))))

;; What copying every input needs.
(defstruct (output (:copier nil))
  (config nil)
  (fmt nil)
  (fd 1 :type fixnum)
  (st nil)
  (mode 0)
  (threads 1 :type fixnum)
  (threads-explicit nil)
  (chunk 0 :type fixnum))

(defun %flush-before-diag (output)
  "Flush buffered formatted output so diagnostics on stderr stay ordered."
  (declare (type output output)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (output-fmt output) (plusp (fmt-out-len (output-fmt output))))
    (fmt-flush (output-fmt output) (output-fd output))))

(defun %open-input (output name)
  "Return a descriptor for the input NAME.  If it cannot be opened, print a
message and return NIL."
  (declare (type output output)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (string= name "-")
      0
      (handler-case (sb-posix:open name sb-posix:o-rdonly)
        (sb-posix:syscall-error (e)
          (%flush-before-diag output)
          (%report name :read (sb-posix:syscall-errno e))
          nil))))

(defun %close-input (name fd)
  "Close the input NAME.  If that fails, print a message and return false."
  ;; Names are strings of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (string= name "-")
      (handler-case (progn (sb-posix:close fd) t)
        (sb-posix:syscall-error (e)
          (%report name :read (sb-posix:syscall-errno e))
          nil))))

(defun %copy-input (output name in-fd)
  "Copy the open input NAME; return NIL, :FAILED or :WRITE-FAILED."
  (declare (type output output))
  ;; Descriptors, buffers and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (in-st stat-errno) (%stat in-fd)
    (let ((out-fd (output-fd output)))
      (cond
        ((null in-st)
         (%report name :read stat-errno)
         :failed)
        ((%input-is-output-p in-fd in-st (output-st output))
         (diag "~a: input file is output file" (quote-name name))
         :failed)
        (t
         (multiple-value-bind (kind errno)
             (cat-one-fd (output-fmt output) in-fd in-st
                         out-fd (output-mode output)
                         (output-threads output)
                         (output-threads-explicit output)
                         (output-chunk output))
           (when kind
             (when (eq kind :read)
               (%flush-before-diag output))
             (%report name kind errno)
             (if (eq kind :write) :write-failed :failed))))))))

(defun %cat-input (output name)
  "Copy the input NAME; return NIL, :FAILED or :WRITE-FAILED."
  (declare (type output output))
  (let ((in-fd (%open-input output name))
        (result :failed))
    (when in-fd
      (let ((closed t))
        (unwind-protect (setf result (%copy-input output name in-fd))
          (setf closed (%close-input name in-fd)))
        (unless (or closed result)
          (setf result :failed))))
    result))

(defun %close-stdin (files)
  "Close standard input if FILES name it, as GNU cat does at the end.  If that
fails, print a message and return false."
  (declare (type list files))
  ;; Names are strings of any kind.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (not (member "-" files :test #'string=))
      (handler-case (progn (sb-posix:close 0) t)
        (sb-posix:syscall-error (e)
          (diag "closing standard input: ~a"
                (strerror (sb-posix:syscall-errno e)))
          nil))))

(defun %cat-inputs (output files close-stdin)
  "Copy the inputs FILES; return the exit status.  CLOSE-STDIN closes standard
input afterwards, if FILES name it."
  (declare (type output output))
  (let ((status 0)
        (write-failed nil))
    (dolist (name files)
      (let ((result (%cat-input output name)))
        (when result
          (setf status 1))
        (when (eq result :write-failed)
          (setf write-failed t)
          (return))))
    (unless write-failed
      (when (output-fmt output)
        (let ((err (finish-format (output-fmt output) (output-fd output))))
          (when err
            (%report "" :write err)
            (setf status 1))))
      (when (and close-stdin (not (%close-stdin files)))
        (setf status 1)))
    status))

(defun %make-fmt-for (config)
  "The formatting state CONFIG asks for, or NIL for a plain copy."
  ;; The kernel choice is dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (and (cat-config-formatting-p config)
       (make-fmt config
                 :implementation (resolve-implementation
                                  (cat-config-implementation config)))))

(defun %threads-for (config)
  "The number of formatting threads for CONFIG."
  ;; Only the formatting path has any use for them.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((not (cat-config-formatting-p config)) 1)
        ((cat-config-threads config))
        (t (min 8 (ncpus)))))

(defun %prepare-output (output)
  "Allocate what OUTPUT needs for its config."
  (declare (type output output))
  ;; Buffers and modes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (setf (output-fmt output) (%make-fmt-for (output-config output)))
  ;; A pipe holds 64 KiB by default, so every splice into it would move at
  ;; most that much.  Grow it without shrinking an already larger pipe.
  (when (and (null (output-fmt output))
             (sb-posix:s-isfifo (output-mode output)))
    (grow-pipe (output-fd output) +pipe-size+)))

(defun %run-into (config out-fd st close-stdin)
  "Concatenate the files of CONFIG to OUT-FD, whose status is ST."
  ;; Descriptors, buffers and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((output (make-output
                 :config config
                 :fd out-fd
                 :st st
                 :mode (file-status-mode st)
                 :threads (%threads-for config)
                 :threads-explicit (cat-config-threads config)
                 :chunk (cat-config-chunk-size config))))
    (unwind-protect
         (progn
           (%prepare-output output)
           (with-shared
             (%cat-inputs output
                          (or (cat-config-files config) (list "-"))
                          close-stdin)))
      (when (output-fmt output) (free-fmt (output-fmt output))))))

(defun run (config &key (out-fd 1) close-stdin)
  "Concatenate the files of CONFIG to descriptor OUT-FD.  Returns the
   exit status: 0, or 1 if anything went wrong.  With CLOSE-STDIN, standard
   input is closed at the end if it was read, as the program does."
  (declare (type fixnum out-fd))
  ;; The status of the output is dynamic.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (st errno) (%stat out-fd)
    (cond (st (%run-into config out-fd st close-stdin))
          (t (diag "standard output: ~a" (strerror errno))
             1))))

(defun cat-one-fd
    (fmt in-fd in-st out-fd out-mode threads threads-explicit chunk)
  "Copy one open input to the output.

Returns NIL or :READ/:WRITE and an errno."
  (declare (type fixnum in-fd out-fd threads chunk))
  ;; Descriptors, buffers and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((in-mode (file-status-mode in-st)))
    ;; Only a hint for more read-ahead, so a failure does not matter.
    (when (sb-posix:s-isreg in-mode)
      (%posix-fadvise in-fd 0 0 +posix-fadv-sequential+))
    (if (null fmt)
        (copy-plain in-fd out-fd in-mode out-mode (file-status-size in-st))
        (let ((parallel-end
               (and (> threads 1)
                    (sb-posix:s-isreg in-mode)
                    (let* ((pos (%lseek in-fd 0 sb-posix:seek-cur))
                           (size (file-status-size in-st)))
                      (and pos
                           (>= (- size pos)
                               (max (* 2 chunk) (if threads-explicit 0
                                                    +parallel-min-size+)))
                           (cons pos size))))))
          (multiple-value-bind (kind errno)
              (if parallel-end
                  (multiple-value-prog1
                      (format-file-parallel fmt in-fd out-fd
                                            (car parallel-end)
                                            (cdr parallel-end)
                                            chunk threads)
                    ;; the descriptor's offset now belongs after the region
                    (%lseek in-fd (cdr parallel-end) sb-posix:seek-set))
                  nil)
            (cond (kind
                   (values kind errno))
                  ((and parallel-end
                        (let ((cur-st (%stat in-fd)))
                          (and cur-st
                               (<= (file-status-size cur-st)
                                   (cdr parallel-end)))))
                   nil)
                  (t
                   ;; Everything, or whatever follows the parallel region
                   ;; (a file that grew), on the sequential path.
                   (format-stream fmt in-fd out-fd (%copy-buffer)
                                  +copy-buffer-size+
                                  :flush-each (not (sb-posix:s-isreg
                                                    in-mode))))))))))

(defun cat (files &key number number-nonblank nonblank squeeze squeeze-blank
                       show-ends ends show-nonprinting vmode show-tabs tabs
                       show-all all implementation threads
                       (chunk-size +default-chunk-size+)
                       (out-fd 1))
  "Concatenate FILES to OUT-FD with options matching CLI flags. FILES may be
NIL (reads standard input), a string/pathname, or a list of files. Accepts both
GNU long-option names (:NUMBER-NONBLANK, :SQUEEZE-BLANK, :SHOW-ENDS,
:SHOW-NONPRINTING, :SHOW-TABS, :SHOW-ALL) and short aliases (:NONBLANK,
:SQUEEZE, :ENDS, :VMODE, :TABS, :ALL). Uses the exact same copy/stream/parallel
SIMD path as CLI RUN and returns 0 or 1."
  (check-type threads (or null (integer 1 #.+max-threads+)))
  (check-type chunk-size (integer #.+min-chunk-size+ #.+max-chunk-size+))
  (let* ((file-list (etypecase files
                      (null nil)
                      (list files)
                      (string (list files))
                      (pathname (list (namestring files)))))
         (all-flag (or show-all all))
         (nb (or number-nonblank nonblank))
         (cfg (make-cat-config
               :files (mapcar (lambda (f) (if (pathnamep f) (namestring f)
                                              (princ-to-string f)))
                              file-list)
               :number (or number nb)
               :number-nonblank nb
               :squeeze-blank (or squeeze-blank squeeze)
               :show-ends (or show-ends ends all-flag)
               :show-nonprinting (or show-nonprinting vmode all-flag)
               :show-tabs (or show-tabs tabs all-flag)
               :implementation implementation
               :threads threads
               :chunk-size chunk-size)))
    (run cfg :out-fd out-fd)))

;;; driver.cl ends here

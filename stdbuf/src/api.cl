;;; api.cl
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

;;; Buffer size parsing (xstrtoumax with EGkKMPQRTYZ0), libstdbuf.so lookup,
;;; _STDBUF_* and LD_PRELOAD setup, and execvp wrapper.

;;; Code:

(in-package :stdbuf.api)

(declaim (optimize (speed 3) (safety 1)))

(defun parse-size (str)
  "Return the size that STR spells and NIL, or NIL and what is wrong with it,
which is :INVALID, :INVALID-SUFFIX or :OVERFLOW."
  ;; The parsed size is any unsigned long, so it is boxed on return.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (parse-scaled-size str "EGkKMPQRTYZ"))

(defun parse-mode (stream string)
  "Return the buffering that STRING asks for on STREAM, which is :INPUT,
:OUTPUT or :ERROR.

:L stands for line buffering.  The second value is NIL, or what is wrong:
:LINE-BUFFERED-INPUT, :INVALID, :INVALID-SUFFIX or :OVERFLOW.  The third is
STRING without its leading blanks."
  ;; The values are of several types.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (string)
    (let ((text (subseq string
                        (or (position-if-not
                             (lambda (c) (whitespace-char-p c :ascii))
                             string)
                            (length string)))))
      (multiple-value-bind (mode problem)
          (cond ((and (eq stream :input)
                      (plusp (length text))
                      (char= (char text 0) #\L))
                 (values nil :line-buffered-input))
                ((string= text "L") (values :L nil))
                (t (parse-size text)))
        (values mode problem text)))))

(declaim (inline %accessiblep))
(defun %accessiblep (path mode)
  "Return true if access(2) grants MODE on PATH."
  (handler-case (progn (sb-posix:access path mode) t)
    (sb-posix:syscall-error () nil)))

;; matching set_program_path()
(defun find-program-path (invocation-name)
  "Return the directory of the stdbuf executable, found from INVOCATION-NAME,
/proc/self/exe or PATH."
  (with-cstrings (invocation-name)
    (when (position #\/ invocation-name)
      (return-from find-program-path (dir-name invocation-name)))
    (let ((self (readlink-string "/proc/self/exe")))
      (when self
        (return-from find-program-path (dir-name self))))
    (let ((path-env (%getenv "PATH")))
      (when path-env
        (dolist (dir (split-string path-env #\: t))
          ;; An empty entry stands for the current directory.
          (let ((candidate (format nil "~a/~a"
                                   (if (string= dir "") "." dir)
                                   invocation-name)))
            (when (%accessiblep candidate sb-posix:x-ok)
              (return-from find-program-path (dir-name candidate)))))))
    (first *fallback-lib-dirs*)))

(defun locate-libstdbuf (program-path)
  "Return full path to libstdbuf.so or NIL if not found.
Checks PROGRAM-PATH, the ASDF-derived build/stdbuf directories
\(*BUILD-BIN-DIR* and *BUILD-STDBUF-DIR*), and *FALLBACK-LIB-DIRS*."
  (dolist (dir (list* program-path *build-bin-dir* *build-stdbuf-dir*
                      *fallback-lib-dirs*))
    (when (and dir (plusp (length (the string dir))))
      (let ((candidate (format nil "~a/~a" dir *lib-name*)))
        (when (%accessiblep candidate sb-posix:f-ok)
          (return-from locate-libstdbuf candidate)))))
  nil)

(defun set-libstdbuf-options (input-mode output-mode error-mode)
  "Set _STDBUF_I, _STDBUF_O and _STDBUF_E for the modes that are not NIL.
Return true if any was set.  If setting one fails, return NIL, the errno and
the VAR=VALUE text."
  (let ((any-set nil))
    (dolist (pair (list (cons "_STDBUF_I" input-mode)
                        (cons "_STDBUF_O" output-mode)
                        (cons "_STDBUF_E" error-mode)))
      (let ((var (car pair))
            (mode (cdr pair)))
        (when mode
          (let ((val (if (eq mode :L) "L" (format nil "~d" mode))))
            (handler-case (sb-posix:setenv var val 1)
              (sb-posix:syscall-error (e)
                (return-from set-libstdbuf-options
                  (values nil (sb-posix:syscall-errno e)
                          (format nil "~a=~a" var val)))))
            (setf any-set t)))))
    (values any-set nil nil)))

(defun set-ld-preload (libstdbuf-path)
  "Prepend/append LIBSTDBUF_PATH to LD_PRELOAD.

Return NIL or (values errno kv)."
  (let* ((old (%getenv "LD_PRELOAD"))
         (new-val (if old
                      (format nil "~a:~a" old libstdbuf-path)
                      libstdbuf-path)))
    (handler-case (progn (sb-posix:setenv "LD_PRELOAD" new-val 1) nil)
      (sb-posix:syscall-error (e)
        (values (sb-posix:syscall-errno e)
                (format nil "LD_PRELOAD=~a" new-val))))))

(defun %normalize-stdbuf-mode (stream value)
  "Return VALUE in its normal form for STREAM, or report that it is not a valid
mode.  STREAM is :INPUT, :OUTPUT or :ERROR."
  (cond
    ((null value) nil)
    ((eq value :L)
     (when (eq stream :input)
       (diag "line buffering is meaningless for stdin")
       (return-from %normalize-stdbuf-mode (values nil nil)))
     (values :L t))
    ((typep value 'fixnum)
     (if (>= value 0)
         (values value t)
         (progn
           (diag "invalid mode ~s for ~(~a~)" value stream)
           (values nil nil))))
    (t
     (multiple-value-bind (mode problem)
         (parse-mode stream (princ-to-string value))
       (cond
         (problem
          (diag "~a for ~(~a~): ~a"
                (case problem
                  (:line-buffered-input "line buffering is meaningless")
                  (:overflow "size too large")
                  (t "invalid mode"))
                stream (quote-arg (princ-to-string value)))
          (values nil nil))
         (t (values mode t)))))))

(defun %preload-value (old library)
  "Return the value for LD_PRELOAD that adds LIBRARY to OLD, its value so far,
which may be NIL."
  (declare (type (or null (simple-array (unsigned-byte 8) (*))) old)
           (type (simple-array (unsigned-byte 8) (*)) library))
  (if (and old (plusp (length old)))
      (let ((buf (make-array (+ (length old) 1 (length library))
                             :element-type '(unsigned-byte 8))))
        (replace buf old)
        (setf (aref buf (length old)) #.(char-code #\:))
        (replace buf library :start1 (1+ (length old)))
        buf)
      library))

(defun %build-stdbuf-env (base-env modes libstdbuf-path)
  "Return the child's environment as a list of octet vectors.  It is BASE-ENV,
or the current environment, with the _STDBUF_ variables for MODES, and with
LIBSTDBUF-PATH added to LD_PRELOAD."
  (let ((env (or base-env (read-environ-octets))))
    (loop for var in '("_STDBUF_I" "_STDBUF_O" "_STDBUF_E")
          for mode in modes
          when mode
            do (setf env (envp-set env var
                                   (if (eq mode :L)
                                       "L"
                                       (format nil "~d" mode)))))
    (envp-set env "LD_PRELOAD"
              (%preload-value (envp-get env "LD_PRELOAD")
                              (string-bytes libstdbuf-path)))))

(defun %stdbuf-modes (input output error)
  "Return the list of the three modes that INPUT, OUTPUT and ERROR ask for.
Return NIL if one of them is not valid, or if none is given."
  (multiple-value-bind (in-m in-ok) (%normalize-stdbuf-mode :input input)
    (when (and input (not in-ok))
      (return-from %stdbuf-modes nil))
    (multiple-value-bind (out-m out-ok) (%normalize-stdbuf-mode :output output)
      (when (and output (not out-ok))
        (return-from %stdbuf-modes nil))
      (multiple-value-bind (err-m err-ok) (%normalize-stdbuf-mode :error error)
        (when (and error (not err-ok))
          (return-from %stdbuf-modes nil))
        (cond
          ((or in-m out-m err-m) (list in-m out-m err-m))
          (t (diag "you must specify a buffering mode option")
             nil))))))

(defun %report-spawn-failure (stage serr name)
  "Report that the command NAME did not start, and return what SPAWN-STDBUF
returns for that.  STAGE and SERR say where the spawn failed and with which
errno."
  (cond
    ((eq stage :execve)
     (diag-errno serr "failed to run command ~a" (quote-arg name))
     (values nil
             (if (eql serr sb-posix:enoent)
                 +exit-enoent+
                 +exit-cannot-invoke+)
             serr))
    (t
     (diag-errno serr "cannot spawn ~a" (quote-arg name))
     (values nil +exit-canceled+ serr))))

(defun %wait-for-command (pid name)
  "Wait for the child PID that runs NAME, and return what SPAWN-STDBUF returns
when it is asked to wait."
  (multiple-value-bind (status sig werr) (wait-process pid)
    (declare (type (or null fixnum (eql :already-reaped)) sig))
    (let ((exit (or status
                    (and (typep sig 'fixnum)
                         (the fixnum (+ 128 sig))))))
      (cond
        ((and exit (null werr)) (values exit 0 nil))
        (t
         (if (eq sig :already-reaped)
             (diag "child ~d already reaped" pid)
             (diag-errno werr "cannot wait for ~a" (quote-arg name)))
         (values nil +exit-canceled+ werr))))))

(defun %spawn-buffered (command modes so-path environment wait)
  "Spawn COMMAND with the library at SO-PATH set up to apply MODES, and return
what SPAWN-STDBUF returns."
  (multiple-value-bind (pid stage serr warnings)
      (spawn-process command
                     :environment (%build-stdbuf-env environment modes so-path)
                     :wait nil)
    (declare (ignore warnings))
    (cond
      ((null pid) (%report-spawn-failure stage serr (first command)))
      (wait (%wait-for-command pid (first command)))
      (t (values pid 0 nil)))))

(defun spawn-stdbuf (command &key input output error program-path
                                  lib-path environment (wait nil))
  "Spawn COMMAND cleanly in a child process with _STDBUF_{I,O,E} and LD_PRELOAD
configured in the child envp, without mutating the current Lisp process's
environment.

When WAIT is NIL (default), returns (VALUES PID 0 NIL) on spawn success or
\(VALUES NIL EXIT-CODE ERRNO) on failure.
When WAIT is T, waits for the child and returns (VALUES STATUS 0 NIL) or
\(VALUES NIL EXIT-CODE ERRNO)."
  (assert (consp command) (command)
          "COMMAND must be a non-empty list of strings or octet vectors, got ~
           ~S"
          command)
  (let ((modes (%stdbuf-modes input output error)))
    (unless modes
      (return-from spawn-stdbuf (values nil +exit-canceled+ nil)))
    (let ((so-path (or lib-path
                       (locate-libstdbuf
                        (or program-path (find-program-path "stdbuf"))))))
      (cond
        (so-path
         (%spawn-buffered command modes so-path environment wait))
        (t
         (diag "failed to find ~a" (quote-arg *lib-name*))
         (values nil +exit-canceled+ nil))))))

;;; api.cl ends here

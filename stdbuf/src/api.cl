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

(defconstant +size-max+ (1- (ash 1 64)))

(defparameter *size-suffix-powers*
  '((#\k . 1)
    (#\K . 1)
    (#\M . 2)
    (#\G . 3)
    (#\T . 4)
    (#\P . 5)
    (#\E . 6)
    (#\Z . 7)
    (#\Y . 8)
    (#\R . 9)
    (#\Q . 10)))

(declaim (inline %skip-while))
(defun %skip-while (predicate str start)
  "Return the first index from START of STR whose char fails PREDICATE."
  (declare (type function predicate)
           (type cstring str)
           (type fixnum start))
  (loop with i of-type fixnum = start
        while (and (< i (length str)) (funcall predicate (char str i)))
        do (incf i)
        finally (return i)))

(declaim (inline %digits-value))
(defun %digits-value (str start end)
  "Return the number written in STR between START and END, and overflow-p.

A number too big for 64 bits is returned as the largest size."
  (declare (type cstring str)
           (type fixnum start end))
  ;; More than 20 digits cannot fit, so they are not even parsed.
  (let ((n (if (> (- end start) 20)
               (1+ +size-max+)
               (parse-integer str :start start :end end))))
    (declare (type integer n))
    (if (typep n '(unsigned-byte 64))
        (values n nil)
        (values +size-max+ t))))

(declaim (inline %suffix-base))
(defun %suffix-base (str i)
  "Return the base and length of the size suffix at index I of STR."
  (declare (type cstring str)
           (type fixnum i))
  (let ((len (length str)))
    (cond ((and (<= (+ i 3) len)
                (char= (char str (+ i 1)) #\i)
                (char= (char str (+ i 2)) #\B))
           (values 1024 3))
          ((and (<= (+ i 2) len)
                (find (char str (+ i 1)) "BD"))
           (values 1000 2))
          (t (values 1024 1)))))

(declaim (inline %scale-size))
(defun %scale-size (val base power)
  "Return VAL times BASE to the POWER, and overflow-p."
  (declare (type (unsigned-byte 64) val)
           (type (integer 1 1024) base)
           (type (integer 0 10) power))
  ;; The size is any unsigned long, boxed on return.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with overflow = nil
        repeat power
        do (if (> val (truncate +size-max+ base))
               (setf val +size-max+
                     overflow t)
               (setf val (* val base)))
        finally (return (values val overflow))))

(defun %apply-suffix (str i val overflow-p)
  "Finish PARSE-SIZE: apply the suffix of STR at index I to VAL."
  (declare (type cstring str)
           (type fixnum i)
           (type (unsigned-byte 64) val))
  ;; The size is any unsigned long, so it is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((len (length str))
        (entry (and (< i (length str))
                    (assoc (char str i) *size-suffix-powers*))))
    (cond
      ((= i len)
       (if overflow-p (values nil :overflow) (values val nil)))
      ((null entry) (values nil :invalid-suffix))
      (t
       (multiple-value-bind (base suffix-len) (%suffix-base str i)
         (multiple-value-bind (scaled overflow)
             (%scale-size val base (cdr entry))
           (cond ((< (+ i suffix-len) len) (values nil :invalid-suffix))
                 ((or overflow overflow-p) (values nil :overflow))
                 (t (values scaled nil)))))))))

(defun parse-size (str)
  "Parse STR matching xstrtoumax(str, NULL, 10, &sz, \"EGkKMPQRTYZ0\").
Returns (values size nil) or (values nil err-kind) where ERR-KIND is
:INVALID, :INVALID-SUFFIX, or :OVERFLOW."
  ;; The parsed size is any unsigned long, so it is boxed on return.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let* ((len (length str))
           (sign (%skip-while #'c-isspace-p str 0))
           (start (if (and (< sign len) (char= (char str sign) #\+))
                      (1+ sign)
                      sign))
           (end (%skip-while #'c-isdigit-p str start)))
      (cond
        ((and (< sign len) (char= (char str sign) #\-))
         (values nil :invalid))
        ((< start end)
         (multiple-value-bind (val overflow-p) (%digits-value str start end)
           (%apply-suffix str end val overflow-p)))
        ;; A bare suffix counts as one of it, but takes no '+'.
        ((and (= sign start)
              (< start len)
              (assoc (char str start) *size-suffix-powers*))
         (%apply-suffix str start 1 nil))
        (t (values nil :invalid))))))

(declaim (inline %last-non-slash))
(defun %last-non-slash (path end)
  "Return the index of the last char of PATH before END that is no slash."
  (declare (type cstring path)
           (type fixnum end))
  (position #\/ path :end end :from-end t :test-not #'char=))

(defun dir-name (path)
  "POSIX / gnulib dir_name(PATH)."
  (with-cstrings (path)
    (let* ((last (%last-non-slash path (length path)))
           (slash (and last (position #\/ path :end (1+ last) :from-end t)))
           (end (and slash (%last-non-slash path slash))))
      (cond ((zerop (length path)) ".")
            ((null last) "/")
            ((null slash) ".")
            (end (subseq path 0 (1+ end)))
            (t "/")))))

(defun %readlink-str (path)
  (let ((sz 256))
    (loop
      (let ((buf (make-array sz :element-type '(unsigned-byte 8)
                                :initial-element 0)))
        (sb-sys:with-pinned-objects (buf)
          (clear-errno)
          (let ((n (%readlink path (sb-sys:vector-sap buf) sz)))
            (cond ((< n 0) (return-from %readlink-str nil))
                  ((< n sz) (return-from %readlink-str (byte-string buf 0 n)))
                  (t (setf sz (* sz 2))))))))))

(defun %split-path (path-str)
  (with-cstrings (path-str)
  (let ((result nil)
        (start 0)
        (len (length path-str)))
    (declare (type fixnum start len))
    (loop for pos = (position #\: path-str :start start)
          do (let ((dir (subseq path-str start (or pos len))))
               (push (if (zerop (length dir)) "." dir) result))
             (unless pos (return))
             (setf start (1+ pos)))
    (nreverse result))))

(defun %accessible-p (path mode)
  "True when access(2) grants MODE on PATH."
  (handler-case (progn (sb-posix:access path mode) t)
    (sb-posix:syscall-error () nil)))

;; matching set_program_path()
(defun find-program-path (invocation-name)
  "Determine directory containing stdbuf executable,"
  (with-cstrings (invocation-name)
    (when (position #\/ invocation-name)
      (return-from find-program-path (dir-name invocation-name)))
    (let ((self (%readlink-str "/proc/self/exe")))
      (when self
        (return-from find-program-path (dir-name self))))
    (let ((path-env (%getenv "PATH")))
      (when path-env
        (dolist (dir (%split-path path-env))
          (let ((candidate (format nil "~a/~a" dir invocation-name)))
            (when (%accessible-p candidate sb-posix:x-ok)
              (return-from find-program-path (dir-name candidate)))))))
    (first *fallback-lib-dirs*)))

(defun locate-libstdbuf (program-path)
  "Return full path to libstdbuf.so or NIL if not found."
  (dolist (dir (cons program-path *fallback-lib-dirs*))
    (when (and dir (plusp (length (the string dir))))
      (let ((candidate (format nil "~a/~a" dir *lib-name*)))
        (when (%accessible-p candidate sb-posix:f-ok)
          (return-from locate-libstdbuf candidate)))))
  nil)

(defun set-libstdbuf-options (input-mode output-mode error-mode)
  "Populate _STDBUF_I, _STDBUF_O, _STDBUF_E. Returns T if any set, or
signal via NIL/errno."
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

(defun exec-command (argv-list)
  "Execute (first ARGV-LIST) via execvp with ARGV-LIST. Only returns on
failure (errno)."
  (with-c-argv (aptrs argv-list)
    (%execvp (first argv-list) aptrs)
    (errno)))

;;; api.cl ends here

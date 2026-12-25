;;; fastio.cl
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

;;; The write loop on file descriptors, after yes.c.  The pattern is
;;; repeated into a page-aligned buffer and
;;;
;;;   * if standard output is a pipe, the buffer is vmsplice(2)d into it
;;;     over and over: the kernel takes references to the pages instead
;;;     of copying them (SPLICE_F_GIFT: we never change them),
;;;   * otherwise it is vmsplice(2)d into our own pipe and
;;;     splice(2)d from there to standard output;
;;;   * if that does not work out before any output was produced
;;;     (no splice, an output that refuses it), plain write(2) of a
;;;     buffer of repeated patterns.
;;;
;;; As in yes.c, one minimal write comes first, so that an unusable
;;; output is found out before any set-up is paid for.

;;; Code:

(in-package :yes.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +pipe-size-wanted+ (* 1024 1024))
(defconstant +write-buffer-size+ (* 64 1024))

(declaim (inline %vmsplice))
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:define-alien-routine ("vmsplice" %vmsplice) sb-alien:long
    (fd sb-alien:int)
    (iov sb-sys:system-area-pointer)
    (nr-segs sb-alien:unsigned-long)
    (flags sb-alien:unsigned-int)))

;; The splice, buffer and pipe sizing helpers come from conslib.io, shared
;; with cat and tee.  vmsplice is used by yes alone.

(declaim (inline pipe-splice-size))
(defun pipe-splice-size (fd copysize)
  "A quarter of the capacity of the pipe FD, as a multiple of COPYSIZE
   (yes.c's empirical sweet spot), or 0 if that is less than COPYSIZE."
  ;; The output buffers are raw aligned memory handed to write/splice.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (<= copysize 0)
      0
      (* copysize
         (max 0 (floor (floor (set-pipe-size fd +pipe-size-wanted+) 4)
                       copysize)))))

(declaim (inline %stdout-pipe-p))
(defun %stdout-pipe-p ()
  "Return true if standard output is a pipe."
  ;; The file mode is passed to C as a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (mode-type-p (fd-mode 1) +s-ififo+))

(declaim (inline %failure-errno))
(defun %failure-errno (result)
  "Return the errno for a splice call that moved nothing, giving RESULT."
  (declare (type (signed-byte 64) result))
  (if (< result 0) (errno) sb-posix:eio))

(declaim (inline %interruptedp))
(defun %interruptedp (result)
  "Return true if the call that gave RESULT was interrupted."
  (declare (type (signed-byte 64) result))
  (and (< result 0) (= (errno) sb-posix:eintr)))

(defun %splice-all (pipe-r n)
  "Move N bytes from the pipe PIPE-R to standard output.

Returns (VALUES MOVED ERRNO): MOVED is true if any byte got out, and ERRNO
is NIL if all of them did."
  ;; Sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with moved = nil
        while (> n 0)
        do (let ((s (%splice pipe-r (sb-sys:int-sap 0) 1 (sb-sys:int-sap 0)
                             n +splice-f-move+)))
             (cond ((> s 0)
                    (setf moved t)
                    (decf n s))
                   ((%interruptedp s))
                   (t (return (values moved (%failure-errno s))))))
        finally (return (values moved nil))))

(declaim (inline %page-aligned-p))
(defun %page-aligned-p (n)
  "Return true if N is aligned to +PAGE-SIZE+."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (not (logtest n (1- +page-size+))))

(declaim (inline %vmsplice-once))
(defun %vmsplice-once (target iov sap len flags)
  "vmsplice the LEN bytes at SAP into the pipe TARGET, using IOV."
  ;; Addresses and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((addr (sb-sys:sap-int sap)))
    (setf (sb-sys:sap-ref-64 iov 0) addr
          (sb-sys:sap-ref-64 iov 8) len)
    ;; Only whole, page-aligned pages are gifted.
    (%vmsplice target iov 1
               (if (and (%page-aligned-p addr) (%page-aligned-p len))
                   flags
                   0))))

(defun %send-buffer (target pipe-r iov buf size flags)
  "Send the SIZE bytes at BUF out once, through the pipe TARGET.

PIPE-R is the read end of our own pipe, or -1 when TARGET is standard output.
Returns (VALUES STARTED ERRNO) like %SPLICE-ALL."
  ;; Addresses and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with started = nil
        with left = size
        while (> left 0)
        do (let ((n (%vmsplice-once target iov (sb-sys:sap+ buf (- size left))
                                    left flags)))
             (cond
               ((%interruptedp n))
               ((<= n 0) (return (values started (%failure-errno n))))
               ((< pipe-r 0)
                (setf started t)
                (decf left n))
               (t (multiple-value-bind (moved err) (%splice-all pipe-r n)
                    (setf started (or started moved))
                    (when err
                      (return (values started err))))
                  (decf left n))))
        finally (return (values started nil))))

(defun %send-forever (target pipe-r iov buf size)
  "Send BUF over and over until that fails; (VALUES STARTED ERRNO)."
  ;; Addresses and sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with started = nil
        with flags = (if (%page-aligned-p size) +splice-f-gift+ 0)
        do (multiple-value-bind (moved err)
               (%send-buffer target pipe-r iov buf size flags)
             (setf started (or started moved))
             (when err
               (return (values started err))))))

(defun %splice-pattern (pattern copysize target pipe-r)
  "Set up the buffer of repeated PATTERN and send it forever.

TARGET and PIPE-R are as for %SEND-BUFFER.  Returns (VALUES STARTED ERRNO)."
  ;; The output buffers are raw aligned memory handed to write/splice.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((size (pipe-splice-size (if (< pipe-r 0) target pipe-r) copysize)))
    (if (<= size 0)
        (values nil 0)
        (let ((buf (alloc-pages size)))
          (unwind-protect
               (sb-alien:with-alien ((iov (array (sb-alien:unsigned 64) 2)))
                 (sb-kernel:system-area-ub8-copy pattern 0 buf 0 copysize)
                 (repeat-pattern buf copysize size)
                 (%send-forever target pipe-r (sb-alien:alien-sap iov) buf
                                size))
            (%free buf))))))

(defun splice-write (pattern copysize)
  "Repeat the COPYSIZE bytes at PATTERN on standard output with
   vmsplice/splice.  Returns (VALUES OUTPUT-STARTED ERRNO); the loop only
   ends with an error, so ERRNO is meaningful when OUTPUT-STARTED."
  ;; The output buffers are raw aligned memory handed to write/splice.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (%stdout-pipe-p)
      (%splice-pattern pattern copysize 1 -1)
      (multiple-value-bind (r w)
          (handler-case
              (sb-posix:pipe)
            (error () (values nil nil)))
        (if r
            (unwind-protect (%splice-pattern pattern copysize w r)
              (sb-posix:close r)
              (sb-posix:close w))
            (values nil 0)))))

(defun write-forever (octets)
  "Write the byte vector OCTETS to standard output until that fails.
   Returns the errno of the failure."
  ;; The output buffers are raw aligned memory handed to write/splice.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((copysize (length octets)))
    (when (zerop copysize)
      (return-from write-forever 0))
    (let* ((bytes (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                      octets
                      (coerce octets '(simple-array (unsigned-byte 8) (*)))))
           (buf (alloc-pages (max copysize +write-buffer-size+))))
      (unwind-protect
           (progn
             (sb-sys:with-pinned-objects (bytes)
               (sb-kernel:system-area-ub8-copy (sb-sys:vector-sap bytes) 0
                                               buf 0 copysize))
             (let ((e (full-write 1 buf copysize)))
               (when e (return-from write-forever e)))
             (multiple-value-bind (started err) (splice-write buf copysize)
               (when started
                 (return-from write-forever err)))
             (let ((used (* copysize
                            (max 1 (floor +write-buffer-size+ copysize)))))
               (repeat-pattern buf copysize used)
               (loop
                 (let ((e (full-write 1 buf used)))
                   (when e (return e))))))
        (%free buf)))))

;;; fastio.cl ends here

;;; common.cl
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

;;; Configuration, system calls, aligned buffers and the line counter.
;;; Nothing in here knows about the cat algorithm.

;;; Code:

(in-package :cat.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Configuration

(defconstant +default-chunk-size+ (* 1024 1024))
(defconstant +min-chunk-size+ 1)
(defconstant +max-chunk-size+ (* 1024 1024 1024))
(defconstant +max-threads+ 256)

(defstruct (cat-config (:copier nil))
  (action :cat :type (member :cat :help :version))
  (files nil :type list)
  (number nil :type boolean)            ; -n, also set by -b
  (number-nonblank nil :type boolean)   ; -b
  (squeeze-blank nil :type boolean)     ; -s
  (show-ends nil :type boolean)         ; -E
  (show-nonprinting nil :type boolean)  ; -v
  (show-tabs nil :type boolean)         ; -T
  (implementation nil)        ; NIL (auto), :generic, :avx2 or :avx512
  (threads nil)                         ; NIL (auto) or a positive integer
  (chunk-size +default-chunk-size+ :type fixnum))

(defun cat-config-formatting-p (config)
  "True when CONFIG asks for any transformation, i.e. when plain copying
   (the fast path) is not enough."
  (or (cat-config-number config)
      (cat-config-squeeze-blank config)
      (cat-config-show-ends config)
      (cat-config-show-nonprinting config)
      (cat-config-show-tabs config)))


;;; System calls
;;;
;;; The data path never goes through a Lisp stream: the kernels work on
;;; raw foreign memory and these bindings move it, just like read(2) and
;;; full_write() in cat.c.

(defconstant +posix-fadv-sequential+ 2)


;;; Whole-buffer I/O

(defun full-pread (fd sap n offset)
  "Read up to N bytes at OFFSET from FD into SAP, looping over short
   reads.  Returns the byte count (less than N only at end of file) or,
   as a second value, the errno of a failure."
  (declare (type fixnum fd n offset)
           (type sb-sys:system-area-pointer sap))
  (let ((done 0))
    (declare (type fixnum done))
    (loop while (< done n)
          do (let ((r (%pread fd (sb-sys:sap+ sap done) (- n done)
                              (+ offset done))))
               (declare (type fixnum r))
               (cond ((> r 0) (incf done r))
                     ((= r 0) (return))
                     (t (let ((e (errno)))
                          (unless (= e sb-posix:eintr)
                            (return-from full-pread (values done e))))))))
    (values done nil)))


;;; Aligned buffers
;;;
;;; Every buffer carries 64 bytes of slack in front (the chunk reader
;;; puts look-behind bytes there) and 192 behind (the kernels do 64-byte
;;; vector stores that may run past the logical end).  MAKE-BUFFER
;;; returns the address of the first *usable* byte.

(defconstant +buffer-front-slack+ 64)
(defconstant +buffer-back-slack+ 192)

(defun make-buffer (size)
  "Allocate SIZE usable bytes, 64-byte aligned.  Release with FREE-BUFFER."
  (declare (type fixnum size))
  ;; The buffer is raw aligned memory.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((total
          (logandc2 (+ size +buffer-front-slack+ +buffer-back-slack+ 63) 63))
         (raw (%aligned-alloc 64 total)))
    (when (zerop (sb-sys:sap-int raw))
      (error "out of memory allocating a ~d byte buffer" size))
    (sb-sys:sap+ raw +buffer-front-slack+)))

(defun free-buffer (sap)
  "Release the buffer at SAP; a null SAP, never allocated, is ignored."
  (unless (zerop (sb-sys:sap-int sap))
    (%free (sb-sys:sap+ sap (- +buffer-front-slack+)))))


;;; Line counter
;;;
;;; The same idea as cat.c's line_buf, widened: the decimal digits of
;;; the counter sit right-aligned in a 32-byte field that ends in a tab,
;;; so printing a line number is one copy of the tail of that field.
;;; Numbers are at least 6 wide (blank padded) and grow leftward.
;;;
;;;   index  0 ................ 24 25 .... 30 31
;;;          (blank)                 digits   TAB
;;;
;;; Byte 32 holds the index of the leftmost digit.

(defconstant +counter-last-digit+ 30)
(defconstant +counter-tab+ 31)
(defconstant +counter-first-slot+ 32)
(defconstant +counter-min-width-index+ 25)   ; 6 digits: indices 25..30

(defstruct (line-counter (:copier nil)
                         (:constructor %make-line-counter (sap)))
  (sap (sb-sys:int-sap 0) :type sb-sys:system-area-pointer))

(defun make-line-counter (&optional (value 0))
  "A counter whose last printed number is VALUE (the next one is VALUE+1)."
  (let* ((sap (make-buffer 64))
         (lc (%make-line-counter sap))
         (done nil))
    (unwind-protect
         (progn
           (line-counter-set lc value)
           (sb-ext:finalize lc (lambda () (free-buffer sap)))
           (setf done t)
           lc)
      (unless done
        (free-buffer sap)))))

(defun free-line-counter (lc)
  "Release the foreign memory held by LC. Safe to call more than once."
  (declare (type line-counter lc)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-ext:cancel-finalization lc)
  (let ((sap (line-counter-sap lc)))
    (unless (zerop (sb-sys:sap-int sap))
      (setf (line-counter-sap lc) (sb-sys:int-sap 0))
      (free-buffer sap)))
  nil)

(defun line-counter-set (lc value)
  (declare (type line-counter lc)
           (type (integer 0 #.most-positive-fixnum) value))
  (let ((sap (line-counter-sap lc))
        (first +counter-last-digit+))
    (declare (type fixnum first))
    (dotimes (i +counter-tab+)
      (setf (sb-sys:sap-ref-8 sap i) 32))
    (setf (sb-sys:sap-ref-8 sap +counter-tab+) 9)
    (loop with v of-type fixnum = value
          for idx of-type fixnum downfrom +counter-last-digit+
          do (multiple-value-bind (q r) (truncate v 10)
               (setf (sb-sys:sap-ref-8 sap idx) (+ 48 r)
                     first idx
                     v q))
          until (zerop v))
    (setf (sb-sys:sap-ref-8 sap +counter-first-slot+) first)
    lc))

(declaim (inline counter-next))
(defun counter-next (sap)
  "Increment the number held in the counter field at SAP."
  (declare (type sb-sys:system-area-pointer sap)
           (optimize (speed 3) (safety 1)))
  (let ((e +counter-last-digit+)
        (first (sb-sys:sap-ref-8 sap +counter-first-slot+)))
    (declare (type fixnum e first))
    (loop
      (let ((c (sb-sys:sap-ref-8 sap e)))
        (cond ((< c 57)
               (setf (sb-sys:sap-ref-8 sap e) (1+ c))
               (return))
              (t
               (setf (sb-sys:sap-ref-8 sap e) 48)
               (decf e)
               (when (< e first)
                 (when (<= first 0)
                   (error "line counter overflow"))
                 ;; carried out of the top digit: grow by one place
                 (decf first)
                 (setf (sb-sys:sap-ref-8 sap first) 49
                       (sb-sys:sap-ref-8 sap +counter-first-slot+) first)
                 (return))))))
    nil))

;;; Reading 8 bytes right after one of them was stored on its own stalls, so
;;; the usual increment, of the last digit only, is done on the whole word that
;;; ends the field, which is then written to the output from the register.

(declaim (inline %counter-copy counter-emit))
(defun %counter-copy (sap out o)
  "Copy the printed form of the number at SAP to OUT at O; return the new O."
  (declare (type sb-sys:system-area-pointer sap out)
           (type fixnum o)
           (optimize (speed 3) (safety 1)))
  (loop with first of-type fixnum = (sb-sys:sap-ref-8 sap +counter-first-slot+)
        with start of-type fixnum = (min first +counter-min-width-index+)
        with len of-type fixnum = (- (1+ +counter-tab+) start)
        for k of-type fixnum from 0 below len by 8
        do (setf (sb-sys:sap-ref-64 out (+ o k))
                 (sb-sys:sap-ref-64 sap (+ start k)))
        finally (return (the fixnum (+ o len)))))

(defun counter-emit (sap out o)
  "Increment the counter at SAP and copy its printed form (number and
   tab) to OUT at byte offset O.  Returns the new offset.  May write up
   to 7 bytes past the printed form."
  (declare (type sb-sys:system-area-pointer sap out)
           (type fixnum o)
           (optimize (speed 3) (safety 1)))
  ;; The word holds bytes 24 to 31: digits, the last one at 30, and the tab.
  (let ((first (sb-sys:sap-ref-8 sap +counter-first-slot+))
        (word (sb-sys:sap-ref-64 sap 24)))
    (declare (type (unsigned-byte 8) first)
             (type (unsigned-byte 64) word))
    (cond
      ((and (>= first 24) (< (ldb (byte 8 48) word) 57))
       (let ((next (ldb (byte 64 0) (+ word (ash 1 48))))
             (start (min first +counter-min-width-index+)))
         (declare (type (integer 24 25) start))
         (setf (sb-sys:sap-ref-64 sap 24) next
               (sb-sys:sap-ref-64 out o) (ash next (* -8 (- start 24))))
         (the fixnum (+ o (- (1+ +counter-tab+) start)))))
      (t
       (counter-next sap)
       (%counter-copy sap out o)))))

(defun line-counter-next (lc)
  "Advance LC and return the string that would be printed for the new
   number, including the trailing tab (cat.c's next_line_num followed by
   line_num_print)."
  (counter-next (line-counter-sap lc))
  (line-counter-string lc))

(defun line-counter-string (lc)
  (let* ((sap (line-counter-sap lc))
         (first (sb-sys:sap-ref-8 sap +counter-first-slot+))
         (start (min first +counter-min-width-index+)))
    (let ((s (make-string (- (1+ +counter-tab+) start))))
      (dotimes (i (length s) s)
        (setf (char s i) (code-char (sb-sys:sap-ref-8 sap (+ start i))))))))

(defun line-counter-value (lc)
  ;; The counter digits are read through a raw pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with sap = (line-counter-sap lc)
        with first = (sb-sys:sap-ref-8 sap +counter-first-slot+)
        with v = 0
        for i from first to +counter-last-digit+
        do (setf v (+ (* v 10) (- (sb-sys:sap-ref-8 sap i) 48)))
        finally (return v)))

;;; common.cl ends here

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

;;; Library entry points that work on memory rather than file
;;; descriptors.  The command line program does not use them, but they
;;; make the formatting engine easy to exercise from a REPL and from
;;; the test suite.

;;; Code:

(in-package :cat.api)

(declaim (optimize (speed 3) (safety 1)))

#+(or cat-avx2 cat-avx512)
(defun %simd-enabled-p ()
  (let ((v (sb-ext:posix-getenv "CAT_NO_SIMD")))
    (or (null v) (zerop (length v)))))

#+cat-avx512
(defun avx512-usable-p ()
  "True when this binary has the AVX-512 kernels and the CPU it is
   running on can execute them (checked at run time, so a binary built
   on one machine still starts on another)."
  (and (%simd-enabled-p)
       (sb-simd-internals:avx512f-supported-p)
       (sb-simd-internals:avx512bw-supported-p)
       t))

#+cat-avx2
(defun avx2-usable-p ()
  (and (%simd-enabled-p)
       (sb-simd-internals:avx2-supported-p)
       t))

(defvar *cached-implementations* :unset)

(defun reset-implementation-cache ()
  "Clear the cached list of usable SIMD/generic implementations."
  (setf *cached-implementations* :unset))

(pushnew 'reset-implementation-cache sb-ext:*init-hooks*)
(pushnew 'reset-implementation-cache sb-ext:*save-hooks*)

(defun available-implementations ()
  "Kernels this binary has and this CPU can run, the slowest first."
  (let ((cached *cached-implementations*))
    (if (eq cached :unset)
        (setf *cached-implementations*
              (append (list :generic)
                      #+cat-avx2 (when (avx2-usable-p) (list :avx2))
                      #+cat-avx512 (when (avx512-usable-p) (list :avx512))))
        cached)))

(defun resolve-implementation (requested)
  "Map the user's choice (NIL for the best, or a kernel name) to a
   kernel that this build and this CPU can run."
  (let ((available (available-implementations)))
    (cond ((null requested) (car (last available)))
          ((member requested available) requested)
          (t (error "the ~(~a~) kernel is not available here" requested)))))

;; The output of FORMAT-OCTETS
(defstruct (sink (:copier nil) (:constructor make-sink (octets)))
  (octets (make-array 0 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)))
  (length 0 :type fixnum))

(defun %sink-room (sink extra)
  "Make SINK able to take EXTRA more bytes."
  (declare (type sink sink)
           (type fixnum extra))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((needed (+ (sink-length sink) extra))
        (capacity (length (sink-octets sink))))
    (when (> needed capacity)
      (let ((bigger (make-array (max (* 2 capacity) (+ needed 64))
                                :element-type '(unsigned-byte 8))))
        (replace bigger (sink-octets sink) :end2 (sink-length sink))
        (setf (sink-octets sink) bigger)))))

(defun %sink-drain (sink fmt)
  "Move what FMT has formatted into SINK."
  (declare (type sink sink)
           (type fmt fmt))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((k (fmt-out-len fmt)))
    (declare (type fixnum k))
    (when (> k 0)
      (%sink-room sink k)
      (sb-kernel:copy-ub8-from-system-area (fmt-out fmt) 0
                                           (sink-octets sink)
                                           (sink-length sink) k)
      (incf (sink-length sink) k)
      (setf (fmt-out-len fmt) 0))))

(defun %format-in-blocks (src block-size fmt in sink)
  "Run the bytes SRC through FMT, BLOCK-SIZE at a time, into SINK.

IN is a foreign buffer of BLOCK-SIZE bytes."
  (declare (type (simple-array (unsigned-byte 8) (*)) src)
           (type fixnum block-size)
           (type fmt fmt)
           (type sink sink))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with n of-type fixnum = (length src)
        for pos of-type fixnum from 0 below n by block-size
        for len of-type fixnum = (min block-size (- n pos))
        do (sb-kernel:copy-ub8-to-system-area src pos in 0 len)
           (loop with start of-type fixnum = 0
                 while (< start len)
                 do (setf start (format-block fmt in start len -1))
                    (%sink-drain sink fmt)))
  ;; a CR left over at the end goes out as it is
  (when (fmt-pending-cr fmt)
    (%sink-room sink 1)
    (setf (aref (sink-octets sink) (sink-length sink)) 13)
    (incf (sink-length sink))))

(defun %sink-result (sink)
  "Return the bytes collected in SINK, which is not to be used afterwards."
  (declare (type sink sink))
  ;; The new length is a boxed word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-kernel:%shrink-vector (sink-octets sink) (sink-length sink)))

(defun %format-with-config (config src bsize implementation newlines line)
  "Format SRC in blocks of BSIZE as CONFIG says, starting from the state
NEWLINES and LINE; return the bytes and the final NEWLINES."
  (declare (type (simple-array (unsigned-byte 8) (*)) src)
           (type fixnum bsize))
  ;; Buffers are raw memory.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fmt (make-fmt config :implementation implementation
                              :out-cap (* 64 1024))))
    (unwind-protect
         (let ((sink (make-sink (make-array (max 64 (+ (length src) 16))
                                            :element-type '(unsigned-byte 8))))
               (in (make-buffer bsize)))
           (unwind-protect
                (progn
                  (setf (fmt-newlines fmt) newlines)
                  (when (fmt-counter fmt)
                    (line-counter-set (fmt-counter fmt) line))
                  (%format-in-blocks src bsize fmt in sink)
                  (values (%sink-result sink) (fmt-newlines fmt)))
             (free-buffer in)))
      (free-fmt fmt))))

(defun format-octets (octets &key number nonblank squeeze ends vmode tabs
                               (implementation nil)
                               block-size
                               (newlines 0)
                               (line 0))
  "Format OCTETS as cat would with the given options and return
   (values BYTE-VECTOR NEWLINES).  NONBLANK implies NUMBER.  Input is
   delivered to the engine in BLOCK-SIZE chunks (up to +COPY-BUFFER-SIZE+
   if NIL), mimicking successive read(2) calls.  IMPLEMENTATION defaults to
   NIL (best available kernel).  NEWLINES (-1 mid-line, 0 at start after
   non-empty line, 1..2 consecutive blank lines) and LINE set the initial
   stream state."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (check-type block-size (or null (integer 1 #.most-positive-fixnum)))
  (let* ((impl (resolve-implementation implementation))
         (src (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                  octets
                  (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (n (length src))
         (max-bsize (max 1 n))
         (bsize (the fixnum (if block-size
                                (min block-size max-bsize)
                                (min max-bsize +copy-buffer-size+))))
         (config (make-cat-config :number (or number nonblank)
                                  :number-nonblank nonblank
                                  :squeeze-blank squeeze
                                  :show-ends ends
                                  :show-nonprinting vmode
                                  :show-tabs tabs)))
    (%format-with-config config src bsize impl newlines line)))

;;; api.cl ends here

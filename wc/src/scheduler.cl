;;; scheduler.cl
;;; Copyright (C) 2026  Arthur Miller

;;; Author: Arthur Miller <arthur.miller@live.com>
;;; Keywords:

;;; This program is free software; you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.

;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.

;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Multi-threaded and single-threaded scheduling over file descriptors.
;;; Provides `process-fd`, `process-fd-linear`, `process-fd-mt`, and pool
;;; management.

;;; Code:

#-sbcl
(error "This file requires SBCL compiler.")

(in-package :wordcount.api)

(declaim (optimize (speed 3) (safety 1)))

(defun worker-do-blocks (fd size blocks actual-buf-size my-tid nthreads
                         dispatch-mask char-mode implementation buf-sap)
  (declare (type fixnum fd size blocks actual-buf-size my-tid nthreads)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation)
           (type sb-sys:system-area-pointer buf-sap)
           (optimize (speed 3) (safety 1)))
  (let ((t-lines 0) (t-words 0) (t-chars 0))
    (declare (type fixnum t-lines t-words t-chars))
    (loop for block of-type fixnum from my-tid below blocks by nthreads
          do (let* ((offset (* block actual-buf-size))
                    (bytes-to-read (min actual-buf-size (- size offset)))
                    (read-offset (if (zerop block) offset (1- offset)))
                    (read-len
                     (if (zerop block) bytes-to-read (1+ bytes-to-read)))
                    (dest-sap
                     (if (zerop block) buf-sap (sb-sys:sap+ buf-sap -1))))
               (declare (type fixnum offset bytes-to-read read-offset read-len)
                        (type sb-sys:system-area-pointer dest-sap))
               (let ((n (the fixnum (sb-posix:pread fd dest-sap read-len
                                                    read-offset))))
                 (when (> n 0)
                   (let* ((actual-len (if (zerop block) n (1- n)))
                          (init-ws (if (zerop block)
                                       #xFF
                                       (let ((b (sb-sys:sap-ref-8 buf-sap -1)))
                                         (if (or (= b 32) (<= 9 b 13)) #xFF
                                             #x00))))
                          (init-ed (if (zerop block)
                                       0
                                       (let ((b (sb-sys:sap-ref-8 buf-sap -1)))
                                         (if (= b #xED) 1 0)))))
                     (declare (type fixnum actual-len)
                              (type (unsigned-byte 8) init-ws init-ed))
                     (multiple-value-bind (l w c)
                         (dispatch-kernel implementation dispatch-mask char-mode
                                          buf-sap actual-len init-ws init-ed)
                       (incf t-lines l)
                       (incf t-words w)
                       (incf t-chars c)))))))
    (values t-lines t-words t-chars)))

(defun shutdown-worker-pool ()
  "Shut down all worker threads and free allocated foreign memory."
  (consutils.pool:shutdown-pool))

(defun ensure-worker-pool (nthreads chunk-size)
  "Ensure the shared worker pool has at least (1- NTHREADS) workers and
CHUNK-SIZE buffers."
  (declare (type fixnum nthreads chunk-size))
  (consutils.pool:prewarm (max 0 (1- nthreads))
                          :buffer-size (max 64 chunk-size)
                          :pad-before 64
                          :pad-after 64))

(defun process-fd-linear (fd dispatch-mask char-mode implementation
                          &optional (buf-size +default-chunk-size+))
  (declare (type fixnum fd buf-size)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation))
  (let* ((actual-buf-size (max 64 buf-size))
         (alloc-size (round-up-64 (+ actual-buf-size 64)))
         (raw (sb-posix:aligned-alloc 64 alloc-size))
         (buf-sap (sb-sys:sap+ raw 64))
         (prev-ws #xFF)
         (prev-ed 0)
         (t-lines 0)
         (t-words 0)
         (t-chars 0)
         (t-bytes 0)
         (failure nil))
    (declare
     (type fixnum t-lines t-words t-chars t-bytes actual-buf-size alloc-size)
     (type (unsigned-byte 8) prev-ws prev-ed)
     (type sb-sys:system-area-pointer raw buf-sap))
    (unwind-protect
         (loop
           (let ((n (the fixnum
                         (sb-posix:posix-read fd buf-sap actual-buf-size))))
             (when (< n 0)
               (unless (= (errno) sb-posix:eintr)
                 (setf failure (strerror (errno)))
                 (return)))
             (when (= n 0) (return))
             (when (< n 0) (setf n 0))
             (incf t-bytes n)
             (when (and (> n 0) (> dispatch-mask 0))
               (multiple-value-bind (l w c)
                   (dispatch-kernel implementation dispatch-mask char-mode
                                    buf-sap n prev-ws prev-ed)
                 (incf t-lines l)
                 (incf t-words w)
                 (incf t-chars c)
                 (let ((last-b (sb-sys:sap-ref-8 buf-sap (1- n))))
                   (setf prev-ws
                         (if (or (= last-b 32) (<= 9 last-b 13)) #xFF #x00)
                         prev-ed (if (= last-b #xED) 1 0)))))))
      (sb-posix:alien-free raw))
    (values t-lines t-words t-chars t-bytes failure)))

(defun process-fd-mt (fd size nthreads dispatch-mask char-mode implementation
                      &optional (buf-size +default-chunk-size+))
  (declare (type fixnum fd size nthreads buf-size)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation))
  (sb-posix:posix-fadvise fd 0 size 2) ;; POSIX_FADV_SEQUENTIAL
  (let* ((actual-buf-size (max 64 buf-size))
         (blocks (the fixnum (ceiling size actual-buf-size)))
         (lines-vec
          (make-array nthreads :element-type 'fixnum :initial-element 0))
         (words-vec
          (make-array nthreads :element-type 'fixnum :initial-element 0))
         (chars-vec
          (make-array nthreads :element-type 'fixnum :initial-element 0)))
    (declare (type (simple-array fixnum (*)) lines-vec words-vec chars-vec))
    (multiple-value-bind (actual worker-err)
        (consutils.pool:run-parallel
         nthreads
         (lambda (tid actual-n buf-sap)
           (declare (type fixnum tid actual-n)
                    (type sb-sys:system-area-pointer buf-sap))
           (multiple-value-bind (l w c)
               (worker-do-blocks fd size blocks actual-buf-size
                                 tid actual-n dispatch-mask char-mode
                                 implementation buf-sap)
             (setf (aref lines-vec tid) l
                   (aref words-vec tid) w
                   (aref chars-vec tid) c)))
         :buffer-size actual-buf-size
         :pad-before 64
         :pad-after 64)
      (if worker-err
          (values 0 0 0 size worker-err)
          (let ((total-lines 0)
                (total-words 0)
                (total-chars 0))
            (declare (type fixnum total-lines total-words total-chars))
            (dotimes (i actual)
              (incf total-lines (aref lines-vec i))
              (incf total-words (aref words-vec i))
              (incf total-chars (aref chars-vec i)))
            (values total-lines total-words total-chars size nil))))))

(defun %seek-quietly (fd position)
  "Move FD to POSITION; ignore a failure."
  ;; The new offset is a signed word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (ignore-errors (sb-posix:lseek fd position sb-posix:seek-set)))

(defun %count-bytes-only (fd cur end implementation buf-size)
  "Return the counts of FD from CUR to END when only bytes are wanted."
  ;; Offsets are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (type fixnum fd)
           (type fixnum cur)
           (type fixnum end)
           (type fixnum buf-size))
  (let ((page-size 4096))
    (cond
      ((zerop (mod end page-size))
       ;; Handle /proc and /sys files and files ending at page boundary: Seek
       ;; to 1 page before EOF, then read linearly to EOF.
       (let* ((last (1- end))
              (high (- last (mod last page-size)))
              (bytes 0))
         (declare (type fixnum bytes))
         (if (< cur high)
             (progn (sb-posix:lseek fd high sb-posix:seek-set)
                    (setf bytes (- high cur)))
             (sb-posix:lseek fd cur sb-posix:seek-set))
         (multiple-value-bind (l w c b err)
             (process-fd-linear fd 0 nil implementation buf-size)
           (declare (ignore l w c))
           (when (/= fd 0)
             (%seek-quietly fd cur))
           (values 0 0 0 (the fixnum (+ bytes (the fixnum b))) err))))
      ;; Otherwise (size not a multiple of page size):
      (t
       (sb-posix:lseek fd (if (= fd 0) end cur) sb-posix:seek-set)
       (values 0 0 0 (- end cur) nil)))))

(defun %count-region (fd cur end mask char-mode implementation nthreads
                      buf-size)
  "Count what MASK asks for of FD from CUR to END."
  ;; Offsets are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (type fixnum fd)
           (type fixnum cur)
           (type fixnum end)
           (type (unsigned-byte 3) mask)
           (type fixnum nthreads)
           (type fixnum buf-size))
  (sb-posix:lseek fd cur sb-posix:seek-set)
  (if (<= nthreads 1)
      (multiple-value-prog1
          (process-fd-linear fd mask char-mode implementation buf-size)
        (when (/= fd 0)
          (%seek-quietly fd cur)))
      (multiple-value-prog1
          (process-fd-mt fd (- end cur) nthreads mask char-mode implementation
                         buf-size)
        (%seek-quietly fd (if (= fd 0) end cur)))))

(defun process-fd (fd dispatch-mask char-mode implementation nthreads
                   &optional (buf-size +default-chunk-size+))
  "Process FD using single-threaded linear stream reads or multi-threaded pread
blocks. Returns (VALUES LINES WORDS CHARS BYTES ERROR)."
  (declare (type fixnum fd)
           (type fixnum nthreads)
           (type fixnum buf-size)
           (type (unsigned-byte 3) dispatch-mask)
           (type (member nil :chars :chars-strict) char-mode)
           (type (member :generic :avx2 :avx512) implementation))
  (let ((cur (values (ignore-errors
                      (the fixnum (sb-posix:lseek fd 0 sb-posix:seek-cur)))))
        (end (values (ignore-errors
                      (the fixnum (sb-posix:lseek fd 0 sb-posix:seek-end))))))
    (declare (type (or null fixnum) cur)
             (type (or null fixnum) end))
    (cond
      ;; Seekable regular file
      ((and cur end (>= cur 0) (> end cur))
       ;; With no dispatch mask only the bytes matter.
       (if (zerop dispatch-mask)
           (%count-bytes-only fd cur end implementation buf-size)
           (%count-region fd cur end dispatch-mask char-mode implementation
                          nthreads buf-size)))
      ;; Empty file or already at EOF
      ((and cur end (>= cur 0) (= cur end)) (values 0 0 0 0 nil))
      ;; Non-seekable stream (stdin, pipes, sockets)
      (t (process-fd-linear fd dispatch-mask char-mode implementation
                            buf-size)))))

;;; scheduler.cl ends here

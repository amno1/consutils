;;; driver.cl
;;; Copyright (C) 2026  Arthur Miller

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

;;; Stream wrappers, wrap-write, and the run driver. Reads binary from
;;; in-file (or stdin), writes binary to stdout.

;;; Code:

(in-package :basenc)

(declaim (optimize (speed 3) (safety 1)))

;;; ---------------------------------------------------------------------------
;;; Binary stream helpers

(defun make-binary-stdin ()
  (sb-sys:make-fd-stream 0 :input t :element-type '(unsigned-byte 8)
                           :buffering :full :auto-close nil :name "basenc-stdin"))

(defun make-binary-stdout ()
  (sb-sys:make-fd-stream 1 :output t :element-type '(unsigned-byte 8)
                           :buffering :full :auto-close nil :name "basenc-stdout"))

;;; ---------------------------------------------------------------------------
;;; Fill buffer up to LENGTH bytes from STREAM (short only on EOF).

(defun read-fill (stream buffer)
  (declare (type (simple-array (unsigned-byte 8) (*)) buffer))
  (let* ((len (length buffer))
         (pos 0))
    (loop while (< pos len)
          do (let ((new-pos (read-sequence buffer stream :start pos)))
               (when (= new-pos pos)
                 (return))
               (setf pos new-pos)))
    pos))

;;; ---------------------------------------------------------------------------
;;; Wrap-write

(defun wrap-write (stream bytes wrap-column current-column)
  "Write BYTES to STREAM, breaking lines at WRAP-COLUMN chars. Returns the
   new column. WRAP-COLUMN=0 writes without wrapping."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type integer wrap-column current-column))
  (if (zerop wrap-column)
      (progn (write-sequence bytes stream) current-column)
      (let ((written 0)
            (col current-column)
            (len (length bytes)))
        (loop while (< written len)
              do (let ((to-write (min (- wrap-column col) (- len written))))
                   (if (zerop to-write)
                       (progn
                         (write-byte 10 stream)
                         (setf col 0))
                       (progn
                         (write-sequence bytes stream
                                         :start written
                                         :end (+ written to-write))
                         (incf col to-write)
                         (incf written to-write)))))
        col)))

;;; ---------------------------------------------------------------------------
;;; Cleaning input before decode

(defun clean-input (input encoding-type ignore-garbage)
  "Strip newlines (always) and, if IGNORE-GARBAGE, non-alphabet bytes.
   Retains `=' for padding encodings. Signals INVALID-INPUT on invalid
   byte when IGNORE-GARBAGE is false."
  (declare (type (simple-array (unsigned-byte 8) (*)) input))
  (let ((table (encoding-decode-table encoding-type))
        (has-pad (encoding-has-padding-p encoding-type))
        (result (make-array (length input) :element-type '(unsigned-byte 8)
                                           :adjustable t :fill-pointer 0)))
    (dotimes (i (length input))
      (let ((c (aref input i)))
        (cond
          ((= c 10) nil)                       ; '\n', always skip
          ((or (>= (aref table c) 0)           ; in alphabet
               (and has-pad (= c 61)))         ; '=' padding
           (vector-push-extend c result))
          (ignore-garbage nil)                 ; silently drop
          (t (error 'invalid-input)))))
    (coerce result '(simple-array (unsigned-byte 8) (*)))))

;;; ---------------------------------------------------------------------------
;;; Encode / decode paths

(defun run-encode (config in-stream out-stream)
  (let* ((encoder (encoder-for (basenc-config-encoding-type config)))
         (wrap (basenc-config-wrap-column config))
         (buf (make-array +enc-block-size+ :element-type '(unsigned-byte 8)))
         (col 0))
    (loop for n = (read-fill in-stream buf)
          while (plusp n)
          do (let* ((block (if (= n (length buf)) buf (subseq buf 0 n)))
                    (encoded (funcall encoder block)))
               (setf col (wrap-write out-stream encoded wrap col))))
    (when (and (plusp wrap) (plusp col))
      (write-byte 10 out-stream))))

(defun run-decode (config in-stream out-stream)
  (let* ((raw-size (* 1024 1024))
         (raw (make-array raw-size :element-type '(unsigned-byte 8)
                                   :adjustable t :fill-pointer 0))
         (chunk (make-array 65536 :element-type '(unsigned-byte 8))))
    ;; Read everything
    (loop for n = (read-fill in-stream chunk)
          while (plusp n)
          do (loop for i below n
                   do (vector-push-extend (aref chunk i) raw)))
    (let* ((cleaned (clean-input (coerce raw '(simple-array (unsigned-byte 8) (*)))
                                 (basenc-config-encoding-type config)
                                 (basenc-config-ignore-garbage config)))
           (decoder (decoder-for (basenc-config-encoding-type config)))
           (decoded (funcall decoder cleaned)))
      (write-sequence decoded out-stream))))

;;; ---------------------------------------------------------------------------
;;; Main run

(defun run (config &key (error-stream *error-output*))
  "Run basenc according to CONFIG. Returns exit status (0 or 1)."
  (let* ((infile (basenc-config-infile config))
         (close-in nil)
         (in-stream nil)
         (status 0))
    ;; Open input
    (if (string= infile "-")
        (setf in-stream (make-binary-stdin))
        (handler-case
            (setf in-stream (open infile :element-type '(unsigned-byte 8)
                                          :direction :input)
                  close-in t)
          (error (e)
            (format error-stream "~a: '~a': ~a~%" *program-name* infile e)
            (return-from run 1))))
    (unwind-protect
         (let ((out (make-binary-stdout)))
           (handler-case
               (progn
                 (if (basenc-config-decode config)
                     (run-decode config in-stream out)
                     (run-encode config in-stream out))
                 (finish-output out)
                 0)
             (invalid-input (e)
               (format error-stream "~a: ~a~%" *program-name*
                       (invalid-input-message e))
               (ignore-errors (finish-output error-stream))
               (setf status 1))
             (error (e)
               (format error-stream "~a: ~a~%" *program-name* e)
               (ignore-errors (finish-output error-stream))
               (setf status 1))))
      (when close-in (ignore-errors (close in-stream)))
      (values status))))

;;; driver.cl ends here

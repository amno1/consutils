;;; kernels/wrap.cl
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

;;; Line wrapping for the encoded text. (WRAP-LINES-xxx-SAP SRC N DST WIDTH COL)
;;; copies the N bytes at SRC to DST, putting a newline after every WIDTH bytes
;;; of the line, where COL is the number of bytes already on the current line.
;;; It returns the number of bytes written and the new column. As in GNU basenc
;;; a newline is only written when more text follows it, so the caller ends the
;;; output with one if the final column is not 0. DST needs room for N + ceil((N
;;; + COL) / WIDTH) bytes.

;;; Code:

(in-package :basenc.api)

(declaim (optimize (speed 3) (safety 1)))

(defmacro def-wrap-kernel (name copy)
  "Define NAME, wrapping with COPY, a macro (COPY SRC SRC-INDEX DST DST-INDEX
N)."
  `(defun ,name (src n dst width col)
     (declare (type sb-sys:system-area-pointer src dst)
              (type (and fixnum unsigned-byte) n col)
              (type (and fixnum (integer 1)) width)
              (optimize (speed 3) (safety 1))
              (sb-ext:muffle-conditions sb-ext:compiler-note))
     (let ((i 0) (o 0))
       (declare (type (and fixnum unsigned-byte) i o))
       ;; The previous call ended with a full line, its newline is due now.
       (when (and (= col width) (plusp n))
         (setf (sb-sys:sap-ref-8 dst 0) 10
               o 1
               col 0))
       (loop while (< i n)
             do (let ((take (min (- width col) (- n i))))
                  (declare (type (and fixnum unsigned-byte) take))
                  (,copy src i dst o take)
                  (incf i take)
                  (incf o take)
                  (incf col take)
                  (when (< i n)
                    (setf (sb-sys:sap-ref-8 dst o) 10)
                    (incf o)
                    (setf col 0))))
       (values o col))))

(defmacro copy-bytes-generic (src si dst di n)
  `(sb-kernel:system-area-ub8-copy ,src ,si ,dst ,di ,n))

(def-wrap-kernel wrap-lines-generic-sap copy-bytes-generic)

#+avx512vbmi
(progn
  (defmacro copy-bytes-512 (src si dst di n)
    "Copy N bytes with whole-vector moves: 64 bytes at a time, the last move
overlapping the one before it, or one masked move when N < 64."
    (let ((from (gensym "FROM"))
          (to (gensym "TO"))
          (k (gensym "K"))
          (j (gensym "J"))
          (mask (gensym "MASK")))
      `(let ((,from (sb-sys:sap+ ,src ,si))
             (,to (sb-sys:sap+ ,dst ,di))
             (,k ,n))
         (declare (type (and fixnum unsigned-byte) ,k))
         (if (>= ,k 64)
             (progn
               (loop for ,j of-type (and fixnum unsigned-byte) from 0 by 64
                     while (< (+ ,j 64) ,k)
                     do (setf (avx512bw:u8.64-sap-ref ,to ,j)
                              (avx512bw:u8.64-sap-ref ,from ,j)))
               (setf (avx512bw:u8.64-sap-ref ,to (- ,k 64))
                     (avx512bw:u8.64-sap-ref ,from (- ,k 64))))
             (let ((,mask (low-bits-mask ,k)))
               (setf (avx512bw:u8.64-sap-ref-masked ,mask ,to 0)
                     (avx512bw:u8.64-sap-ref-masked-z ,mask ,from 0)))))))

  (def-wrap-kernel wrap-lines-avx512-sap copy-bytes-512))

;;; kernels/wrap.cl ends here

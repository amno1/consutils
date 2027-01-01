;;; api.cl -- line numbering for nl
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

;;; A NUMBERER holds the settings and the current state of nl.  Call
;;; START-NUMBERING first, then NUMBER-FD once for each input, and
;;; STOP-NUMBERING at the end.  nl treats all inputs as one document, so the
;;; current section, line number and count of empty lines continue from one
;;; file to the next.

;;; Code:

(in-package #:nl.api)

(declaim (optimize (speed 3) (safety 1)))

(defconstant +output-size+ (* 64 1024))
;; The number of bytes that are searched for newlines in one call.
(defconstant +batch+ 4096)
;; The size of the vectors that a line number and its blanks are copied from.
(defconstant +margin-size+ 64)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;; The constructor and accessors box the raw words.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (numberer (:copier nil))
    "Settings and current state of one run of nl."
    ;; A style is :ALL, :NONEMPTY, :NONE or a compiled regexp.
    (header :none)
    (body :nonempty)
    (footer :none)
    (start 1 :type (signed-byte 64))
    (increment 1 :type (signed-byte 64))
    (join 1 :type fixnum)
    (renumber t :type boolean)
    (format :rn :type (member :ln :rn :rz))
    (width 6 :type (integer 1 #x7fffffff))
    (separator (make-array 1 :element-type '(unsigned-byte 8)
                             :initial-element 9)
     :type octets)
    ;; An empty delimiter means that there are no sections.
    (delimiter (coerce #(92 58) 'octets) :type octets)
    ;; The slots below change while nl runs.
    (style :none)
    (registers nil)
    (number 1 :type (signed-byte 64))
    (overflow nil :type boolean)
    (blanks 0 :type fixnum)
    (digits (make-array 20 :element-type '(unsigned-byte 8)) :type octets)
    (out 1 :type fixnum)
    (buffer (sb-sys:int-sap 0) :type sb-sys:system-area-pointer)
    (fill 0 :type (integer 0 #.+output-size+))
    ;; Where the newlines of one batch of the input are.
    (newlines (make-array +batch+ :element-type '(unsigned-byte 32))
     :type (simple-array (unsigned-byte 32) (*)))
    ;; The current number and the separator, as they are written.  They are
    ;; kept from line to line, and the increment is added to the digits.  A
    ;; length of 0 means that they have to be written again.
    (margin (make-array +margin-size+ :element-type '(unsigned-byte 8))
     :type octets)
    (margin-length 0 :type (integer 0 #.+margin-size+))
    ;; Where the last digit of the number is in MARGIN.
    (last-digit 0 :type fixnum)
    ;; Spaces, for the lines without a number.
    (gap (make-array +margin-size+ :element-type '(unsigned-byte 8)
                                   :initial-element 32)
     :type octets)))


;;; Settings

(defun compile-style (pattern utf8)
  "Compile PATTERN and return a style that numbers the lines matching it.

PATTERN  holds the bytes of a basic regular expression.
UTF8     is true if the pattern and the input are UTF-8."
  (declare (type octets pattern))
  (compile-regexp pattern :utf8 utf8))

(defun %one-character-p (octets utf8)
  "Return true if OCTETS hold exactly one character.

UTF8 is true if OCTETS are UTF-8."
  (declare (type octets octets))
  ;; The decoded string is of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (= (length octets) 1)
      (and utf8
           (handler-case
               (= (length (sb-ext:octets-to-string
                           octets :external-format :utf-8))
                  1)
             (sb-int:character-decoding-error () nil)))))

(defun section-delimiter (octets utf8)
  "Return the section delimiter to use for OCTETS.

OCTETS  is the argument of -d.  A single character gets a colon after it.
UTF8    is true if OCTETS are UTF-8."
  (declare (type octets octets))
  (if (%one-character-p octets utf8)
      (concatenate 'octets octets #(58))
      octets))


;;; Output

(defun %flush (nl)
  "Write the buffered output.  If the write fails, stop NUMBER-FD."
  (declare (type numberer nl))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((errno (full-write (numberer-out nl) (numberer-buffer nl)
                           (numberer-fill nl))))
    (setf (numberer-fill nl) 0)
    (when errno
      (throw 'stop (values :write errno)))))

(declaim (inline %put-byte))
(defun %put-byte (nl byte)
  "Add BYTE to the output buffer."
  (declare (type numberer nl)
           (type (unsigned-byte 8) byte))
  (when (= (numberer-fill nl) +output-size+)
    (%flush nl))
  (setf (sb-sys:sap-ref-8 (numberer-buffer nl) (numberer-fill nl)) byte)
  (incf (numberer-fill nl)))

(defun %put-repeated (nl byte count)
  "Add BYTE to the output buffer COUNT times."
  (declare (type numberer nl)
           (type (unsigned-byte 8) byte)
           (type fixnum count))
  ;; The address is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((fill (numberer-fill nl)))
    (if (<= (+ fill count) +output-size+)
        (loop with buffer = (numberer-buffer nl)
              for i of-type fixnum from fill below (+ fill count)
              do (setf (sb-sys:sap-ref-8 buffer i) byte)
              finally (setf (numberer-fill nl) (+ fill count)))
        (loop repeat count
              do (%put-byte nl byte)))))

(declaim (inline %copy-bytes))
(defun %copy-bytes (from start to at count)
  "Copy COUNT bytes from FROM, starting at START, to TO, starting at AT."
  (declare (type sb-sys:system-area-pointer from)
           (type fixnum start)
           (type sb-sys:system-area-pointer to)
           (type fixnum at)
           (type fixnum count))
  ;; For short lines these loops are faster than MEMCPY.  The
  ;; last word overlaps the one before it, so that no byte loop is needed.
  (cond ((> count 128)
         (%memcpy (sb-sys:sap+ to at) (sb-sys:sap+ from start) count))
        ((>= count 8)
         (loop with last of-type fixnum = (- count 8)
               for i of-type fixnum from 0 below last by 8
               do (setf (sb-sys:sap-ref-64 to (+ at i))
                        (sb-sys:sap-ref-64 from (+ start i)))
               finally (setf (sb-sys:sap-ref-64 to (+ at last))
                             (sb-sys:sap-ref-64 from (+ start last)))))
        (t
         (loop for i of-type fixnum from 0 below count
               do (setf (sb-sys:sap-ref-8 to (+ at i))
                        (sb-sys:sap-ref-8 from (+ start i)))))))

(declaim (inline %put-sap))
(defun %put-sap (nl sap start end)
  "Add the bytes from START to END of SAP to the output.

If they are more than the buffer can hold, write them directly."
  (declare (type numberer nl)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start)
           (type fixnum end))
  (let ((count (- end start)))
    (declare (type fixnum count))
    (when (> (+ (numberer-fill nl) count) +output-size+)
      (%flush nl))
    (if (> count +output-size+)
        (let ((errno
                ;; A pointer is boxed when it is passed to a function.
                (locally
                    (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
                  (full-write (numberer-out nl) (sb-sys:sap+ sap start)
                              count))))
          (when errno
            (throw 'stop (values :write errno))))
        (progn
          (%copy-bytes sap start (numberer-buffer nl) (numberer-fill nl)
                       count)
          (incf (numberer-fill nl) count)))))

(defun %put-octets (nl octets start)
  "Add OCTETS to the output, starting at index START."
  (declare (type numberer nl)
           (type octets octets)
           (type fixnum start))
  (sb-sys:with-pinned-objects (octets)
    (%put-sap nl (sb-sys:vector-sap octets) start (length octets))))


;;; Numbers

(declaim (inline %render))
(defun %render (number digits)
  "Write the digits of NUMBER, without the sign, to the end of DIGITS.
Return the index of the first digit."
  (declare (type (signed-byte 64) number)
           (type octets digits))
  (loop with at of-type fixnum = (length digits)
        with left of-type (unsigned-byte 64) = (abs number)
        do (multiple-value-bind (quotient digit) (truncate left 10)
             (decf at)
             (setf (aref digits at) (+ 48 digit)
                   left quotient))
        until (zerop left)
        finally (return at)))

(defun %put-number (nl)
  "Add the line number and the separator to the output."
  (declare (type numberer nl))
  (let* ((number (numberer-number nl))
         (format (numberer-format nl))
         (digits (numberer-digits nl))
         (at (%render number digits))
         (sign (if (minusp number) 1 0))
         (used (+ sign (- (length digits) at)))
         (pad (max 0 (- (numberer-width nl) used))))
    (declare (type fixnum at))
    (when (eq format :rn)
      (%put-repeated nl 32 pad))
    (when (minusp number)
      (%put-byte nl 45))
    (when (eq format :rz)
      (%put-repeated nl 48 pad))
    (%put-octets nl digits at)
    (when (eq format :ln)
      (%put-repeated nl 32 pad))
    (%put-octets nl (numberer-separator nl) 0)))

;;; The number and the spaces are copied from a vector in whole words.  That
;;; is done for every line, so the number is not formatted from the start each
;;; time, and the increment is added to the digits that are already there.

(declaim (inline %put-margin))
(defun %put-margin (nl margin length)
  "Add the first LENGTH bytes of MARGIN to the output."
  (declare (type numberer nl)
           (type octets margin)
           (type (integer 0 #.+margin-size+) length))
  (when (> (+ (numberer-fill nl) +margin-size+) +output-size+)
    (%flush nl))
  ;; The bytes copied after LENGTH are overwritten by what comes next.
  (loop with buffer = (numberer-buffer nl)
        with fill of-type fixnum = (numberer-fill nl)
        for i of-type fixnum from 0 below length by 8
        do (setf (sb-sys:sap-ref-64 buffer (+ fill i))
                 (sb-kernel:%vector-raw-bits margin (ash i -3)))
        finally (setf (numberer-fill nl) (+ fill length))))

(declaim (inline %columns))
(defun %columns (nl)
  "Return how many columns a number and the separator take."
  (declare (type numberer nl))
  (+ (numberer-width nl)
     (length (the octets (numberer-separator nl)))))

(declaim (inline %margin-fits-p))
(defun %margin-fits-p (nl)
  "Return true if a number and the separator fit in the margin."
  (declare (type numberer nl))
  ;; A number is at most 20 bytes long.
  (<= (+ (max (numberer-width nl) 20)
         (length (the octets (numberer-separator nl))))
      +margin-size+))

(defun %place-number (nl first sign pad)
  "Write the number and the separator to the margin.

FIRST  is where the digits start in the digits vector of NL.
SIGN   is 1 if the number is negative and 0 if it is not.
PAD    is the number of columns to fill up to the width."
  (declare (type numberer nl)
           (type (integer 0 20) first)
           (type bit sign)
           (type fixnum pad))
  (let ((margin (numberer-margin nl))
        (digits (numberer-digits nl))
        (format (numberer-format nl))
        (end (+ sign pad (- 20 first))))
    (declare (type fixnum end))
    (fill margin (if (eq format :rz) 48 32))
    (when (= sign 1)
      (setf (aref margin (if (eq format :rn) pad 0)) 45))
    (replace margin digits
             :start1 (if (eq format :ln) sign (+ sign pad))
             :start2 first)
    (replace margin (numberer-separator nl) :start1 end)
    (setf (numberer-last-digit nl) (if (eq format :ln) (- end pad 1) (1- end))
          (numberer-margin-length nl)
          (+ end (length (numberer-separator nl))))))

(defun %render-margin (nl)
  "Write the line number and the separator to the margin."
  (declare (type numberer nl))
  (let ((first (%render (numberer-number nl) (numberer-digits nl)))
        (sign (if (minusp (numberer-number nl)) 1 0)))
    (declare (type (integer 0 20) first))
    (%place-number nl first sign
                   (max 0 (- (numberer-width nl) sign (- 20 first))))))

(declaim (inline %advance-margin))
(defun %advance-margin (nl)
  "Add the increment to the digits in the margin.

The number and the increment must not be negative.  Return false if the new
number does not fit to the left of the old one."
  (declare (type numberer nl))
  (loop with margin = (numberer-margin nl)
        with carry of-type (unsigned-byte 64) = (numberer-increment nl)
        for i of-type fixnum downfrom (numberer-last-digit nl)
        while (plusp carry)
        do (when (minusp i)
             (return nil))
           ;; A space to the left of the number counts as 0.
           (let ((sum (+ carry (max 0 (- (aref margin i) 48)))))
             (declare (type (unsigned-byte 64) sum))
             (when (< sum 10)
               (setf (aref margin i) (+ 48 sum))
               (return t))
             (multiple-value-bind (quotient digit) (truncate sum 10)
               (setf (aref margin i) (+ 48 digit)
                     carry quotient)))
        finally (return t)))

(declaim (inline %sum-fits-p))
(defun %sum-fits-p (number increment)
  "Return true if the sum of NUMBER and INCREMENT fits in 64 bits."
  (declare (type (signed-byte 64) number)
           (type (signed-byte 64) increment))
  (if (minusp increment)
      (>= number (- #.(- (ash 1 63)) increment))
      (<= number (- #.(1- (ash 1 63)) increment))))

(declaim (inline %next-number))
(defun %next-number (nl)
  "Go to the next line number."
  (declare (type numberer nl))
  (let ((number (numberer-number nl))
        (increment (numberer-increment nl)))
    (if (%sum-fits-p number increment)
        (setf (numberer-number nl)
              (sb-ext:truly-the (signed-byte 64) (+ number increment)))
        (setf (numberer-overflow nl) t))
    (unless (and (>= number 0)
                 (>= increment 0)
                 (plusp (numberer-margin-length nl))
                 (%advance-margin nl))
      (setf (numberer-margin-length nl) 0))))

(defun %number-line (nl)
  "Add the line number to the output and go to the next number."
  (declare (type numberer nl))
  ;; Overflow is an error only if we have to print the number.
  (when (numberer-overflow nl)
    (%flush nl)
    (throw 'stop :overflow))
  (cond ((%margin-fits-p nl)
         (when (zerop (numberer-margin-length nl))
           (%render-margin nl))
         (%put-margin nl (numberer-margin nl) (numberer-margin-length nl)))
        (t (%put-number nl)))
  (%next-number nl))

(defun %put-gap (nl)
  "Add the spaces that take the place of a number."
  (declare (type numberer nl))
  (let ((columns (%columns nl)))
    (if (<= columns +margin-size+)
        (%put-margin nl (numberer-gap nl) columns)
        (%put-repeated nl 32 columns))))


;;; Lines

(declaim (inline %delimiter-start-p))
(defun %delimiter-start-p (nl sap start end)
  "Return true if the line from START to END of SAP starts like a delimiter."
  (declare (type numberer nl)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start)
           (type fixnum end))
  (and (< start end)
       (let ((delimiter (numberer-delimiter nl)))
         (and (plusp (length delimiter))
              (= (sb-sys:sap-ref-8 sap start) (aref delimiter 0))))))

(defun %section (nl sap start end)
  "Check if the line from START to END of SAP is a section delimiter.
Return :HEADER, :BODY or :FOOTER if it is, and NIL if it is text."
  (declare (type numberer nl)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start)
           (type fixnum end))
  (let* ((delimiter (numberer-delimiter nl))
         (size (length delimiter))
         (length (- end start)))
    (declare (type fixnum length))
    (when (and (plusp size)
               (<= size length (* 3 size))
               (zerop (rem length size))
               (loop for i of-type fixnum below length
                     always (= (sb-sys:sap-ref-8 sap (+ start i))
                               (aref delimiter (rem i size)))))
      (case (truncate length size)
        (3 :header)
        (2 :body)
        (t :footer)))))

(defun %use-style (nl style)
  "Use STYLE to number the following lines."
  (declare (type numberer nl))
  (setf (numberer-style nl) style
        (numberer-registers nl) (and (not (symbolp style))
                                     (make-regexp-registers style))))

(defun %new-section (nl section)
  "Start SECTION.  Its delimiter line is printed as an empty line."
  (declare (type numberer nl))
  (%use-style nl (ecase section
                   (:header (numberer-header nl))
                   (:body (numberer-body nl))
                   (:footer (numberer-footer nl))))
  (when (numberer-renumber nl)
    (setf (numberer-number nl) (numberer-start nl)
          (numberer-overflow nl) nil
          (numberer-margin-length nl) 0))
  (%put-byte nl 10))

(declaim (inline %all-numbered-p))
(defun %all-numbered-p (nl emptyp)
  "Return true if the style :ALL numbers this line.
EMPTYP is true if the line is empty."
  (declare (type numberer nl))
  ;; Only every JOIN'th line in a run of empty lines gets a number.
  (cond ((< (numberer-join nl) 2) t)
        ((or (not emptyp)
             (= (incf (numberer-blanks nl)) (numberer-join nl)))
         (setf (numberer-blanks nl) 0)
         t)))

(declaim (inline %numbered-p))
(defun %numbered-p (nl sap start end)
  "Return true if the line from START to END of SAP gets a number."
  (declare (type numberer nl)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start)
           (type fixnum end))
  ;; The style is a keyword or a regexp.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((style (numberer-style nl)))
    (case style
      (:nonempty (< start end))
      (:all (%all-numbered-p nl (= start end)))
      (:none nil)
      (t (search-sap style sap start end start end end
                     (numberer-registers nl))))))

(declaim (inline %put-line))
(defun %put-line (nl sap start end next)
  "Add one line of SAP to the output, with a number if it gets one.

START  is where the text of the line starts.
END    is where the text ends.
NEXT   is where the next line starts.  It equals END if there is no newline."
  (declare (type numberer nl)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start)
           (type fixnum end)
           (type fixnum next))
  (let ((section (and (%delimiter-start-p nl sap start end)
                      (%section nl sap start end))))
    (cond (section (%new-section nl section))
          (t (if (%numbered-p nl sap start end)
                 (%number-line nl)
                 (%put-gap nl))
             (%put-sap nl sap start next)
             (when (= next end)
               (%put-byte nl 10))))))

(defun %put-lines (nl sap start end)
  "Number the lines from START to END of SAP and write them out."
  (declare (type numberer nl)
           (type sb-sys:system-area-pointer sap)
           (type fixnum start)
           (type fixnum end))
  (loop with line of-type fixnum = start
        with newlines = (numberer-newlines nl)
        for base of-type fixnum from start below end by +batch+
        do (loop for k of-type fixnum
                   below (simd-find-all-u8-sap
                          sap base (min end (+ base +batch+)) 10 newlines)
                 for newline of-type fixnum = (+ base (aref newlines k))
                 do (%put-line nl sap line newline (1+ newline))
                    (setf line (1+ newline)))
        finally (when (< line end)
                  (%put-line nl sap line end end)))
  (%flush nl))


;;; Running

(defun start-numbering (nl out)
  "Prepare NL for numbering.  OUT is the descriptor to write to."
  (declare (type numberer nl)
           (type fixnum out))
  ;; The buffer address is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%use-style nl (numberer-body nl))
  (setf (numberer-number nl) (numberer-start nl)
        (numberer-overflow nl) nil
        (numberer-margin-length nl) 0
        (numberer-blanks nl) 0
        (numberer-out nl) out
        (numberer-fill nl) 0
        (numberer-buffer nl) (alloc-pages +output-size+)))

(defun stop-numbering (nl)
  "Free the output buffer of NL."
  (declare (type numberer nl))
  ;; The buffer address is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%free (numberer-buffer nl))
  (setf (numberer-buffer nl) (sb-sys:int-sap 0)))

(defun number-fd (nl in)
  "Number the lines read from the descriptor IN.

Returns NIL, :OVERFLOW if a line number got too large, or :READ or :WRITE and
the errno of the call that failed."
  (declare (type numberer nl)
           (type fixnum in))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (catch 'stop
    (flet ((lines (sap start end eofp)
             (declare (ignore eofp))
             (%put-lines nl sap start end)
             nil))
      (declare (dynamic-extent #'lines))
      (let ((errno (nth-value 1 (stream-fd-lines
                                 in 10 #'lines
                                 :find-delim-backward
                                 #'simd-find-u8-sap-backward))))
        (when errno
          (values :read errno))))))

;;; api.cl ends here

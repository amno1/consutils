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

;;; Core du logic: duinfo accumulation, stat/lstat extraction, block-size and
;;; threshold parsing, gnulib human_readable formatting, fnmatch exclusions,
;;; time formatting, and quotearg quoting.

;;; Code:

(in-package :du.api)

(declaim (optimize (speed 3) (safety 1)))


;;; duinfo & stat extraction

(defconstant +time-min+ (- (expt 2 63)))

(deftype u64 () '(unsigned-byte 64))
(deftype s64 () '(signed-byte 64))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (duinfo (:copier nil))
    (size 0 :type s64)
    (inodes 0 :type (unsigned-byte 62))
    (tmax-sec +time-min+ :type s64)
    (tmax-nsec -1 :type (signed-byte 64))))

(defun duinfo-set (d size sec nsec)
  (setf (duinfo-size d) size
        (duinfo-inodes d) 1
        (duinfo-tmax-sec d) sec
        (duinfo-tmax-nsec d) nsec)
  d)

(defun duinfo-add (dst src)
  ;; Result is a boxed unsigned/signed word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (incf (duinfo-size dst) (duinfo-size src))
  (incf (duinfo-inodes dst) (duinfo-inodes src))
  (when (or (< (duinfo-tmax-sec dst) (duinfo-tmax-sec src))
            (and (= (duinfo-tmax-sec dst) (duinfo-tmax-sec src))
                 (< (duinfo-tmax-nsec dst) (duinfo-tmax-nsec src))))
    (setf (duinfo-tmax-sec dst) (duinfo-tmax-sec src)
          (duinfo-tmax-nsec dst) (duinfo-tmax-nsec src)))
  dst)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (stat-info (:copier nil))
    (dev 0 :type u64)
    (ino 0 :type u64)
    (nlink 0 :type u64)
    (mode 0 :type (unsigned-byte 32))
    (size 0 :type s64)
    (blocks 0 :type s64)
    (atime-sec 0 :type s64)
    (atime-nsec 0 :type s64)
    (mtime-sec 0 :type s64)
    (mtime-nsec 0 :type s64)
    (ctime-sec 0 :type s64)
    (ctime-nsec 0 :type s64)
    (is-dir-p nil :type boolean)
    (is-lnk-p nil :type boolean)
    (usable-size-p nil :type boolean)))

(defun %stat-info-from (sap)
  "Return the struct stat at SAP as a STAT-INFO."
  (declare (type sb-sys:system-area-pointer sap))
  ;; Struct fields are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((mode (sb-sys:sap-ref-32 sap 24))
         (type (logand mode #o170000)))
    (make-stat-info
     :dev (sb-sys:sap-ref-64 sap 0)
     :ino (sb-sys:sap-ref-64 sap 8)
     :nlink (sb-sys:sap-ref-64 sap 16)
     :mode mode
     :size (sb-sys:signed-sap-ref-64 sap 48)
     :blocks (sb-sys:signed-sap-ref-64 sap 64)
     :atime-sec (sb-sys:signed-sap-ref-64 sap 72)
     :atime-nsec (sb-sys:signed-sap-ref-64 sap 80)
     :mtime-sec (sb-sys:signed-sap-ref-64 sap 88)
     :mtime-nsec (sb-sys:signed-sap-ref-64 sap 96)
     :ctime-sec (sb-sys:signed-sap-ref-64 sap 104)
     :ctime-nsec (sb-sys:signed-sap-ref-64 sap 112)
     :is-dir-p (= type #o040000)
     :is-lnk-p (= type #o120000)
     :usable-size-p (or (= type #o100000) (= type #o120000)))))

(defun %dangling-link-p (path sap)
  "Return true if PATH is a symbolic link; SAP is room for its status."
  (declare (type sb-sys:system-area-pointer sap))
  (and (zerop (%lstat path sap))
       (= (logand (sb-sys:sap-ref-32 sap 24) #o170000) #o120000)))

(defun stat-entry (path deref-p)
  "Stat PATH (via stat if DEREF-P else lstat).
   Returns (VALUES STAT-INFO 0 NIL) on success,
   (VALUES NIL 0 :DANGLING) for a dangling symlink when DEREF-P is T,
   or (VALUES NIL ERRNO :ERROR) on failure."
  ;; Syscall wrappers box struct fields and errnos.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((buf (make-array +sizeof-stat+ :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (buf)
      (let ((sap (sb-sys:vector-sap buf)))
        (if (zerop (if deref-p (%stat path sap) (%lstat path sap)))
            (values (%stat-info-from sap) 0 nil)
            (let ((err (errno)))
              (if (and deref-p
                       (= err sb-posix:enoent)
                       (%dangling-link-p path sap))
                  (values nil 0 :dangling)
                  (values nil err :error))))))))


;;; Block size, threshold, and human_readable formatting

(defparameter *si-suffixes*
  '((#\K . 1) (#\k . 1) (#\M . 2) (#\G . 3) (#\T . 4)
    (#\P . 5) (#\E . 6) (#\Z . 7) (#\Y . 8) (#\R . 9) (#\Q . 10)))

(defun %suffix-info (suffix)
  "Return base, exponent, B-p and i-p of the size SUFFIX, or NIL if invalid."
  (declare (type cstring suffix))
  (if (zerop (length suffix))
      (values 1024 0 nil nil)
      (let ((letter (char suffix 0))
            (tail (subseq suffix 1)))
        (if (char= letter #\B)
            (and (zerop (length tail))
                 (values 1000 0 t nil))
            (let ((power (cdr (assoc letter *si-suffixes*))))
              (cond ((null power) nil)
                    ((string= tail "") (values 1024 power nil nil))
                    ((string= tail "B") (values 1000 power t nil))
                    ((string= tail "iB") (values 1024 power t t))))))))

(defun %scaled-value (str start end negative-p)
  "Return the number STR writes and what its suffix was like, or NIL.

START and END bound the digits, and NEGATIVE-P negates the result."
  (declare (type cstring str)
           (type fixnum start)
           (type fixnum end))
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((number (if (< start end)
                    (parse-integer str :start start :end end)
                    1))
        (suffix (subseq str end)))
    (multiple-value-bind (base power b-p i-p) (%suffix-info suffix)
      (when base
        (let ((value (* number (expt base power))))
          (values (if negative-p (- value) value)
                  (list :has-digits (< start end)
                        :has-suffix (plusp (length suffix))
                        :has-b b-p :has-i i-p)))))))

(defun %parse-scaled-integer (str &key allow-sign allow-bare-suffix)
  "Parse [+-]NUM[SUFFIX] where suffix is k/K/M/G/T/P/E/Z/Y/R/Q + optional iB/B.
   Returns (VALUES VALUE SUFFIX-INFO) or NIL on error."
  ;; Counts are arbitrary-precision integers: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (str)
    (let* ((len (length str))
           (sign (and allow-sign
                      (plusp len)
                      (find (char str 0) "+-")))
           (start (if sign 1 0))
           (end (or (position-if-not #'digit-char-p str :start start) len)))
      (cond
        ((zerop len) nil)
        ;; A suffix alone needs permission, and something there.
        ((and (= start end) (or (not allow-bare-suffix) (= end len))) nil)
        (t (%scaled-value str start end (eql sign #\-)))))))

(defun default-block-size ()
  (if (sb-ext:posix-getenv "POSIXLY_CORRECT") 512 1024))

(defun %block-size-spec (spec)
  "Return SPEC, or failing that what the environment says, or NIL."
  (let ((given (or spec
                   (sb-ext:posix-getenv "DU_BLOCK_SIZE")
                   (sb-ext:posix-getenv "BLOCK_SIZE")
                   (sb-ext:posix-getenv "BLOCKSIZE"))))
    (and given (cstr given))))

(defun %named-block-size (spec group)
  "Return the options if SPEC abbreviates human-readable or si, else NIL.

GROUP says to group digits."
  (declare (type cstring spec))
  (let ((names (remove-if-not
                (lambda (name)
                  (declare (type cstring name))
                  (and (<= (length spec) (length name))
                       (string= spec name :end2 (length spec))))
                '("human-readable" "si"))))
    (when (and names (null (cdr names)))
      (list :autoscale t :si t
            :base-1024 (string= (the cstring (first names))
                                "human-readable")
            :group group))))

(defun %numeric-block-size (spec group)
  "Return the block size SPEC writes and the options, or NIL if invalid."
  (declare (type cstring spec))
  ;; Block sizes are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (value info)
      (%parse-scaled-integer spec :allow-bare-suffix t)
    (when (and value (not (zerop value)))
      ;; A bare suffix asks for the suffix to be printed too.
      (let ((bare (and (not (getf info :has-digits))
                       (getf info :has-suffix))))
        (values value
                (list :autoscale nil
                      :si (and bare t)
                      :b-suffix (and bare (getf info :has-b))
                      :base-1024 (and bare (or (not (getf info :has-b))
                                               (getf info :has-i)))
                      :group group))))))

(defun parse-block-size (spec)
  "Parse -B / DU_BLOCK_SIZE / BLOCK_SIZE / BLOCKSIZE spec.
   Returns (VALUES BLOCK-SIZE OPTS-PLIST) or NIL on invalid spec."
  ;; Block sizes are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((spec (%block-size-spec spec)))
    (if (null spec)
        (values (default-block-size) nil)
        (let ((group (and (plusp (length spec))
                          (char= (char spec 0) #\'))))
          (when group
            (setf spec (subseq spec 1)))
          (let ((options (%named-block-size spec group)))
            (if options
                (values 1 options)
                (%numeric-block-size spec group)))))))

(defun parse-threshold (spec)
  "Parse -t / --threshold=SIZE.

Returns an integer, :NEG-ZERO for \"-0\", or NIL if invalid."
  ;; Thresholds are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (spec)
    (multiple-value-bind (val info) (%parse-scaled-integer spec :allow-sign t)
      (declare (ignore info))
      (cond ((null val) nil)
            ((and (zerop val)
                   (plusp (length spec))
                   (char= (char spec 0) #\-))
              :neg-zero)
            (t val)))))

(defparameter *power-letters* " KMGTPEZYRQ")

(defun %rounding (remainder divisor)
  "Classify REMAINDER, twice what is left over, against half of DIVISOR.

Returns 0 for exact, 1 below half, 2 for half and 3 above."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond ((< remainder divisor) (if (plusp remainder) 1 0))
        ((= remainder divisor) 2)
        (t 3)))

(defun %scale-down (amount tenths rounding base)
  "Divide by BASE once; return the new amount, tenths and rounding."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((r10 (+ (* (mod amount base) 10) tenths))
         (r2 (+ (* (mod r10 base) 2) (ash rounding -1))))
    (values (floor amount base)
            (floor r10 base)
            (cond ((< r2 base) (if (plusp (+ r2 rounding)) 1 0))
                  (t (+ 2 (if (< base (+ r2 rounding)) 1 0)))))))

(defun %round-to-tenth (amount tenths rounding)
  "Round up the tenth of AMOUNT, which is below 10.

Returns the amount, the tenths and rounding still pending, and the tenths to
print, or NIL for none."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (plusp rounding)
    (incf tenths)
    (setf rounding 0)
    (when (= tenths 10)
      (incf amount)
      (setf tenths 0)))
  (if (< amount 10)
      (values amount 0 0 tenths)
      (values amount tenths rounding nil)))

(defun %autoscale (amount tenths rounding base)
  "Divide by BASE until AMOUNT is below it.

Returns the amount, tenths, rounding, exponent and the tenths to print."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (> base amount)
      (values amount tenths rounding 0 nil)
      (let ((exponent 0)
            (limit (1- (length *power-letters*))))
        (loop do (multiple-value-setq (amount tenths rounding)
                   (%scale-down amount tenths rounding base))
                 (incf exponent)
              while (and (<= base amount) (< exponent limit)))
        (if (< amount 10)
            (multiple-value-bind (amount tenths rounding shown)
                (%round-to-tenth amount tenths rounding)
              (values amount tenths rounding exponent shown))
            (values amount tenths rounding exponent nil)))))

(defun %block-exponent (block-size base)
  "Return the power of BASE that BLOCK-SIZE reaches."
  ;; Block sizes are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with limit = (1- (length *power-letters*))
        with exponent = 0
        with power = 1
        while (< power block-size)
        do (setf power (* power base))
           (incf exponent)
        until (= exponent limit)
        finally (return exponent)))

(defun %write-suffix (out exponent opts)
  "Write to OUT the unit suffix of EXPONENT, as OPTS asks."
  ;; Options come as a property list.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((base-1024 (getf opts :base-1024)))
    (when (plusp exponent)
      (write-char (if (and (not base-1024) (= exponent 1))
                      #\k
                      (char *power-letters* exponent))
                  out))
    (when (getf opts :b-suffix)
      (when (and base-1024 (plusp exponent))
        (write-char #\i out))
      (write-char #\B out))))

(defun %write-amount (amount shown-tenths exponent opts block-size)
  "Return the text of AMOUNT with SHOWN-TENTHS and its suffix.

EXPONENT is -1 if the amount was not scaled."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-output-to-string (out)
    (write-string (princ-to-string amount) out)
    (when shown-tenths
      (format out ".~d" shown-tenths))
    (when (getf opts :si)
      (%write-suffix out
                     (if (< exponent 0)
                         (%block-exponent
                          block-size (if (getf opts :base-1024) 1024 1000))
                         exponent)
                     opts))))

(defun human-readable (n opts to-block-size)
  "Convert byte/inode count N to human-readable string (gnulib human_ceiling)."
  ;; Counts are arbitrary-precision integers: generic arithmetic is intended.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((autoscale (getf opts :autoscale))
         (base (if (getf opts :base-1024) 1024 1000))
         (divisor (max 1 to-block-size))
         (r10 (* (mod n divisor) 10))
         (amount (floor n divisor))
         (tenths (floor r10 divisor))
         (rounding (%rounding (* (mod r10 divisor) 2) divisor))
         (exponent -1)
         (shown nil))
    (when autoscale
      (multiple-value-setq (amount tenths rounding exponent shown)
        (%autoscale amount tenths rounding base)))
    (when (plusp (+ tenths rounding))
      (incf amount)
      (when (and autoscale
                 (= amount base)
                 (< exponent (1- (length *power-letters*))))
        (incf exponent)
        (setf shown 0
              amount 1)))
    (%write-amount amount shown exponent opts to-block-size)))


;;; Exclude patterns (fnmatch) and Time formatting

(defun %tail-matches-p (pattern path)
  "Return true if PATTERN matches PATH from its start or after a slash."
  (declare (type cstring path))
  (or (zerop (%fnmatch pattern path 0))
      (loop for i from 0 below (1- (length path))
              thereis (and (char= (char path i) #\/)
                           (zerop (%fnmatch pattern (subseq path (1+ i)) 0))))))

(defun excluded-file-name-p (patterns path)
  "Return T if one of the wildcard PATTERNS matches PATH or a tail of it."
  (with-cstrings (path)
    (and (some (lambda (pattern) (%tail-matches-p pattern path)) patterns)
         t)))

(defun %write-zone (out offset)
  "Write to OUT the +hhmm form of the UTC OFFSET in seconds."
  ;; The offset is a signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((total (abs offset)))
    (format out "~c~2,'0d~2,'0d"
            (if (minusp offset) #\- #\+)
            (floor total 3600)
            (floor (mod total 3600) 60))))

(defun %strftime-end (format start)
  "Return the end of the strftime directive at START of FORMAT."
  (declare (type cstring format)
           (type fixnum start))
  (let* ((len (length format))
         (end (or (position-if-not (lambda (c) (find c "-_0+^#"))
                                   format :start (1+ start))
                  len)))
    (setf end (or (position-if-not #'digit-char-p format :start end) len))
    (when (and (< end len) (find (char format end) "EO"))
      (incf end))
    (min len (1+ end))))

(defun %write-strftime (out chunk buffer tm)
  "Write to OUT what strftime makes of CHUNK and the struct tm at TM.

BUFFER is a pinned work area of 256 bytes."
  (declare (type simple-string chunk)
           (type (simple-array (unsigned-byte 8) (*)) buffer)
           (type sb-sys:system-area-pointer tm))
  ;; Sizes are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; The # in front tells an empty result from a failure.
  (let ((n (%strftime (sb-sys:vector-sap buffer) 256
                      (concatenate 'string "#" chunk) tm)))
    (if (plusp n)
        (write-string (system-string (subseq buffer 1 n) (1- n)) out)
        (write-string chunk out))))

(defun %write-time (out format nsec buffer tm)
  "Write to OUT the time at TM and NSEC as FORMAT says."
  (declare (type cstring format)
           (type sb-sys:system-area-pointer tm))
  ;; The nanoseconds and the zone offset are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with len = (length format)
        with offset = (sb-sys:signed-sap-ref-64 tm 40)
        with i of-type fixnum = 0
        while (< i len)
        do (let ((c (char format i))
                 (next (and (< (1+ i) len) (char format (1+ i)))))
             (cond
               ((char/= c #\%) (write-char c out) (incf i))
               ((eql next #\%) (write-char #\% out) (incf i 2))
               ((eql next #\N) (format out "~9,'0d" nsec) (incf i 2))
               ((eql next #\z) (%write-zone out offset) (incf i 2))
               (t (let ((end (%strftime-end format i)))
                    (%write-strftime out (subseq format i end) buffer tm)
                    (setf i end)))))))

(defun format-time (format sec nsec)
  "Format (SEC, NSEC) for --time using FORMAT (with %N and strftime)."
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (format)
    (let ((time-buf (make-array 8 :element-type '(unsigned-byte 8)))
          (tm-buf (make-array +sizeof-tm+ :element-type '(unsigned-byte 8)))
          (buffer (make-array 256 :element-type '(unsigned-byte 8))))
      (sb-sys:with-pinned-objects (time-buf tm-buf buffer)
        (let ((time (sb-sys:vector-sap time-buf))
              (tm (sb-sys:vector-sap tm-buf)))
          (%tzset)
          (setf (sb-sys:signed-sap-ref-64 time 0) sec)
          (if (sb-sys:sap= (%localtime-r time tm) (sb-sys:int-sap 0))
              (princ-to-string sec)
              (with-output-to-string (out)
                (%write-time out format nsec buffer tm))))))))

;;; api.cl ends here

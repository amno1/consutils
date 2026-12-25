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

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (duinfo (:copier nil))
    (size 0 :type integer)
    (inodes 0 :type (unsigned-byte 62))
    (tmax-sec +time-min+ :type s64)
    (tmax-nsec -1 :type (signed-byte 64))))

(defun duinfo-reset (d)
  "Reset D to zero size and inodes with minimum timestamp, returning D."
  (setf (duinfo-size d) 0
        (duinfo-inodes d) 0
        (duinfo-tmax-sec d) +time-min+
        (duinfo-tmax-nsec d) -1)
  d)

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

;; Offsets 16/20 (st_nlink), 64 (st_blocks), and 104/112 (st_ctime) target
;; Linux LP64 struct stat; remaining fields reuse conslib.common.
(defun %stat-info-from (sap &optional st)
  "Fill ST (allocating a STAT-INFO when NIL) from struct stat at SAP."
  (declare (type sb-sys:system-area-pointer sap)
           (type (or null stat-info) st))
  ;; Struct fields are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((info (or st (make-stat-info)))
         (mode (st-mode sap))
         (type (logand mode +s-ifmt+)))
    (setf (stat-info-dev info) (st-dev sap)
          (stat-info-ino info) (st-ino sap)
          (stat-info-nlink info) #+x86-64 (sb-sys:sap-ref-64 sap 16)
                                 #-x86-64 (sb-sys:sap-ref-32 sap 20)
          (stat-info-mode info) mode
          (stat-info-size info) (st-size sap)
          (stat-info-blocks info) (sb-sys:signed-sap-ref-64 sap 64)
          (stat-info-atime-sec info) (st-atime-sec sap)
          (stat-info-atime-nsec info) (st-atime-nsec sap)
          (stat-info-mtime-sec info) (st-mtime-sec sap)
          (stat-info-mtime-nsec info) (st-mtime-nsec sap)
          (stat-info-ctime-sec info) (sb-sys:signed-sap-ref-64 sap 104)
          (stat-info-ctime-nsec info) (sb-sys:signed-sap-ref-64 sap 112)
          (stat-info-is-dir-p info) (= type +s-ifdir+)
          (stat-info-is-lnk-p info) (= type +s-iflnk+)
          (stat-info-usable-size-p info) (or (= type +s-ifreg+)
                                             (= type +s-iflnk+)))
    info))

(defun %status-at (dirfd name follow-p &optional st)
  "Return the status of NAME in the directory DIRFD, or NIL with the errno left
set.

Reuses ST when non-NIL."
  (declare (type (signed-byte 32) dirfd)
           (type string name)
           (type (or null stat-info) st))
  ;; The name is encoded by the foreign call.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((buffer (array sb-alien:unsigned-char
                                       #.+sizeof-stat+)))
    (let ((sap (sb-alien:alien-sap buffer)))
      (and (zerop (%fstatat dirfd name sap
                            (if follow-p 0 +at-symlink-nofollow+)))
           (%stat-info-from sap st)))))

(defun stat-entry (path deref-p &optional (dirfd +at-fdcwd+) st)
  "Stat PATH, relative to the directory DIRFD, following links if DEREF-P.
   Reuses ST when non-NIL.
   Returns (VALUES STAT-INFO 0 NIL) on success,
   (VALUES NIL 0 :DANGLING) for a dangling symlink when DEREF-P is T,
   or (VALUES NIL ERRNO :ERROR) on failure."
  (declare (type (signed-byte 32) dirfd)
           (type (or null stat-info) st))
  ;; The errno is boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((status (%status-at dirfd path deref-p st)))
    (if status
        (values status 0 nil)
        (let* ((err (errno))
               (link (and deref-p
                          (= err sb-posix:enoent)
                          (%status-at dirfd path nil st))))
          (if (and link (stat-info-is-lnk-p link))
              (values nil 0 :dangling)
              (values nil err :error))))))

;;; Block size, threshold, and human-readable formatting

(defparameter *human-options* '(:autoscale t :si t :base-1024 t)
  "The options of -h.")

(defparameter *si-options* '(:autoscale t :si t :base-1024 nil)
  "The options of --si.")

(defun %number-start (string signed-p)
  "Return the radix, the first digit and the sign of the number in STRING.

SIGNED-P allows a minus sign.  The radix is NIL if the sign is not allowed."
  (declare (type cstring string))
  (let* ((len (length string))
         (i (or (position-if-not (lambda (c) (whitespace-char-p c :ascii))
                                 string)
                len))
         (sign (and (< i len)
                    (case (char string i) ((#\+ #\-) (char string i))))))
    (when sign (incf i))
    (cond ((and (eql sign #\-) (not signed-p)) (values nil 0 nil))
          ((and (< (+ i 2) len)
                (char= (char string i) #\0)
                (char-equal (char string (1+ i)) #\x)
                (hex-digit-char-p (char string (+ i 2))))
           (values 16 (+ i 2) sign))
          ((and (< i len) (char= (char string i) #\0)) (values 8 i sign))
          (t (values 10 i sign)))))

(defun %suffix-scale (string at suffixes)
  "Return the factor of the suffix of STRING at AT and where it ends, or NIL.

SUFFIXES are the letters allowed; a 0 among them allows B and iB after one."
  (declare (type cstring string)
           (type fixnum at)
           (type simple-string suffixes))
  ;; Factors are bignums.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((c (char string at))
         (power (case c
                  ((#\k #\K) 1) ((#\M #\m) 2) ((#\G #\g) 3) ((#\T #\t) 4)
                  (#\P 5) (#\E 6) (#\Z 7) (#\Y 8) (#\R 9) (#\Q 10)))
         (next (and (< (1+ at) (length string)) (char string (1+ at))))
         (base 1024)
         (end (1+ at)))
    (cond ((not (find c suffixes)) nil)
          (power
           (when (find #\0 suffixes)
             (cond ((and (eql next #\i)
                         (< (+ at 2) (length string))
                         (char= (char string (+ at 2)) #\B))
                    (setf end (+ at 3)))
                   ((or (eql next #\B) (eql next #\D))
                    (setf base 1000 end (+ at 2)))))
           (values (expt base power) end))
          (t (let ((factor (case c (#\b 512) (#\B 1024) (#\c 1) (#\w 2))))
               (and factor (values factor end)))))))

(defun %xstrtol (string suffixes signed-p)
  "Read the number STRING as gnulib's xstrtol does, with the SUFFIXES.

Returns the value and NIL, or NIL, one of :INVALID, :SUFFIX and :OVERFLOW,
and what number was read.  SIGNED-P says the value is signed."
  (declare (type cstring string)
           (type simple-string suffixes))
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (multiple-value-bind (radix start sign) (%number-start string signed-p)
    (unless radix
      (return-from %xstrtol (values nil :invalid)))
    (let* ((len (length string))
           (end (or (position-if-not
                     (lambda (c)
                       (and (ascii-char-p c) (digit-char-p c radix)))
                     string :start start)
                    len))
           (value (cond ((< start end)
                         (parse-integer string :start start :end end
                                               :radix radix))
                        ((and (plusp len) (find (char string 0) suffixes))
                         (setf end 0)
                         1)
                        (t (return-from %xstrtol (values nil :invalid))))))
      (when (eql sign #\-)
        (setf value (- value)))
      (when (< end len)
        (multiple-value-bind (factor after)
            (%suffix-scale string end suffixes)
          (unless (and factor (= after len))
            (return-from %xstrtol (values nil :suffix value)))
          (setf value (* value factor))))
      (if (if signed-p
              (<= (- (ash 1 63)) value (1- (ash 1 63)))
              (< value (ash 1 64)))
          (values value nil)
          (values nil :overflow (1- (ash 1 64)))))))

(defun default-block-size ()
  (if (sb-ext:posix-getenv "POSIXLY_CORRECT") 512 1024))

(defun %block-size-spec (spec)
  "Return SPEC if it is given, otherwise the value from the environment, or
NIL."
  (let ((given (or spec
                   (sb-ext:posix-getenv "DU_BLOCK_SIZE")
                   (sb-ext:posix-getenv "BLOCK_SIZE")
                   (sb-ext:posix-getenv "BLOCKSIZE"))))
    (and given (cstr given))))

(defun %named-block-size (spec group)
  "Return the options if SPEC abbreviates human-readable or si, else NIL.

GROUP says to group digits."
  (declare (type cstring spec))
  (multiple-value-bind (base-1024 problem)
      (argmatch spec '(("human-readable" . t) ("si" . nil)))
    (unless problem
      (list :autoscale t :si t :base-1024 base-1024 :group group))))

(defun %suffix-options (spec group)
  "Return the printing options of the block size SPEC; GROUP groups digits."
  (declare (type cstring spec))
  ;; A suffix given without a number means that it should be printed.
  (let* ((digit (position-if (lambda (c) (decimal-digit-char-p c :ascii))
                             spec))
         (len (length spec))
         (bare (and (not digit) (plusp len)))
         (b (and bare (char= (char spec (1- len)) #\B))))
    (list :autoscale nil
          :si bare
          :b-suffix b
          :base-1024 (and bare
                          (or (not b)
                              (and (> len 1)
                                   (char= (char spec (- len 2)) #\i))))
          :group group)))

(defun parse-block-size (spec)
  "Parse -B / DU_BLOCK_SIZE / BLOCK_SIZE / BLOCKSIZE spec.

Returns the block size and the printing options, or NIL, NIL, one of
:INVALID, :SUFFIX and :OVERFLOW, and the block size GNU is left with if the
spec came from the environment."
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
                (multiple-value-bind (value problem partial)
                    (%xstrtol spec "eEgGkKmMpPtTyYzZ0" nil)
                  (cond ((eql (or value partial) 0)
                         (values nil nil :invalid (default-block-size)))
                        (problem
                         (values nil nil problem
                                 (or partial (default-block-size))))
                        (t (values value
                                   (%suffix-options spec group)))))))))))

(defun parse-threshold (spec)
  "Parse -t / --threshold=SIZE.

Returns an integer or :NEG-ZERO for \"-0\", or NIL and :INVALID, :SUFFIX or
:OVERFLOW."
  ;; Thresholds are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (spec)
    (multiple-value-bind (value problem)
        (%xstrtol spec "kKmMGTPEZYRQ0" t)
      (cond (problem (values nil problem))
            ((and (zerop value) (char= (char spec 0) #\-)) :neg-zero)
            (t value)))))

(defun parse-depth (spec)
  "Return the depth --max-depth=SPEC asks for, or NIL if it is none."
  ;; Depths are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (spec)
    (let ((value (%xstrtol spec "" t)))
      (and value (>= value 0) value))))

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

(defun %write-amount (amount shown-tenths exponent opts block-size
                      &optional decimal-cache)
  "Return the text of AMOUNT with SHOWN-TENTHS and its suffix.

EXPONENT is -1 if the amount was not scaled."
  ;; Counts are arbitrary-precision integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-output-to-string (out)
    (let ((digits (princ-to-string amount)))
      (write-string (if (getf opts :group)
                        (group-digits digits)
                        digits)
                    out))
    (when shown-tenths
      (write-string (cached-decimal-point decimal-cache) out)
      (format out "~d" shown-tenths))
    (when (getf opts :si)
      (%write-suffix out
                     (if (< exponent 0)
                         (%block-exponent
                          block-size (if (getf opts :base-1024) 1024 1000))
                         exponent)
                     opts))))

(defun human-readable (n opts to-block-size &optional decimal-cache)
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
    (%write-amount amount shown exponent opts to-block-size decimal-cache)))


;;; Exclude patterns (fnmatch) and Time formatting

(defun %matches-tail-p (pattern path &optional (end (1- (length path))))
  "Return true if PATTERN matches PATH from its start or after a slash.

Both are bytes ended by a NUL; END is the index of PATH's NUL byte."
  (declare (type (simple-array (unsigned-byte 8) (*)) pattern path)
           (type fixnum end))
  ;; Pointers into the vectors are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-sys:with-pinned-objects (pattern path)
    (let ((p (sb-sys:vector-sap pattern))
          (s (sb-sys:vector-sap path)))
      (or (zerop (%fnmatch p s 0))
          (loop for i fixnum from 0 below end
                thereis (and (= (aref path i) 47)
                             (/= (aref path (1+ i)) 47)
                             (zerop (%fnmatch p (sb-sys:sap+ s (1+ i))
                                              0))))))))

(defun %path-octets (path &optional buf)
  "Return (VALUES OCTETS END BUF) for NUL-terminated bytes of PATH."
  (declare (type string path)
           (type (or null (simple-array (unsigned-byte 8) (*))) buf))
  ;; Byte buffer reuse and string encoding.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((byte-mode (eq (name-external-format) :latin-1)))
    (if (if byte-mode
            (every (lambda (c) (< (char-code c) 256)) path)
            (every #'ascii-char-p path))
        (let* ((len (length path))
               (need (1+ len))
               (vec (if (and buf (>= (length buf) need))
                        buf
                        (make-array (max 256 need)
                                    :element-type '(unsigned-byte 8)))))
          (loop for i fixnum from 0 below len
                do (setf (aref vec i) (char-code (char path i))))
          (setf (aref vec len) 0)
          (values vec len vec))
        (let ((vec (sb-ext:string-to-octets
                    path :external-format (if byte-mode :latin-1 :utf-8)
                         :null-terminate t)))
          (values vec (1- (length vec)) buf)))))

(defun %excludedp (patterns path &optional buf)
  "Return (VALUES EXCLUDED-P BUF) when one of PATTERNS matches PATH."
  (declare (type list patterns)
           (type string path)
           (type (or null (simple-array (unsigned-byte 8) (*))) buf))
  (if (null patterns)
      (values nil buf)
      (multiple-value-bind (bytes end new-buf) (%path-octets path buf)
        (values (loop for pattern in patterns
                      thereis (%matches-tail-p pattern bytes end))
                new-buf))))

(defun excluded-file-name-p (patterns path)
  "Return T if one of the wildcard PATTERNS matches PATH or a tail of it."
  (with-cstrings (path)
    (and (%excludedp
          (mapcar (lambda (pattern)
                    (sb-ext:string-to-octets
                     pattern :external-format (name-external-format)
                             :null-terminate t))
                  patterns)
          path)
         t)))

(defparameter *time-style-args*
  '(("full-iso" . "%Y-%m-%d %H:%M:%S.%N %z")
    ("long-iso" . "%Y-%m-%d %H:%M")
    ("iso"      . "%Y-%m-%d")))

(defun time-style-format (style)
  "Return the format of the time style STYLE, which is +FORMAT or a name that
may be abbreviated, or NIL and what is wrong with it."
  (declare (type string style))
  (with-cstrings (style)
    (if (and (plusp (length style)) (char= (char style 0) #\+))
        (values (subseq style 1) nil)
        (argmatch style *time-style-args*))))

(defun finish-du-config (config)
  "Apply to CONFIG what --summarize and --inodes imply, and return it."
  (declare (type du-config config))
  (when (du-config-summarize config)
    (setf (du-config-max-depth config) 0))
  (when (du-config-inodes config)
    (setf (du-config-block-size config) 1))
  config)

(defun %format-local-time (format sec nsec)
  "Return the local time (SEC, NSEC) as FORMAT says; TZSET must have run."
  (declare (type cstring format))
  ;; The times are boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((time (array sb-alien:long 1))
                        (tm (array sb-alien:unsigned-char #.+sizeof-tm+)))
    (let ((tm-sap (sb-alien:alien-sap tm)))
      (setf (sb-alien:deref time 0) sec)
      (if (sb-sys:sap= (%localtime-r (sb-alien:alien-sap time) tm-sap)
                       (sb-sys:int-sap 0))
          ;; If localtime_r rejects the time as out of range, we print the raw
          ;; epoch seconds.
          (princ-to-string sec)
          (with-output-to-string (out)
            (write-time-format out format tm-sap sec nsec))))))

(defun format-time (format sec nsec)
  "Format (SEC, NSEC) for --time using FORMAT, a format of date."
  ;; The times are boxed words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%tzset)
  (%format-local-time format sec nsec))

;;; api.cl ends here

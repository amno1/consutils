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

;;; System time queries, GNU nstrftime-compatible date formatting,
;;; POSIX MMDDhhmm[[CC]YY][.ss] parsing, and GNU parse-datetime parsing.

;;; Code:

(in-package :date.api)

(declaim (optimize (speed 3) (safety 1)))

(deftype sec () 'fixnum)
(deftype nsec () '(integer 0 999999999))

(defmacro with-sap-buffer ((sap size) &body body)
  "Bind SAP to a SIZE-byte scratch buffer on the stack; SIZE is a literal."
  (let ((buf (gensym "BUF")))
    `(sb-alien:with-alien ((,buf (array (sb-alien:unsigned 8) ,size)))
       (let ((,sap (sb-alien:alien-sap ,buf)))
         ,@body))))

(deftype small () '(integer -1000000000000 1000000000000))

(declaim (type (simple-array (unsigned-byte 32) (10)) *pow10*))
(sb-ext:defglobal *pow10*
    (make-array 10 :element-type '(unsigned-byte 32)
                   :initial-contents '(1 10 100 1000 10000 100000 1000000
                                       10000000 100000000 1000000000)))

(declaim (inline parse-int pow10))
(defun pow10 (n)
  (declare (type (integer 0 9) n))
  (aref (the (simple-array (unsigned-byte 32) (10)) *pow10*) n))

(defun parse-int (string &key (start 0) (end (length string)))
  "PARSE-INTEGER of the digits in STRING, saturating at a huge fixnum so that
   absurdly long numbers fail range checks instead of becoming bignums."
  (declare (type cstring string)
           (type fixnum start end))
  (let ((limit 1000000000000)
        (neg (and (< start end) (char= (char string start) #\-)))
        (i start))
    (declare (type fixnum i))
    (when (and (< i end) (or neg (char= (char string i) #\+)))
      (incf i))
    (loop while (and (< i end) (char= (char string i) #\0))
          do (incf i))
    (cond ((= i end) 0)
          ((> (- end i) 12) (if neg (- limit) limit))
          (t (let ((val (the (integer 0 1000000000000)
                             (parse-integer string :start i :end end))))
               (the small (if neg (- val) val)))))))


;;; Low-level time / stat / locale helpers

(declaim (ftype (function () (values (or null sec) (or sec errno) &optional))
                current-time)
         (ftype (function () (values sec sec &optional)) time-resolution)
         (ftype (function (sec sec) (values (or null errno) &optional))
                set-system-time)
         (ftype (function (cstring)
                          (values (or null sec) (or null sec) (or null errno)
                                  &optional))
                %file-mtime)
         (ftype
          (function ((integer 0 1000000000)) (values (integer 0 9) &optional))
          res-width)
         (ftype (function (cstring) (values simple-string &optional))
                %adjust-resolution))

(defun current-time ()
  "Return (VALUES SEC NSEC) from CLOCK_REALTIME."
  (with-sap-buffer (sap #.+sizeof-timespec+)
    (if (zerop (%clock-gettime +clock-realtime+ sap))
        (values (the sec (sb-sys:signed-sap-ref-64 sap 0))
                (the sec (sb-sys:signed-sap-ref-64 sap 8)))
        (values nil (errno)))))

(declaim (ftype (function () (values sec &optional)) now-seconds))
(defun now-seconds ()
  "Current CLOCK_REALTIME seconds, or 0 if the clock cannot be read."
  (or (current-time) 0))

(defun time-resolution ()
  "Return (VALUES SEC NSEC) from clock_getres(CLOCK_REALTIME)."
  (with-sap-buffer (sap #.+sizeof-timespec+)
    (if (zerop (%clock-getres +clock-realtime+ sap))
        (values (the sec (sb-sys:signed-sap-ref-64 sap 0))
                (the sec (sb-sys:signed-sap-ref-64 sap 8)))
        (values 0 1))))

(defun set-system-time (sec nsec)
  "Call clock_settime(CLOCK_REALTIME). Returns NIL on success, or ERRNO."
  (with-sap-buffer (sap #.+sizeof-timespec+)
    (setf (sb-sys:signed-sap-ref-64 sap 0) sec
          (sb-sys:signed-sap-ref-64 sap 8) nsec)
    (if (zerop (%clock-settime +clock-realtime+ sap))
        nil
        (errno))))

(defun %file-mtime (path)
  "Return (VALUES SEC NSEC NIL) for PATH's mtime, or (VALUES NIL NIL ERRNO)."
  (or (with-file-status (status path)
        (return-from %file-mtime
          (values (the sec (st-mtime-sec status))
                  (the sec (st-mtime-nsec status))
                  nil)))
      (values nil nil (errno))))

(defun res-width (res-nsec)
  "Number of decimal digits needed to display resolution RES-NSEC without loss."
  (loop with i of-type (integer 0 9) = 9
        with r of-type (integer 1 1000000000) = 1
        while (<= (* r 10) res-nsec)
        do (setf r (* r 10))
           (decf i)
        finally (return i)))

(defun %adjust-resolution (format)
  "Replace each \"%-N\" in FORMAT with \"%<res-width>N\"."
  (unless (search "%-N" format)
    (return-from %adjust-resolution (the simple-string format)))
  (multiple-value-bind (res-sec res-nsec) (time-resolution)
    (let* ((res (if (plusp res-sec) 1000000000 (min res-nsec 1000000000)))
           (w (digit-char (res-width (max res 0)))))
      (with-output-to-string (out)
        (loop with n of-type fixnum = (length format)
              with i of-type fixnum = 0
              while (< i n)
              do (let ((c (char format i)))
                   (cond
                     ((and (char= c #\%) (< (+ i 2) n)
                           (char= (char format (1+ i)) #\-)
                           (char= (char format (+ i 2)) #\N))
                      (write-char #\% out)
                      (write-char w out)
                      (write-char #\N out)
                      (incf i 3))
                     ((and (char= c #\%) (< (1+ i) n)
                           (char= (char format (1+ i)) #\%))
                      (write-string "%%" out)
                      (incf i 2))
                     (t (write-char c out)
                        (incf i)))))))))

(defvar *synced-tz* :uninitialized)

(defun %sync-tz (tz-val)
  "Update process TZ environment variable (unset if NIL) and sync tzset()."
  ;; sb-posix:setenv/unsetenv and getenv box strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if tz-val
      (sb-posix:setenv "TZ" tz-val 1)
      (sb-posix:unsetenv "TZ"))
  (%tzset)
  (setf *synced-tz* (or tz-val :unset)))

(defun %tz-equal-p (a b)
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (equal a b))

(defmacro with-tz (tzstring &body body)
  (let ((old-tz (gensym "OLD-TZ"))
        (tz-val (gensym "TZ-VAL")))
    `(let ((,tz-val ,tzstring)
           (,old-tz (sb-ext:posix-getenv "TZ")))
       (cond
         ((null ,tz-val)
          (unless (%tz-equal-p *synced-tz* (or ,old-tz :unset))
            (%tzset)
            (setf *synced-tz* (or ,old-tz :unset)))
          ,@body)
         ((and ,old-tz (%tz-equal-p ,tz-val ,old-tz))
          (unless (%tz-equal-p *synced-tz* ,tz-val)
            (%tzset)
            (setf *synced-tz* ,tz-val))
          ,@body)
         (t
          (unwind-protect
               (progn
                 (%sync-tz ,tz-val)
                 ,@body)
            (%sync-tz ,old-tz)))))))

(defmacro with-c-locale-time (enable &body body)
  "Run BODY with times in the C locale if ENABLE is true."
  (let ((old (gensym "OLD")))
    `(let ((,old (and ,enable (%setlocale +lc-time+ nil))))
       (when ,old
         (%setlocale +lc-time+ "C"))
       (unwind-protect (progn ,@body)
         (when ,old
           (%setlocale +lc-time+ ,old))))))

(defun default-date-format ()
  "Return locale's _DATE_FMT or the POSIX default \"%a %b %e %H:%M:%S %Z %Y\"."
  (let ((fmt (%nl-langinfo +nl-date-fmt+)))
    (if (and fmt (plusp (length fmt)))
        fmt
        "%a %b %e %H:%M:%S %Z %Y")))


;;; Formatting

(declaim (ftype (function (cstring sec nsec (or null cstring) t)
                          (values (or null simple-string) &optional))
                %format-date)
         (ftype (function ((signed-byte 32) (signed-byte 32) (signed-byte 32)
                           (signed-byte 32) (signed-byte 32) (signed-byte 32)
                           &optional (or null fixnum))
                          (values (or null fixnum) boolean &optional))
                %tm-to-epoch)
         (ftype (function (sec (or null cstring))
                          (values (or null (signed-byte 32))
                                  (or null (signed-byte 32))
                                  (or null (signed-byte 32))
                                  (or null (signed-byte 32))
                                  (or null (signed-byte 32))
                                  (or null (signed-byte 32))
                                  (or null (signed-byte 32))
                                  (or null (signed-byte 32)) &optional))
                %epoch-to-tm-fields)
         (ftype (function (cstring (or null cstring))
                          (values (or null sec) (or null nsec) boolean
                                  &optional))
                %parse-posix-time))

(defun %format-date (format sec nsec tzstring use-c-locale)
  "Format (SEC, NSEC) according to FORMAT in timezone TZSTRING."
  (declare (type cstring format)
           (type sec sec)
           (type nsec nsec))
  ;; The struct tm is passed as a boxed pointer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-tz tzstring
    (with-c-locale-time use-c-locale
      (with-sap-buffer (time-sap 8)
        (with-sap-buffer (tm-sap #.+sizeof-tm+)
          (setf (sb-sys:signed-sap-ref-64 time-sap 0) sec)
          (unless (sb-sys:sap= (%localtime-r time-sap tm-sap)
                               (sb-sys:int-sap 0))
            (with-output-to-string (out)
              (write-time-format out format tm-sap sec nsec))))))))


;;; POSIX time parsing: MMDDhhmm[[CC]YY][.ss]

(defun %tm-to-epoch (year month day hour min sec &optional (tz-offset nil))
  "Convert calendar fields (full YEAR, MONTH 1..12, DAY 1..31, HOUR, MIN, SEC)
   to epoch seconds via timegm (if TZ-OFFSET provided) or mktime, returning
   (VALUES EPOCH T) or (VALUES NIL NIL) if invalid calendar date."
  (with-sap-buffer (tm-sap #.+sizeof-tm+)
         (progn
           (dotimes (i +sizeof-tm+) (setf (sb-sys:sap-ref-8 tm-sap i) 0))
           (setf (sb-sys:signed-sap-ref-32 tm-sap 0) sec
                 (sb-sys:signed-sap-ref-32 tm-sap 4) min
                 (sb-sys:signed-sap-ref-32 tm-sap 8) hour
                 (sb-sys:signed-sap-ref-32 tm-sap 12) day
                 (sb-sys:signed-sap-ref-32 tm-sap 16) (1- month)
                 (sb-sys:signed-sap-ref-32 tm-sap 20) (- year 1900)
                 (sb-sys:signed-sap-ref-32 tm-sap 24) -1
                 (sb-sys:signed-sap-ref-32 tm-sap 32) (if tz-offset 0 -1))
           (let ((tval (the fixnum
                            (if tz-offset (%timegm tm-sap) (%mktime tm-sap)))))
             ;; Verify mktime/timegm didn't wrap an invalid day like Feb 30,
             ;; or move a time that daylight saving skips.  tm_wday /= -1
             ;; distinguishes valid 1969-12-31 23:59:59 UTC (-1) from failure.
             (if (and (or (/= tval -1)
                          (/= (sb-sys:signed-sap-ref-32 tm-sap 24) -1))
                      (or (> sec 59)
                          (and (= (sb-sys:signed-sap-ref-32 tm-sap 8) hour)
                               (= (sb-sys:signed-sap-ref-32 tm-sap 4) min)))
                      (= (sb-sys:signed-sap-ref-32 tm-sap 20) (- year 1900))
                      (= (sb-sys:signed-sap-ref-32 tm-sap 16) (1- month))
                      (= (sb-sys:signed-sap-ref-32 tm-sap 12) day))
                 (values (if tz-offset (- tval tz-offset) tval) t)
                 (values nil nil))))))

(defun %epoch-to-tm-fields (sec tzstring)
  "Return (VALUES YEAR MONTH DAY HOUR MIN SEC WDAY ISDST) for SEC in TZSTRING,
   or all NILs if localtime_r fails."
  ;; The struct tm pointer is compared against NULL.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-tz tzstring
    (with-sap-buffer (time-sap 8)
     (with-sap-buffer (tm-sap #.+sizeof-tm+)
       (setf (sb-sys:signed-sap-ref-64 time-sap 0) sec)
       (if (sb-sys:sap= (%localtime-r time-sap tm-sap) (sb-sys:int-sap 0))
           (values nil nil nil nil nil nil nil nil)
           (values (+ 1900 (sb-sys:signed-sap-ref-32 tm-sap 20))
                   (1+ (sb-sys:signed-sap-ref-32 tm-sap 16))
                   (sb-sys:signed-sap-ref-32 tm-sap 12)
                   (sb-sys:signed-sap-ref-32 tm-sap 8)
                   (sb-sys:signed-sap-ref-32 tm-sap 4)
                   (sb-sys:signed-sap-ref-32 tm-sap 0)
                   (sb-sys:signed-sap-ref-32 tm-sap 24)
                   (sb-sys:signed-sap-ref-32 tm-sap 32)))))))

(defun %parse-posix-time (str tzstring)
  "Parse MMDDhhmm[[CC]YY][.ss]. Returns (VALUES SEC NSEC T) or (VALUES NIL NIL
NIL)."
  (let* ((dot (position #\. str))
         (main (if dot (subseq str 0 dot) str))
         (ss-str (if dot (subseq str (1+ dot)) nil)))
    (when (and ss-str
               (or (/= (length ss-str) 2)
                   (not (every (lambda (c) (decimal-digit-char-p c :ascii))
                               ss-str))))
      (return-from %parse-posix-time (values nil nil nil)))
    (unless (and (case (length main) ((8 10 12) t))
                 (every (lambda (c) (decimal-digit-char-p c :ascii)) main))
      (return-from %parse-posix-time (values nil nil nil)))
    (let* ((mm (parse-int main :start 0 :end 2))
           (dd (parse-int main :start 2 :end 4))
           (hh (parse-int main :start 4 :end 6))
           (mi (parse-int main :start 6 :end 8))
           (ss (if ss-str (parse-int ss-str) 0))
           (year (ecase (length main)
                   (8 (or (nth-value 0 (%epoch-to-tm-fields (now-seconds)
                                                            tzstring))
                          (return-from %parse-posix-time
                            (values nil nil nil))))
                   (10 (let ((yy (parse-int main :start 8 :end 10)))
                         (if (>= yy 69) (+ 1900 yy) (+ 2000 yy))))
                   (12 (parse-int main :start 8 :end 12)))))
      (when (or (< mm 1) (> mm 12) (< dd 1) (> dd 31) (> hh 23) (> mi 59)
                (> ss 60))
        (return-from %parse-posix-time (values nil nil nil)))
      (with-tz tzstring
        (multiple-value-bind (epoch ok) (%tm-to-epoch year mm dd hh mi ss)
          (if ok
              (values epoch 0 t)
              (values nil nil nil)))))))


;;; GNU parse-datetime implementation

(defparameter *month-names*
  '(("january" . 1) ("jan" . 1) ("february" . 2) ("feb" . 2)
    ("march" . 3) ("mar" . 3) ("april" . 4) ("apr" . 4)
    ("may" . 5) ("june" . 6) ("jun" . 6) ("july" . 7) ("jul" . 7)
    ("august" . 8) ("aug" . 8) ("september" . 9) ("sep" . 9) ("sept" . 9)
    ("october" . 10) ("oct" . 10) ("november" . 11) ("nov" . 11)
    ("december" . 12) ("dec" . 12)))

(defparameter *weekday-names*
  '(("sunday" . 0) ("sun" . 0) ("monday" . 1) ("mon" . 1)
    ("tuesday" . 2) ("tue" . 2) ("tues" . 2) ("wednesday" . 3) ("wed" . 3)
    ("wednes" . 3)
    ("thursday" . 4) ("thu" . 4) ("thur" . 4) ("thurs" . 4)
    ("friday" . 5) ("fri" . 5) ("saturday" . 6) ("sat" . 6)))

(defparameter *tz-abbrevs*
  '(("gmt" . 0) ("ut" . 0) ("utc" . 0) ("z" . 0)
    ("est" . -18000) ("edt" . -14400) ("cst" . -21600) ("cdt" . -18000)
    ("mst" . -25200) ("mdt" . -21600) ("pst" . -28800) ("pdt" . -25200)
    ("cet" . 3600) ("cest" . 7200) ("eet" . 7200) ("eest" . 10800)
    ("wet" . 0) ("west" . 3600) ("jst" . 32400) ("ist" . 19800)))

(declaim (inline %ws-char-p))
(defun %ws-char-p (c)
  (declare (type character c))
  (whitespace-char-p c :ascii))

(declaim (type list *month-names* *weekday-names* *tz-abbrevs*)
         (ftype (function (cstring &optional fixnum fixnum)
                          (values (or null fixnum) (or null nsec) boolean
                                  &optional))
                %parse-epoch-string)
         (ftype (function (cstring)
                          (values (or null cstring) cstring &optional))
                %extract-inline-tz)
         (ftype (function (cstring)
                          (values (or null (integer -86400 86400)) &optional))
                %parse-tz-offset)
         (ftype (function (cstring)
                          (values (or null (integer 0 23)) &optional
                                  (or null (integer 0 59))
                                  (or null (integer 0 60)) (or null nsec)
                                  (or null (integer -86400 86400))))
                %parse-time-tok)
         (ftype (function (cstring)
                          (values (or null fixnum) (or null (integer 1 12))
                                  (or null (integer 1 31)) &optional))
                %parse-iso-date)
         (ftype (function (cstring fixnum)
                          (values (or null fixnum) &optional
                                  (or null (integer 1 12))
                                  (or null (integer 1 31))))
                %parse-slash-date)
         (ftype (function (cstring &optional fixnum fixnum)
                          (values list &optional))
                %tokenize-datetime)
         (ftype (function (cstring)
                          (values
                           (or null (cons keyword (cons (integer 1 3600)
                                                        null))) &optional))
                %unit-info)
         (ftype (function (cstring) (values (or null small) &optional))
                %signed-int-p)
         (ftype (function (cstring (or null cstring))
                          (values (or null sec) (or null nsec) boolean
                                  &optional))
                %parse-datetime))

(declaim (inline %trimmed-bounds))
(defun %trimmed-bounds (str start end)
  "Return where STR[START..END) begins and ends without the blanks around it."
  (declare (type cstring str)
           (type fixnum start end))
  (let ((ws (or (position-if-not #'%ws-char-p str :start start :end end)
                end)))
    (values ws
            (if (< ws end)
                (1+ (or (position-if-not #'%ws-char-p str
                                         :start ws :end end :from-end t)
                        ws))
                ws))))

(declaim (inline %epoch-seconds))
(defun %epoch-seconds (str start end)
  "Return the whole seconds the digits STR[START..END) give.  Return NIL if
they are not all digits, or are too many."
  (declare (type cstring str)
           (type fixnum start end))
  (when (%all-digits-p str start end)
    (let ((nz (loop for i of-type fixnum from start
                    while (and (< i end) (char= (char str i) #\0))
                    finally (return i))))
      (declare (type fixnum nz))
      (cond ((> (- end nz) 18) nil)
            ((= nz end) 0)
            (t (the (integer 0 999999999999999999)
                    (parse-integer str :start nz :end end)))))))

(declaim (inline %epoch-fraction))
(defun %epoch-fraction (str start end)
  "Return the nanoseconds the fraction digits STR[START..END) give, or NIL if
they are not all digits."
  (declare (type cstring str)
           (type fixnum start end))
  (loop with acc of-type (unsigned-byte 32) = 0
        with fdigits of-type (integer 0 9) = 0
        for i of-type fixnum from start below end
        for c = (char str i)
        unless (decimal-digit-char-p c :ascii)
          do (return nil)
        when (< fdigits 9)
          do (setf acc (+ (* acc 10) (- (char-code c) 48)))
             (incf fdigits)
        finally (return (if (plusp fdigits)
                            (the nsec (* acc (pow10 (- 9 fdigits))))
                            0))))

(defun %parse-epoch-string (str &optional (start 0) (end (length str)))
  "Parse @[-]SECONDS[.FRAC] (or [,FRAC]) in STR[START..END).
Returns (VALUES SEC NSEC T) or (VALUES NIL NIL NIL)."
  (declare (type cstring str)
           (type fixnum start end))
  (multiple-value-bind (ws we) (%trimmed-bounds str start end)
    (when (or (= ws we) (char/= (char str ws) #\@))
      (return-from %parse-epoch-string (values nil nil nil)))
    (let* ((sign (and (< (1+ ws) we) (find (char str (1+ ws)) "-+")))
           (pos (if sign (+ ws 2) (1+ ws)))
           (sep (or (position #\. str :start pos :end we)
                    (position #\, str :start pos :end we)))
           (sec (%epoch-seconds str pos (or sep we)))
           (nsec (%epoch-fraction str (if sep (1+ sep) we) we)))
      (cond ((not (and sec nsec)) (values nil nil nil))
            ((not (eql sign #\-)) (values sec nsec t))
            ((zerop nsec) (values (- sec) 0 t))
            (t (values (- (- sec) 1) (- 1000000000 nsec) t))))))

(defun %extract-inline-tz (str)
  "If STR begins with TZ=\"...\", return (VALUES TZ-VAL REST) else (VALUES NIL
STR)."
  (declare (type cstring str))
  (let* ((len (length str))
         (ws (or (position-if-not #'%ws-char-p str :end len) len)))
    (if (and (>= (- len ws) 5)
             (string= str "TZ=\"" :start1 ws :end1 (+ ws 4)))
        (let ((close (position #\" str :start (+ ws 4))))
          (if close
              (let ((rest-start (or (position-if-not #'%ws-char-p str
                                                     :start (1+ close)
                                                     :end len)
                                    len)))
                (values (subseq str (+ ws 4) close)
                        (subseq str rest-start)))
              (values nil str)))
        (values nil str))))

(defun %parse-uint-range (str start end min-len max-len)
  "Parse MIN-LEN..MAX-LEN ASCII digits in STR[START..END) as an
integer, or NIL."
  (declare (type cstring str)
           (type fixnum start end)
           (type (integer 0 11) min-len max-len))
  (let ((len (- end start)))
    (when (and (<= min-len len) (<= len max-len))
      (loop with acc of-type (integer 0 100000000000) = 0
            for i of-type fixnum from start below end
            for d = (digit-char-p (char str i))
            unless d do (return-from %parse-uint-range nil)
            do (setf acc (+ (* acc 10) d))
            finally (return acc)))))

(defun %parse-numeric-tz (tok start end)
  "Parse +HHMM, -HHMM, +HH:MM, -HH:MM, +HH, or -HH in TOK[START..END)."
  (declare (type cstring tok)
           (type fixnum start end))
  (when (< (- end start) 2)
    (return-from %parse-numeric-tz nil))
  (let* ((sign (case (char tok start)
                 (#\- -1)
                 (#\+ 1)
                 (t (return-from %parse-numeric-tz nil))))
         (body-start (1+ start))
         (len (- end body-start))
         (colon (position #\: tok :start body-start :end end))
         (hv nil)
         (mv 0))
    (cond
      (colon
       (setf hv (%parse-uint-range tok body-start colon 1 2)
             mv (%parse-uint-range tok (1+ colon) end 2 2)))
      ((= len 4)
       (setf hv (%parse-uint-range tok body-start (+ body-start 2) 2 2)
             mv (%parse-uint-range tok (+ body-start 2) end 2 2)))
      ((<= 1 len 2)
       (setf hv (%parse-uint-range tok body-start end 1 2)))
      ((= len 3)
       (setf hv (%parse-uint-range tok body-start (1+ body-start) 1 1)
             mv (%parse-uint-range tok (1+ body-start) end 2 2))))
    (when (and hv mv (< mv 60) (<= (+ (* hv 60) mv) 1440))
      (* sign (+ (* hv 3600) (* mv 60))))))

(defun %military-offset (tok)
  "Return the offset of the military time zone letter TOK, or NIL."
  (declare (type cstring tok))
  ;; Characters outside the base set go through the generic case folding.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (= (length tok) 1)
    (let ((c (char-downcase (char tok 0))))
      (cond ((char<= #\a c #\i) (* 3600 (- (char-code c) 96)))
            ((char<= #\k c #\m) (* 3600 (- (char-code c) 97)))
            ((char<= #\n c #\y) (* -3600 (- (char-code c) 109)))))))

(defun %parse-tz-offset (tok)
  "Parse +HHMM, -HHMM, +HH:MM, -HH:MM, +HH, -HH, or named TZ abbrev.
Returns offset in seconds or NIL."
  (let ((abbr (assoc (the cstring (string-downcase tok)) *tz-abbrevs*
                     :test #'string=)))
    (cond (abbr (cdr abbr))
          ((%military-offset tok))
          (t (%parse-numeric-tz tok 0 (length tok))))))

(defun %parse-sec-and-frac (str start end)
  "Parse SS[.frac] or SS[,frac] in STR[START..END). Returns (VALUES SEC NSEC
OK)."
  (declare (type cstring str)
           (type fixnum start end))
  (let* ((dot (or (position #\. str :start start :end end)
                  (position #\, str :start start :end end)))
         (sec (%parse-uint-range str start (or dot end) 1 2)))
    (unless sec
      (return-from %parse-sec-and-frac (values 0 0 nil)))
    (unless dot
      (return-from %parse-sec-and-frac (values sec 0 t)))
    (let ((acc 0)
          (frac-digits 0))
      (declare (type (unsigned-byte 32) acc)
               (type (integer 0 9) frac-digits))
      (loop for i of-type fixnum from (1+ dot) below end
            for d = (digit-char-p (char str i))
            unless d do (return-from %parse-sec-and-frac (values 0 0 nil))
            when (< frac-digits 9)
              do (setf acc (+ (* acc 10) d))
                 (incf frac-digits))
      (values sec
              (if (plusp frac-digits)
                  (the nsec (* acc (pow10 (- 9 frac-digits))))
                  0)
              t))))

(defun %strip-time-suffixes (tok)
  "Strip optional Z, +/-TZ offset, and am/pm from TOK.
Returns (VALUES END TZ-OFFSET AMPM)."
  (declare (type cstring tok))
  (let ((end (length tok))
        (tz-off nil)
        (ampm nil))
    (declare (type fixnum end))
    (when (and (> end 1) (case (char tok (1- end)) ((#\Z #\z) t)))
      (setf tz-off 0)
      (decf end))
    (unless tz-off
      (let ((sign-pos (or (position #\+ tok :start 1 :end end)
                          (position #\- tok :start 1 :end end))))
        (when sign-pos
          (let ((off (%parse-numeric-tz tok sign-pos end)))
            (when off
              (setf tz-off off
                    end sign-pos))))))
    (when (and (>= end 3) (char-equal (char tok (1- end)) #\m))
      (setf ampm (case (char tok (- end 2))
                   ((#\a #\A) :am)
                   ((#\p #\P) :pm)))
      (when ampm (decf end 2)))
    (values end tz-off ampm)))

(defun %parse-time-tok (tok)
  "Parse HH:MM[:SS[.frac]][am|pm] or HHam/pm.
Returns (VALUES H M S NSEC TZ-OFFSET-OR-NIL) or NIL."
  (multiple-value-bind (end tz-off ampm) (%strip-time-suffixes tok)
    (let ((colon1 (position #\: tok :end end))
          (h nil)
          (m 0)
          (sec 0)
          (nsec 0))
      (declare (type (integer 0 99) sec)
               (type nsec nsec))
      (cond
        ((and (null colon1) ampm)
         (setf h (%parse-uint-range tok 0 end 1 2)))
        ((null colon1)
         (let ((number (and tz-off (%parse-uint-range tok 0 end 1 4))))
           (cond ((null number))
                 ((<= end 2) (setf h number))
                 ;; After a signed offset only an hour will do.
                 ((char-equal (char tok end) #\z)
                  (multiple-value-setq (h m) (floor number 100))))))
        (t
         (let ((colon2 (position #\: tok :start (1+ colon1) :end end)))
           (setf h (%parse-uint-range tok 0 colon1 1 2)
                 m (%parse-uint-range tok (1+ colon1) (or colon2 end) 1 2))
           (when colon2
             (multiple-value-bind (ps pns ok)
                 (%parse-sec-and-frac tok (1+ colon2) end)
               (unless ok (return-from %parse-time-tok nil))
               (setf sec ps nsec pns))))))
      (unless (and h m) (return-from %parse-time-tok nil))
      (when ampm
        (unless (<= 1 h 12) (return-from %parse-time-tok nil))
        (cond ((and (eq ampm :am) (= h 12)) (setf h 0))
              ((and (eq ampm :pm) (< h 12)) (incf h 12))))
      (when (and (<= h 23) (<= m 59) (<= sec 60))
        (values h m sec nsec tz-off)))))

(defun %all-digits-p (str start end)
  "Return T if STR[START..END) contains one or more ASCII digits and nothing
else."
  (declare (type cstring str)
           (type fixnum start end))
  (and (< start end)
       (loop for i of-type fixnum from start below end
             always (decimal-digit-char-p (char str i) :ascii))))

(defun %parse-iso-date-range (tok start end)
  "Parse YYYY-MM-DD or YYYYMMDD in TOK[START..END). Returns (VALUES Y M D) or
(VALUES NIL NIL NIL)."
  (declare (type cstring tok)
           (type fixnum start end))
  (let ((len (- end start)))
    (cond
      ((and (= len 8) (%all-digits-p tok start end))
       (let ((y (parse-int tok :start start :end (+ start 4)))
             (m (parse-int tok :start (+ start 4) :end (+ start 6)))
             (d (parse-int tok :start (+ start 6) :end end)))
         (if (and (<= 1 m 12) (<= 1 d 31))
             (values y m d)
             (values nil nil nil))))
      ((>= len 8)
       (let* ((d1 (position #\- tok :start start :end end))
              (d2 (and d1 (position #\- tok :start (1+ d1) :end end))))
         (when (and d1 d2
                    (not (position #\- tok :start (1+ d2) :end end))
                    (>= (- d1 start) 4)
                    (%all-digits-p tok start d1))
           (let ((m (%parse-uint-range tok (1+ d1) d2 1 2))
                 (d (%parse-uint-range tok (1+ d2) end 1 2)))
             (when (and m d (<= 1 m 12) (<= 1 d 31))
               (return-from %parse-iso-date-range
                 (values (parse-int tok :start start :end d1) m d))))))
       (values nil nil nil))
      (t (values nil nil nil)))))

(defun %parse-iso-date (tok)
  "Parse YYYY-MM-DD or YYYYMMDD. Returns (VALUES Y M D) or NIL."
  (%parse-iso-date-range tok 0 (length tok)))

(defun %parse-slash-date (tok cur-year)
  "Parse MM/DD[/[CC]YY] or YYYY/MM/DD. Returns (VALUES Y M D) or NIL."
  (declare (type cstring tok)
           (type fixnum cur-year))
  (let* ((len (length tok))
         (s1 (position #\/ tok)))
    (when s1
      (let* ((s2 (position #\/ tok :start (1+ s1)))
             (p2-end (or s2 len))
             (len1 s1)
             (len2 (- p2-end (1+ s1)))
             (len3 (if s2 (- len (1+ s2)) 0)))
        (when (and (plusp len1) (plusp len2)
                   (%all-digits-p tok 0 s1)
                   (%all-digits-p tok (1+ s1) p2-end)
                   (or (null s2)
                       (%all-digits-p tok (1+ s2) len)))
          (let ((n1 (parse-int tok :start 0 :end s1))
                (n2 (parse-int tok :start (1+ s1) :end p2-end)))
            (cond
              ((null s2)
               (when (and (<= 1 n1 12) (<= 1 n2 31))
                 (values cur-year n1 n2)))
              ((= len1 4)
               (let ((n3 (parse-int tok :start (1+ s2) :end len)))
                 (when (and (<= 1 n2 12) (<= 1 n3 31))
                   (values n1 n2 n3))))
              (t
               (let* ((n3 (parse-int tok :start (1+ s2) :end len))
                      (y (if (<= len3 2)
                             (if (>= n3 69) (+ 1900 n3) (+ 2000 n3))
                             n3)))
                 (when (and (<= 1 n1 12) (<= 1 n2 31))
                   (values y n1 n2)))))))))))

(declaim (inline %dt-comma-p))
(defun %dt-comma-p (str i)
  "Return true if STR has at I a comma that is not a decimal one."
  (declare (type cstring str)
           (type fixnum i))
  (and (char= (char str i) #\,)
       (not (and (< 0 i (1- (length str)))
                 (decimal-digit-char-p (char str (1- i)) :ascii)
                 (decimal-digit-char-p (char str (1+ i)) :ascii)))))

(defun %iso-split-pos (str start end)
  "Return index of ISO 'T'/'t' separator in STR[START..END) if preceded by
a valid ISO date and followed by a digit, else NIL."
  (declare (type cstring str)
           (type fixnum start end))
  (let ((tpos (loop for i of-type fixnum from start below end
                    when (case (char str i) ((#\T #\t) t))
                      return i)))
    (when (and tpos
               (>= (- tpos start) 8)
               (< (1+ tpos) end)
               (decimal-digit-char-p (char str (1+ tpos)) :ascii)
               (%parse-iso-date-range str start tpos))
      tpos)))

(defun %meridian (tok)
  "Return am or pm if TOK says one, with or without periods, else NIL."
  (declare (type string tok))
  (cond ((or (string-equal tok "am") (string-equal tok "a.m.")) "am")
        ((or (string-equal tok "pm") (string-equal tok "p.m.")) "pm")))

(defun %join-meridians (tokens)
  "Return TOKENS with each am or pm joined to the token with digits before it."
  ;; Tokens are strings of any length.
  (declare (type list tokens)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with out = nil
        for tok in tokens
        for half = (%meridian tok)
        do (if (and half out (decimal-digit-char-p
                              (char (first out) (1- (length (first out))))
                              :ascii))
               (setf (first out) (concatenate 'cstring (first out) half))
               (push tok out))
        finally (return (nreverse out))))

(defun %bare-time-p (tok)
  "Return true if TOK is a time of day with no zone, am or pm."
  (declare (type string tok))
  (and (find #\: tok)
       (every (lambda (c)
                (or (decimal-digit-char-p c :ascii) (find c ":.,")))
              tok)))

(defun %zone-digits-p (tok start)
  "Return true if TOK from START could be the digits of a zone offset."
  (declare (type cstring tok)
           (type (integer 0 1) start))
  (let ((end (length tok)))
    (and (< start end)
         (loop for i of-type fixnum from start below end
               for c = (char tok i)
               always (or (decimal-digit-char-p c :ascii) (char= c #\:))))))

(defun %unit-info (tok)
  "Return unit keyword and multiplier if TOK is a relative unit name, else NIL."
  (let ((s (the cstring (string-downcase tok))))
    (when (and (> (length s) 1) (char= (char s (1- (length s))) #\s))
      (setf s (subseq s 0 (1- (length s)))))
    (cond
      ((string= s "year") '(:months 12))
      ((string= s "month") '(:months 1))
      ((string= s "fortnight") '(:days 14))
      ((string= s "week") '(:days 7))
      ((string= s "day") '(:days 1))
      ((string= s "hour") '(:seconds 3600))
      ((or (string= s "minute") (string= s "min")) '(:seconds 60))
      ((or (string= s "second") (string= s "sec")) '(:seconds 1))
      (t nil))))

(defun %bare-hour-p (tokens)
  "TOKENS lists the tokens read so far, the latest first.  Return true if the
latest one can only be an hour or HHMM."
  (declare (type list tokens))
  ;; Tokens are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((tok (first tokens)))
    (and tok
         (<= 1 (length tok) 4)
         (every (lambda (c) (decimal-digit-char-p c :ascii)) tok)
         ;; After a month it is a day or a year.
         (not (and (rest tokens)
                   (assoc (string-downcase (second tokens)) *month-names*
                          :test #'string=))))))

(defun %zone-after-p (out sign rest)
  "OUT lists the tokens read so far, the latest first.  Return true if SIGN and
what follows it in REST give the zone of the time in the latest token."
  (declare (type list out rest)
           (type string sign))
  ;; Tokens are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (%bare-time-p (first out))
      ;; A number before a signed count of units is left as it is.
      (and (%bare-hour-p out)
           (let ((unit (if (= (length sign) 1) (second rest) (first rest))))
             (not (and unit (%unit-info (cstr unit))))))))

(defun %join-zones (tokens)
  "GNU reads a signed number after a time as its zone.  Return TOKENS with each
such number joined to its time."
  ;; Tokens are strings of any length.
  (declare (type list tokens)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop with out = nil
        while tokens
        for tok = (pop tokens)
        for sign = (and (plusp (length tok)) (find (char tok 0) "+-"))
        do (cond ((not (and sign out (%zone-after-p out tok tokens)))
                  (push tok out))
                 ((%zone-digits-p tok 1)
                  (setf (first out) (concatenate 'cstring (first out) tok)))
                 ((and (= (length tok) 1) tokens
                       (%zone-digits-p (first tokens) 0))
                  (setf (first out)
                        (concatenate 'cstring (first out) tok (pop tokens))))
                 (t (push tok out)))
        finally (return (nreverse out))))

(defun %tokenize-datetime (str &optional (start 0) (end (length str)))
  "Split STR[START..END) into words and commas, keeping the ISO 'T' split."
  (declare (type cstring str)
           (type fixnum start end))
  (let ((tokens nil)
        (i start))
    (declare (type fixnum i))
    (loop for tok-start = (position-if-not #'%ws-char-p str :start i :end end)
          while tok-start
          do (if (%dt-comma-p str tok-start)
                 (progn (push (subseq str tok-start (1+ tok-start)) tokens)
                        (setf i (1+ tok-start)))
                 (let* ((word-end (loop for k of-type fixnum from tok-start
                                        below end
                                        when (or (%ws-char-p (char str k))
                                                 (%dt-comma-p str k))
                                          return k
                                        finally (return end)))
                        (split (%iso-split-pos str tok-start word-end))
                        ;; GNU wants more than an hour after the T.
                        (tpos (and split
                                   (not (%all-digits-p str (1+ split)
                                                       word-end))
                                   split)))
                   (if tpos
                       (progn (push (subseq str tok-start tpos) tokens)
                              (push (subseq str (1+ tpos) word-end) tokens))
                       (push (subseq str tok-start word-end) tokens))
                   (setf i word-end))))
    (%join-zones (%join-meridians (nreverse tokens)))))

(defun %signed-int-p (tok)
  (let ((len (length tok)))
    (when (plusp len)
      (let ((start (case (char tok 0) ((#\+ #\-) 1) (t 0))))
        (when (%all-digits-p tok start len)
          (parse-int tok))))))

(defstruct (dt-state (:copier nil))
  (cur-y 0 :type fixnum)
  (cur-m 0 :type fixnum)
  (cur-d 0 :type fixnum)
  (cur-h 0 :type fixnum)
  (cur-mi 0 :type fixnum)
  (cur-s 0 :type fixnum)
  (cur-wday 0 :type fixnum)
  (cur-isdst 0 :type fixnum)
  (now-nsec 0 :type nsec)
  (year 0 :type fixnum)
  (month 0 :type fixnum)
  (day 0 :type fixnum)
  (hour 0 :type fixnum)
  (min 0 :type fixnum)
  (sec 0 :type fixnum)
  (nsec 0 :type nsec)
  (has-date nil :type boolean)
  (has-time nil :type boolean)
  (has-rel nil :type boolean)           ; some relative word was seen
  (weekday nil :type (or null (integer 0 6)))
  (weekday-ord 0 :type fixnum)
  (tz-off nil :type (or null fixnum))
  (tz-numeric nil :type boolean)        ; a signed offset was given
  (year-given nil :type boolean)
  (tz nil :type (or null cstring))      ; the zone dates are read in
  (local-dst nil :type (or null (integer -1 1))) ; as a local zone name says
  (day-repeated nil :type boolean)
  (rel-months 0 :type fixnum)
  (rel-days 0 :type fixnum)
  (rel-seconds 0 :type fixnum)
  (base-epoch nil :type (or null sec))
  (pending-kind nil :type (or null keyword))
  (pending-amount 0 :type fixnum))

(declaim (inline %sat-add %dt-add-rel %dt-apply-unit))
(defun %sat-add (cur delta cap)
  "Return CUR + DELTA clamped to [-(CAP+1), CAP+1] without fixnum overflow."
  (declare (type fixnum cur cap)
           (type integer delta)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sum (+ cur delta)))
    (cond ((> sum cap) (1+ cap))
          ((< sum (- cap)) (- (1+ cap)))
          (t (the fixnum sum)))))

(defun %dt-add-rel (st kind amount &optional record-pending)
  "Adjust ST's relative month, day or second counter by AMOUNT."
  (declare (type dt-state st)
           (type keyword kind)
           (type integer amount)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (setf (dt-state-has-rel st) t)
  (ecase kind
    (:months
     (setf (dt-state-rel-months st)
           (%sat-add (dt-state-rel-months st) amount 10000000)))
    (:days
     (setf (dt-state-rel-days st)
           (%sat-add (dt-state-rel-days st) amount 10000000)))
    (:seconds
     (setf (dt-state-rel-seconds st)
           (%sat-add (dt-state-rel-seconds st) amount 1000000000000000))))
  (when record-pending
    (setf (dt-state-pending-kind st) kind
          (dt-state-pending-amount st)
          (%sat-add 0 amount 1000000000000000))))

(defun %dt-apply-unit (st num uinfo)
  (declare (type dt-state st)
           (type small num)
           (type list uinfo))
  (%dt-add-rel st
               (the keyword (first uinfo))
               (* num (the (integer 1 3600) (second uinfo)))
               t))

(defun %dt-year (number digits)
  "Return the year that NUMBER, written with DIGITS digits, stands for."
  (declare (type small number)
           (type fixnum digits))
  (if (= digits 2)
      (+ number (if (>= number 69) 1900 2000))
      number))

(defun %dt-parse-opt-year (st toks max-len-4 min-len)
  "Consume an optional trailing year token of MIN-LEN digits or more into ST;
return remaining TOKS."
  (declare (type dt-state st)
           (type fixnum min-len))
  (let ((ytok (first toks)))
    (when (and ytok
               (%all-digits-p (the cstring ytok) 0 (length (the cstring ytok)))
               (<= min-len (length (the cstring ytok)))
               (or (not max-len-4) (<= (length (the cstring ytok)) 4)))
      (setf (dt-state-year st)
            (%dt-year (parse-int (the cstring ytok))
                      (length (the cstring ytok)))
            (dt-state-year-given st) t)
      (pop toks)))
  toks)

(defun %dt-apply-day-keyword (st low)
  "Apply 'now', 'today', 'yesterday', or 'tomorrow' to ST. Return T if matched."
  (declare (type dt-state st)
           (type cstring low))
  (cond
    ((or (string= low "now") (string= low "today"))
     (setf (dt-state-has-rel st) t))
    ((string= low "yesterday") (%dt-add-rel st :days -1) t)
    ((string= low "tomorrow") (%dt-add-rel st :days 1) t)))

(defun %ordinal (low)
  "Return the number the word LOW stands for before a unit or day, or NIL."
  (declare (type cstring low))
  (cdr (assoc low '(("last" . -1) ("this" . 0) ("next" . 1) ("first" . 1)
                    ("third" . 3) ("fourth" . 4) ("fifth" . 5) ("sixth" . 6)
                    ("seventh" . 7) ("eighth" . 8) ("ninth" . 9)
                    ("tenth" . 10) ("eleventh" . 11) ("twelfth" . 12))
              :test #'string=)))

(defun %weekday (low)
  "Return the number of the day of the week LOW names, Sunday 0, or NIL."
  (declare (type cstring low))
  (cdr (assoc low *weekday-names* :test #'string=)))

(defun %dt-set-weekday (st weekday ord)
  "Record in ST the day of the week WEEKDAY.  ORD says which one, and 0 means
the coming one."
  (declare (type dt-state st)
           (type (integer 0 6) weekday)
           (type fixnum ord))
  (when (dt-state-weekday st)
    (setf (dt-state-day-repeated st) t))
  (setf (dt-state-weekday st) weekday
        (dt-state-weekday-ord st) ord)
  t)

(defun %dt-parse-ordinal-rel (st ord next-tok rest-toks)
  "NEXT-TOK follows the ordinal ORD.  Parse it as a unit or a weekday."
  ;; Offsets of any size.
  (declare (type dt-state st)
           (type small ord)
           (type list rest-toks)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (unless next-tok
    (return-from %dt-parse-ordinal-rel (values :error nil)))
  (let* ((nxt (the cstring (string-downcase (the cstring next-tok))))
         (uinfo (%unit-info nxt))
         (weekday (unless uinfo (%weekday nxt))))
    (cond (uinfo
           (%dt-apply-unit st ord uinfo)
           (values :ok rest-toks))
          (weekday
           (%dt-set-weekday st weekday ord)
           (values :ok rest-toks))
          (t (values :error nil)))))

(defun %dt-parse-named-rel (st low toks)
  "Parse the day words, ordinals and weekdays at the head of TOKS.

Returns (VALUES STATUS NEXT-TOKS) where STATUS is :OK, :ERROR, or NIL
(unmatched)."
  (declare (type dt-state st)
           (type cstring low)
           (type list toks))
  (when (%dt-apply-day-keyword st low)
    (return-from %dt-parse-named-rel (values :ok (rest toks))))
  (let ((ord (%ordinal low)))
    (when ord
      (return-from %dt-parse-named-rel
        (%dt-parse-ordinal-rel st ord (second toks) (cddr toks)))))
  (let ((weekday (%weekday low)))
    (cond (weekday
           (%dt-set-weekday st weekday 0)
           (values :ok (rest toks)))
          (t (values nil toks)))))

(defun %parse-day-num (tok)
  "Parse TOK as a day of month (1..31), or NIL."
  (declare (type cstring tok))
  (when (%all-digits-p tok 0 (length tok))
    (let ((d (parse-int tok)))
      (when (<= 1 d 31) d))))

(defun %dt-finish-month-date (st month-entry day tail max-len-4 min-len)
  "Record MONTH-ENTRY and DAY into ST, consume optional trailing year, and
return :OK, or :ERROR if there was a date already."
  (declare (type dt-state st)
           (type cons month-entry)
           (type (integer 1 31) day))
  (if (dt-state-has-date st)
      (values :error nil)
      (progn
        (setf (dt-state-month st) (the (integer 1 12) (cdr month-entry))
              (dt-state-day st) day
              (dt-state-has-date st) t)
        (values :ok (%dt-parse-opt-year st tail max-len-4 min-len)))))

(defun %dt-parse-month-date (st tok low toks)
  "Parse '<Month> <Day> [Year]' or '<Day> <Month> [Year]'.
Returns (VALUES STATUS NEXT-TOKS) where STATUS is :OK, :ERROR, or NIL."
  (declare (type dt-state st)
           (type cstring tok low)
           (type list toks))
  (let ((next (second toks))
        (m-entry (assoc low *month-names* :test #'string=)))
    (when m-entry
      (let* ((d (and next (%parse-day-num (the cstring next))))
             (comma (equal (third toks) ","))
             (year (and comma (fourth toks))))
        (return-from %dt-parse-month-date
          (cond
            ((null d) (values :error nil))
            ;; After a comma comes a year, of any length.
            ((not comma)
             (%dt-finish-month-date st m-entry d (cddr toks) t 3))
            ((and year (%all-digits-p (the cstring year) 0
                                      (length (the cstring year))))
             (%dt-finish-month-date st m-entry d (cdddr toks) nil 1))
            (t (values :error nil))))))
    (when (and next
               (%all-digits-p tok 0 (length tok))
               (not (%parse-day-num tok))
               (assoc (the cstring (string-downcase (the cstring next)))
                      *month-names* :test #'string=))
      (return-from %dt-parse-month-date (values :error nil)))
    (let* ((d (and next (%parse-day-num tok)))
           (m2 (and d (assoc (the cstring (string-downcase (the cstring next)))
                             *month-names* :test #'string=))))
      (if m2
          (%dt-finish-month-date st m2 d (cddr toks) nil 1)
          (values nil toks)))))

(declaim (inline %dt-set-ymd))
(defun %dt-set-ymd (st y m d)
  "Set year, month, day, and HAS-DATE on ST."
  (declare (type dt-state st)
           (type fixnum y m d))
  (setf (dt-state-year st) y
        (dt-state-month st) m
        (dt-state-day st) d
        (dt-state-has-date st) t))

(defun %dt-parse-rel-phrase (st tok low toks)
  "Try parsing '[+/-] N unit' or 'ago' at TOKS. Returns (VALUES MATCHED
NEXT-TOKS)."
  (declare (type dt-state st)
           (type cstring tok low)
           (type list toks))
  ;; Words are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (string= low "ago") (dt-state-pending-kind st))
    (%dt-add-rel st (dt-state-pending-kind st)
                 (* -2 (dt-state-pending-amount st)))
    (setf (dt-state-pending-kind st) nil
          (dt-state-pending-amount st) 0)
    (return-from %dt-parse-rel-phrase (values t (rest toks))))
  (let* ((has-sign (and (or (string= tok "+") (string= tok "-")) (third toks)))
         (ntok (if has-sign (second toks) tok))
         (utok (if has-sign (third toks) (second toks)))
         (num (and utok (%signed-int-p (the cstring ntok))))
         (uinfo (and num (%unit-info (the cstring utok))))
         (weekday (and num (not uinfo) (not has-sign)
                       (decimal-digit-char-p (char ntok 0) :ascii)
                       (%weekday (the cstring (string-downcase utok))))))
    (when weekday
      (%dt-set-weekday st weekday num)
      (return-from %dt-parse-rel-phrase (values t (cddr toks))))
    (when uinfo
      (%dt-apply-unit st (if (and has-sign (string= tok "-")) (- num) num)
                      uinfo)
      (return-from %dt-parse-rel-phrase
        (values t (if has-sign (cdddr toks) (cddr toks))))))
  (let ((alone (%unit-info low)))
    (cond (alone
           (%dt-apply-unit st 1 alone)
           (values t (rest toks)))
          (t (values nil toks)))))

(defun %dt-new-date (st y m d year-given)
  "Set the date of ST to Y, M and D.  Return false if it already has a date."
  (declare (type dt-state st)
           (type fixnum y m d))
  (unless (dt-state-has-date st)
    (%dt-set-ymd st y m d)
    (setf (dt-state-year-given st) year-given)
    t))

(defun %dt-new-time (st h mi sec nsec zone)
  "Set the time of day of ST, and its zone if ZONE is given.  Return false if
ST already has a time, or if it has a zone and ZONE is given."
  (declare (type dt-state st)
           (type fixnum h mi sec)
           (type nsec nsec)
           (type (or null fixnum) zone))
  (unless (or (dt-state-has-time st) (and zone (dt-state-tz-off st)))
    (setf (dt-state-hour st) h
          (dt-state-min st) mi
          (dt-state-sec st) sec
          (dt-state-nsec st) nsec
          (dt-state-has-time st) t)
    (when zone
      (setf (dt-state-tz-off st) zone
            (dt-state-tz-numeric st) t))
    t))

(defun %dt-parse-date-or-time (st tok)
  "Try TOK as a date or a time of day.  Returns :OK, :ERROR if ST has one
already, or NIL."
  (declare (type dt-state st)
           (type cstring tok))
  (multiple-value-bind (y m d) (%parse-iso-date tok)
    (when y
      (return-from %dt-parse-date-or-time
        (if (%dt-new-date st y m d t) :ok :error))))
  (multiple-value-bind (y m d) (%parse-slash-date tok (dt-state-cur-y st))
    (when y
      (return-from %dt-parse-date-or-time
        (if (%dt-new-date st y m d (= (count #\/ tok) 2)) :ok :error))))
  (multiple-value-bind (h mi sec ns zone) (%parse-time-tok tok)
    (when h
      (if (%dt-new-time st h mi sec ns zone) :ok :error))))

(defun %dt-parse-number (st tok)
  "Read the number TOK as GNU does.  It is the year if there is a date without
one, and otherwise YYYYMMDD, or HH or HHMM.  Returns false if it is none of
these."
  (declare (type dt-state st)
           (type cstring tok))
  ;; Numbers are saturated by PARSE-INT.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((number (parse-int tok))
        (digits (length tok)))
    (cond ((and (dt-state-has-date st)
                (not (dt-state-year-given st))
                (not (dt-state-has-rel st))
                (or (dt-state-has-time st) (> digits 2)))
           (setf (dt-state-year st) (%dt-year number digits)
                 (dt-state-year-given st) t))
          ((> digits 4)
           (multiple-value-bind (year rest) (floor number 10000)
             (multiple-value-bind (month day) (floor rest 100)
               (%dt-new-date st (%dt-year year (- digits 4)) month day t))))
          (t
           (multiple-value-bind (h mi)
               (if (<= digits 2) (values number 0) (floor number 100))
             (and (< h 24) (< mi 60)
                  (%dt-new-time st h mi 0 0 nil)))))))

(defun %zone-at (epoch)
  "Return the abbreviation of local time at EPOCH, with 1 if it is summer time
and 0 if not, or NIL if localtime_r fails."
  (declare (type sec epoch))
  ;; The struct tm is raw memory.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-sap-buffer (time-sap 8)
    (with-sap-buffer (tm-sap #.+sizeof-tm+)
      (setf (sb-sys:signed-sap-ref-64 time-sap 0) epoch)
      (unless (sb-sys:sap= (%localtime-r time-sap tm-sap) (sb-sys:int-sap 0))
        (cons (with-output-to-string (out)
                (write-time-format out (coerce "%Z" 'cstring) tm-sap epoch 0))
              (if (plusp (sb-sys:signed-sap-ref-32 tm-sap 32)) 1 0))))))

(defvar *local-zones-cache* nil)

(defun %local-zones (tz)
  "Return the names that local time has in the zone TZ over the next three
quarters of a year.  Each comes with its summer time hint, which is -1 if both
use the same name."
  ;; The clock is read and added to.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((now (now-seconds))
         (tz-key (or tz (sb-ext:posix-getenv "TZ") :unset))
         (cached *local-zones-cache*))
    (when (and cached
               (equal (first cached) tz-key)
               (< (abs (- now (the sec (second cached)))) 3600))
      (return-from %local-zones (third cached)))
    (let ((zones
            (with-tz tz
              (let ((here (%zone-at now)))
                (when here
                  (loop for quarter from 1 to 3
                        for there = (%zone-at (+ now (* quarter 90 24 60 60)))
                        when (and there (/= (cdr there) (cdr here)))
                          return (if (string= (car here) (car there))
                                     (list (cons (car here) -1))
                                     (list here there))
                        finally (return (list here))))))))
      (setf *local-zones-cache* (list tz-key now zones))
      zones)))

(defun %dt-parse-local-zone (st tok)
  "If TOK is a name of the local time zone, record it in ST and return true."
  (declare (type dt-state st)
           (type cstring tok))
  ;; The names are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and (null (dt-state-base-epoch st))
             (null (dt-state-local-dst st))
             (null (dt-state-tz-off st))
             (alphabetic-char-p (char tok 0) :ascii))
    (let ((zone (assoc tok (%local-zones (dt-state-tz st))
                       :test #'string-equal)))
      (when zone
        (setf (dt-state-local-dst st) (cdr zone))))))

(defun %dt-parse-zone (st tok)
  "Try TOK as a time zone.  A signed offset may follow a zone name."
  (declare (type dt-state st)
           (type cstring tok))
  ;; Offsets are small.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (dt-state-base-epoch st)
    (return-from %dt-parse-zone nil))
  (let* ((c0 (char tok 0))
         (signed (or (char= c0 #\+) (char= c0 #\-)))
         (offset (and (or (dt-state-has-time st)
                          (and (not signed)
                               (not (decimal-digit-char-p c0 :ascii))))
                      (%parse-tz-offset tok))))
    (when (and offset
               (null (dt-state-local-dst st))
               (if signed
                   (and (dt-state-tz-off st) (not (dt-state-tz-numeric st)))
                   (null (dt-state-tz-off st))))
      (setf (dt-state-tz-off st) (+ offset (or (dt-state-tz-off st) 0))
            (dt-state-tz-numeric st) (and signed t))
      t)))

(defun %dt-parse-single-tok (st tok)
  "Try parsing single token TOK as a date, time, number or time zone."
  (declare (type dt-state st)
           (type cstring tok))
  (setf (dt-state-pending-kind st) nil)
  (case (%dt-parse-date-or-time st tok)
    (:ok t)
    (:error nil)
    (t (cond ((%all-digits-p tok 0 (length tok)) (%dt-parse-number st tok))
             ((string-equal tok "j") t)
             ((%dt-parse-local-zone st tok) t)
             (t (%dt-parse-zone st tok))))))

(defun %dt-after (st toks next had-day)
  "After a step from TOKS to NEXT, return where parsing should continue, past
what GNU only allows in that place, or :ERROR.  HAD-DAY says that ST already
had a day of the week."
  (declare (type dt-state st)
           (type list toks next))
  ;; Words are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cond
    ;; A comma may follow a day of the week that stands alone.
    ((and (not had-day) (dt-state-weekday st) (equal (first next) ",")
          (eq next (rest toks)))
     (rest next))
    ;; An ISO date and a T want a time after them.
    ((and (equalp (first next) "t")
          (find #\- (the string (first toks)))
          (%parse-iso-date (cstr (first toks))))
     (if (and (second next) (find #\: (the string (second next))))
         (rest next)
         :error))
    (t next)))

(defun %dt-step-in-place (st toks)
  "Call %DT-STEP, and then skip what may follow at that place."
  (declare (type dt-state st)
           (type list toks))
  (let ((had-day (dt-state-weekday st)))
    (multiple-value-bind (ok next) (%dt-step st toks)
      (let ((after (and ok (%dt-after st toks next had-day))))
        (if (or (not ok) (eq after :error))
            (values nil nil)
            (values t after))))))

(defun %dt-step (st toks)
  "Consume one datetime phrase starting at (FIRST TOKS).
Returns (VALUES OK NEXT-TOKS)."
  (declare (type dt-state st)
           (type list toks))
  (let* ((tok (the cstring (first toks)))
         (low (the cstring (string-downcase tok))))
    (multiple-value-bind (stat next) (%dt-parse-named-rel st low toks)
      (case stat
        (:ok (return-from %dt-step (values t next)))
        (:error (return-from %dt-step (values nil nil)))))
    (multiple-value-bind (matched next) (%dt-parse-rel-phrase st tok low toks)
      (when matched
        (return-from %dt-step (values t next))))
    (multiple-value-bind (stat next) (%dt-parse-month-date st tok low toks)
      (case stat
        (:ok (return-from %dt-step (values t next)))
        (:error (return-from %dt-step (values nil nil)))))
    (if (%dt-parse-single-tok st tok)
        (values t (rest toks))
        (values nil nil))))

(defun %civil-days (year month day)
  "Return the number of days from 1970-01-01 to the date; DAY may overflow."
  ;; Calendar arithmetic on bounded years.
  (declare (type (integer -2000000 2000000) year)
           (type (integer 1 12) month)
           (type (integer -100000000 100000000) day))
  (let* ((y (if (<= month 2) (1- year) year))
         (era (floor y 400))
         (yoe (- y (* era 400)))
         (doy (+ (floor (+ (* 153 (mod (+ month 9) 12)) 2) 5) (1- day)))
         (doe (+ (* yoe 365) (floor yoe 4) (- (floor yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(defun %days-civil (days)
  "Return the year, month and day of the date DAYS days after 1970-01-01."
  (declare (type (integer -1000000000 1000000000) days))
  (let* ((z (+ days 719468))
         (era (floor z 146097))
         (doe (- z (* era 146097)))
         (yoe (floor (- doe (floor doe 1460) (- (floor doe 36524))
                        (floor doe 146096))
                     365))
         (doy (- doe (- (+ (* 365 yoe) (floor yoe 4)) (floor yoe 100))))
         (mp (floor (+ (* 5 doy) 2) 153))
         (day (1+ (- doy (floor (+ (* 153 mp) 2) 5))))
         (month (if (< mp 10) (+ mp 3) (- mp 9)))
         (year (+ yoe (* era 400))))
    (values (if (<= month 2) (1+ year) year) month day)))

(defun %valid-date-p (year month day)
  "Return true if the calendar has the date."
  (declare (type (integer -2000000 2000000) year)
           (type fixnum month day))
  ;; The day count is an integer of unknown size to the compiler.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (and (<= 1 month 12)
       (<= 1 day 31)
       (multiple-value-bind (y m d) (%days-civil (%civil-days year month day))
         (and (= y year) (= m month) (= d day)))))

(defun %dt-weekday-days (st)
  "Return how many days ahead the day of the week of ST is, or 0 if ST has
none."
  ;; Ordinals are small.
  (declare (type dt-state st)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((weekday (dt-state-weekday st))
        (ord (dt-state-weekday-ord st)))
    (if (or (null weekday) (dt-state-has-date st))
        0
        (+ (mod (- weekday (dt-state-cur-wday st)) 7)
           (* 7
              (- ord (if (and (plusp ord) (/= weekday (dt-state-cur-wday st)))
                         1
                         0)))))))

(defun %dt-default-time (st)
  "If ST only says how far to move from now, give it the current time of day."
  (declare (type dt-state st))
  (when (and (dt-state-has-rel st)
             (not (or (dt-state-has-time st) (dt-state-has-date st)
                      (dt-state-weekday st))))
    (setf (dt-state-hour st) (dt-state-cur-h st)
          (dt-state-min st) (dt-state-cur-mi st)
          (dt-state-sec st) (dt-state-cur-s st)
          (dt-state-nsec st) (dt-state-now-nsec st))))

(defun %local-epoch (year month day hour min sec isdst)
  "Return the epoch of the local time, ISDST being mktime's hint, or NIL."
  (declare (type fixnum year month day hour min sec isdst))
  ;; The epoch is a raw word.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-sap-buffer (tm-sap #.+sizeof-tm+)
    (progn
      (dotimes (i +sizeof-tm+) (setf (sb-sys:sap-ref-8 tm-sap i) 0))
      (setf (sb-sys:signed-sap-ref-32 tm-sap 0) sec
            (sb-sys:signed-sap-ref-32 tm-sap 4) min
            (sb-sys:signed-sap-ref-32 tm-sap 8) hour
            (sb-sys:signed-sap-ref-32 tm-sap 12) day
            (sb-sys:signed-sap-ref-32 tm-sap 16) (1- month)
            (sb-sys:signed-sap-ref-32 tm-sap 20) (- year 1900)
            (sb-sys:signed-sap-ref-32 tm-sap 24) -1
            (sb-sys:signed-sap-ref-32 tm-sap 32) isdst)
      (let ((epoch (the fixnum (%mktime tm-sap))))
        (and (or (/= epoch -1)
                 (/= (sb-sys:signed-sap-ref-32 tm-sap 24) -1))
             epoch)))))

(defun %moved-date (year month day months days)
  "Return the date MONTHS months and DAYS days after the one given."
  ;; Offsets of any size are refused here.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((total (+ (* year 12) (1- month) months)))
    (%days-civil (+ (%civil-days (floor total 12) (1+ (mod total 12)) day)
                    days))))

(defun %dt-in-range-p (st)
  "Return true if ST's date exists and its offsets are of a usable size."
  (declare (type dt-state st))
  (and (not (dt-state-day-repeated st))
       (<= -1000000 (dt-state-year st) 1000000)
       (<= -10000000 (dt-state-rel-months st) 10000000)
       (<= -10000000 (dt-state-rel-days st) 10000000)
       (<= -1000000000000000 (dt-state-rel-seconds st) 1000000000000000)
       (<= -1000000 (dt-state-weekday-ord st) 1000000)
       (%valid-date-p (dt-state-year st) (dt-state-month st)
                      (dt-state-day st))))

(defun %dt-isdst-hint (st)
  "Return mktime's daylight saving hint for ST.

If ST only moves from now, it is the hint for now."
  (declare (type dt-state st))
  (cond ((dt-state-local-dst st))
        ((or (dt-state-has-date st) (dt-state-has-time st)
             (dt-state-weekday st))
         -1)
        (t (dt-state-cur-isdst st))))

(defun %dt-epoch (st y m d)
  "Return the epoch of the date Y M D at ST's time and zone, or NIL."
  ;; Epochs of any size.
  (declare (type dt-state st)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((h (dt-state-hour st))
        (mi (dt-state-min st))
        (s (dt-state-sec st))
        (zone (dt-state-tz-off st)))
    (if zone
        (values (%tm-to-epoch y m d h mi s zone))
        (%local-epoch y m d h mi s (%dt-isdst-hint st)))))

(defun %utc-offset (epoch)
  "Return the offset from UTC of local time at EPOCH, or NIL on failure."
  (declare (type sec epoch))
  ;; The offset is a signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-sap-buffer (time-sap 8)
    (with-sap-buffer (tm-sap #.+sizeof-tm+)
      (setf (sb-sys:signed-sap-ref-64 time-sap 0) epoch)
      (unless (sb-sys:sap= (%localtime-r time-sap tm-sap) (sb-sys:int-sap 0))
        (the fixnum (sb-sys:signed-sap-ref-64 tm-sap 40))))))

(defun %dt-moved-epoch (st y m d)
  "Y, M and D are the date reached by applying the months and days of ST.
Return its epoch."
  (declare (type dt-state st))
  ;; Epochs of any size.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((zone (dt-state-tz-off st)))
    (if (null zone)
        (%dt-epoch st y m d)
        ;; The zone replaces the offset of the local time arrived at, which
        ;; matters where that time is one daylight saving skips.
        (let* ((local (%local-epoch y m d (dt-state-hour st) (dt-state-min st)
                                    (dt-state-sec st) -1))
               (off (and local (%utc-offset local))))
          (and off (- (+ local off) zone))))))

(defun %dt-shift-calendar (st y m d epoch)
  "Return EPOCH, which is the date Y M D, moved by ST's months and days."
  ;; Epochs of any size.
  (declare (type dt-state st)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((months (dt-state-rel-months st))
        (days (dt-state-rel-days st)))
    (if (and (zerop months) (zerop days))
        epoch
        (multiple-value-bind (ny nm nd) (%moved-date y m d months days)
          (%dt-moved-epoch st ny nm nd)))))

(defun %dt-zone-name-fits-p (st y m d)
  "Return false if a local zone name says that summer time is in effect, or
not, and that is wrong for the time."
  (declare (type dt-state st)
           (type fixnum y m d))
  ;; The epoch and struct tm are raw words.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((dst (dt-state-local-dst st)))
    (or (null dst)
        (let ((epoch (%local-epoch y m d (dt-state-hour st)
                                   (dt-state-min st) (dt-state-sec st) dst)))
          ;; If the hint is wrong, mktime shifts the time.
          (and epoch
               (with-sap-buffer (time-sap 8)
                 (with-sap-buffer (tm-sap #.+sizeof-tm+)
                   (setf (sb-sys:signed-sap-ref-64 time-sap 0) epoch)
                   (unless (sb-sys:sap= (%localtime-r time-sap tm-sap)
                                        (sb-sys:int-sap 0))
                     (and (= (sb-sys:signed-sap-ref-32 tm-sap 8)
                             (dt-state-hour st))
                          (= (sb-sys:signed-sap-ref-32 tm-sap 4)
                             (dt-state-min st))
                          (or (minusp dst)
                              (= (sb-sys:signed-sap-ref-32 tm-sap 32)
                                 dst)))))))))))

(defun %dt-finalize (st tz)
  "Apply the offsets of ST and convert to (VALUES EPOCH NSEC T) or NIL."
  ;; Epochs of any size.
  (declare (type dt-state st)
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%dt-default-time st)
  (if (not (%dt-in-range-p st))
      (values nil nil nil)
      (let ((base-ep (dt-state-base-epoch st)))
        (when (and base-ep
                   (null (dt-state-weekday st))
                   (zerop (dt-state-rel-months st))
                   (zerop (dt-state-rel-days st)))
          (let ((final (+ base-ep (dt-state-rel-seconds st))))
            (return-from %dt-finalize
              (if (typep final 'sec)
                  (values final (dt-state-nsec st) t)
                  (values nil nil nil)))))
        (multiple-value-bind (y m d)
            (%moved-date (dt-state-year st) (dt-state-month st)
                         (dt-state-day st) 0 (%dt-weekday-days st))
          (with-tz tz
            (let* ((local (and (dt-state-has-time st)
                               (not (dt-state-tz-off st))
                               (not (dt-state-local-dst st))))
                   (base (cond ((not (%dt-zone-name-fits-p st y m d)) nil)
                               (local
                                (values (%tm-to-epoch y m d (dt-state-hour st)
                                                      (dt-state-min st)
                                                      (dt-state-sec st))))
                               (t (%dt-epoch st y m d))))
                   (epoch (and base (%dt-shift-calendar st y m d base))))
              (if epoch
                  (let ((final (+ (the sec epoch) (dt-state-rel-seconds st))))
                    (if (typep final 'sec)
                        (values final (dt-state-nsec st) t)
                        (values nil nil nil)))
                  (values nil nil nil))))))))

(defun %dt-init-state (tz has-date &optional base-epoch (base-nsec 0))
  "Create a dt-state initialized from current wall-clock time (or BASE-EPOCH)
in TZ."
  (let ((now-sec base-epoch)
        (now-nsec base-nsec))
    (declare (type (or null sec) now-sec)
             (type nsec now-nsec))
    (unless now-sec
      (multiple-value-bind (cur-sec cur-nsec) (current-time)
        (if cur-sec
            (setf now-sec cur-sec now-nsec cur-nsec)
            (setf now-sec 0 now-nsec 0))))
    (multiple-value-bind (cur-y cur-m cur-d cur-h cur-mi cur-s cur-wday isdst)
        (%epoch-to-tm-fields now-sec tz)
      (when cur-y
        (make-dt-state :cur-y cur-y :cur-m cur-m :cur-d cur-d
                       :cur-h cur-h :cur-mi cur-mi :cur-s cur-s
                       :cur-wday cur-wday :cur-isdst isdst :now-nsec now-nsec
                       :year cur-y :month cur-m :day cur-d
                       :hour (if base-epoch cur-h 0)
                       :min (if base-epoch cur-mi 0)
                       :sec (if base-epoch cur-s 0)
                       :nsec (if base-epoch now-nsec 0)
                       :has-date has-date
                       :has-time (and base-epoch t)
                       :year-given (and base-epoch t)
                       :base-epoch base-epoch)))))

(defun %parse-datetime (str default-tz)
  "Parse GNU date -d STRING. Returns (VALUES SEC NSEC T) or (VALUES NIL NIL
NIL)."
  (multiple-value-bind (inline-tz body) (%extract-inline-tz str)
    (let* ((len (length body))
           (ws (or (position-if-not #'%ws-char-p body :end len) len))
           (we (if (< ws len)
                   (1+ (or (position-if-not #'%ws-char-p body
                                            :start ws :end len :from-end t)
                           ws))
                   ws))
           (tz (or inline-tz default-tz)))
      (when (and (< ws we) (char= (char body ws) #\@))
        (let ((tok-end (or (position-if #'%ws-char-p body :start ws :end we)
                           we)))
          (multiple-value-bind (ep-sec ep-nsec ok)
              (%parse-epoch-string body ws tok-end)
            (unless ok
              (return-from %parse-datetime (values nil nil nil)))
            (when (= tok-end we)
              (return-from %parse-datetime (values ep-sec ep-nsec t)))
            (let ((st (%dt-init-state tz t ep-sec ep-nsec))
                  (toks (%tokenize-datetime body tok-end we)))
              (unless st
                (return-from %parse-datetime (values nil nil nil)))
              (setf (dt-state-tz st) tz)
              (loop while toks
                    do (multiple-value-bind (ok next)
                           (%dt-step-in-place st toks)
                         (unless ok
                           (return-from %parse-datetime (values nil nil nil)))
                         (setf toks next)))
              (return-from %parse-datetime (%dt-finalize st tz))))))
      (let* ((st (%dt-init-state tz (= ws we)))
             (toks (if (null st) nil (%tokenize-datetime body ws we))))
        (unless st
          (return-from %parse-datetime (values nil nil nil)))
        (setf (dt-state-tz st) tz)
        (loop while toks
              do (multiple-value-bind (ok next) (%dt-step-in-place st toks)
                   (unless ok
                     (return-from %parse-datetime (values nil nil nil)))
                   (setf toks next)))
        (%dt-finalize st tz)))))


;;; Public entry points: accept any STRING and hand SIMPLE-CHARACTER-STRINGs to
;;; the typed implementation above.

(declaim
 (ftype (function (string) (values simple-string &optional)) adjust-resolution)
 (ftype (function (string) (values (or null sec) (or null sec) (or null errno)
                                   &optional))
        file-mtime)
 (ftype (function (string sec nsec (or null string) t)
                  (values (or null simple-string) &optional))
        format-date)
 (ftype (function (string (or null string))
                  (values (or null sec) (or null nsec) boolean &optional))
        parse-posix-time parse-datetime))

(defun adjust-resolution (format)
  (%adjust-resolution (cstr format)))

(defun file-mtime (path)
  (%file-mtime (cstr path)))

(defun format-date (format sec nsec tzstring use-c-locale)
  (%format-date (cstr format) sec nsec (and tzstring (cstr tzstring))
                use-c-locale))

(defun parse-posix-time (str tzstring)
  (%parse-posix-time (cstr str) (and tzstring (cstr tzstring))))

(defun parse-datetime (str default-tz)
  (%parse-datetime (cstr str) (and default-tz (cstr default-tz))))
;;; api.cl ends here

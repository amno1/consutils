;; common.cl
;; Copyright (C) 2026  Arthur Miller

;; Author: Arthur Miller <arthur.miller@live.com>
;; Keywords: 

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;; Code:

(declaim (optimize (speed 3) (safety 1)))

(in-package :sb-posix)

#+unix
(eval-when (:compile-toplevel :load-toplevel :execute)
  (declaim
   (inline sysconf pread posix-read aligned-alloc alien-free posix-fadvise))

  (define-call "posix_fadvise" int minusp
    (fd file-descriptor) (offset off-t) (size off-t) (advice int))

  (unless (fboundp 'sysconf)
    (define-alien-routine sysconf int (name int)))

  ;; Stock SB-POSIX does not define raw libc read/pread on SAPs; wrap them here.
  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
   (define-alien-routine ("read" posix-read) sb-alien:long
    (fd sb-alien:int)
    (buf sb-sys:system-area-pointer)
    (count sb-alien:size-t)))

  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
   (define-alien-routine ("pread" pread) sb-alien:long
    (fd sb-alien:int)
    (buf sb-sys:system-area-pointer)
    (count sb-alien:unsigned-long)
    (offset sb-alien:long)))

  (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
   (define-alien-routine ("aligned_alloc" aligned-alloc)
       sb-sys:system-area-pointer
     (alignment sb-alien:size-t)
     (size sb-alien:size-t)))

  (define-alien-routine ("free" alien-free) sb-alien:void
    (ptr sb-sys:system-area-pointer))

  (export 'sysconf :sb-posix)
  (export 'posix-fadvise :sb-posix)
  (export 'posix-read :sb-posix)
  (export 'pread :sb-posix)
  (export 'aligned-alloc :sb-posix)
  (export 'alien-free :sb-posix))

(in-package :wordcount.api)

(defconstant +default-chunk-size+ (* 1024 1024))
(defconstant +sc-nprocessors-onln+ 84)

(declaim (inline round-up-64))
(defun round-up-64 (n)
  "Round N up to the nearest multiple of 64."
  (declare (type fixnum n))
  (the fixnum (logandc2 (+ n 63) 63)))

(declaim (ftype (function () (values (integer 1 #.most-positive-fixnum)
                                     &optional)) ncpus))
(defun ncpus ()
  (let ((val (sb-posix:sysconf +sc-nprocessors-onln+)))
    (if (< val 1) 1 val)))

;; Both call sites (WC.CL, MAIN.CL) always pass exactly the 3 flags
;; count-lines/count-words/count-characters, so the result is always
;; in [0,7] -- declared here so callers can open-code ZEROP/CASE on
;; the mask instead of falling back to generic NUMBER comparisons.
(declaim (ftype (function (&rest t) (unsigned-byte 3)) make-dispatch-mask))
(defun make-dispatch-mask (&rest flags)
  "Produces an OR-ed bitmask where each flag corresponds to a bit.
   The first flag provided becomes the most significant bit."
  (let ((mask 0))
    (declare (type (unsigned-byte 3) mask))
    (dolist (flag flags)
      (setf mask (logior (ash mask 1) (if flag 1 0))))
    mask))

(defun resolve-wc-environment (&optional encoding-override posixly-override)
  "Resolve locale UTF-8 status and POSIXLY_CORRECT flag.
Calls LC_CTYPE setlocale(\"\") + nl_langinfo(CODESET) and checks getenv.
ENCODING-OVERRIDE may be NIL (auto from locale), :ASCII, :UTF8, or :UTF8-STRICT.
POSIXLY-OVERRIDE may be :AUTO (check POSIXLY_CORRECT env) or boolean.
Returns (VALUES UTF8-P STRICT-P POSIXLY-CORRECT-P)."
  (%setlocale +lc-ctype+ "")
  (let* ((codeset (%nl-langinfo +codeset+))
         (locale-utf8 (and codeset (search "utf" codeset :test #'char-equal)
                           t))
         (utf8-p (ecase encoding-override
                   ((nil) locale-utf8)
                   (:ascii nil)
                   ((:utf8 :utf8-strict) t)))
         (strict-p (eq encoding-override :utf8-strict))
         (posixly-p (if (eq posixly-override :auto)
                        (not (null (%getenv "POSIXLY_CORRECT")))
                        (not (null posixly-override)))))
    (values (not (null utf8-p)) strict-p posixly-p)))

;;; common.cl ends here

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

;;; statx/statfs queries, Linux filesystem magic table, mode/type/time
;;; formatters, QUOTING_STYLE handling, mount point discovery, and
;;; directive/escape printing.

;;; Code:

(in-package :stat.api)

(declaim (optimize (speed 3) (safety 1)))


;;; Data structures & statx / statfs queries

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (statx-info (:copier nil))
    (blksize 0 :type u32)
    (nlink 0 :type u32)
    (uid 0 :type u32)
    (gid 0 :type u32)
    (mode 0 :type (unsigned-byte 16))
    (ino 0 :type u64)
    (size 0 :type u64)
    (blocks 0 :type u64)
    (atime-sec 0 :type s64)
    (atime-nsec 0 :type (signed-byte 32))
    (btime-sec -1 :type s64)
    (btime-nsec -1 :type (signed-byte 32))
    (ctime-sec 0 :type s64)
    (ctime-nsec 0 :type (signed-byte 32))
    (mtime-sec 0 :type s64)
    (mtime-nsec 0 :type (signed-byte 32))
    (rdev-major 0 :type u32)
    (rdev-minor 0 :type u32)
    (dev-major 0 :type u32)
    (dev-minor 0 :type u32)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (statfs-info (:copier nil))
    (f-type 0 :type u64)
    (f-bsize 0 :type u64)
    (f-blocks 0 :type s64)
    (f-bfree 0 :type s64)
    (f-bavail 0 :type s64)
    (f-files 0 :type u64)
    (f-ffree 0 :type s64)
    (f-fsid 0 :type u64)
    (f-namelen 0 :type u64)
    (f-frsize 0 :type u64)))

(declaim (inline gnu-dev-makedev))
(defun gnu-dev-makedev (major minor)
  (declare (type u32 major minor))
  ;; The device number is an unsigned long, boxed in the out-of-line copy.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (logior (logand minor #xff)
          (ash (logand major #xfff) 8)
          (ash (logand minor #xffffff00) 12)
          (ash (logand major #xfffff000) 32)))

;; &optional in these types says that no further values are returned.  Without
;; it callers could not rely on the number of values.
(declaim (ftype (function (string)
                          (values (or null u64) &optional (or null u64)))
                %c-stat-dev-ino)
         (ftype (function (string fixnum) (values fixnum &optional))
                %format-code-offset)
         (ftype (function (string) (values (unsigned-byte 32) &optional))
                format-to-mask))

(declaim (inline mode-type %null-sap-p %skip-digits))
(defun mode-type (mode)
  "Return the S_IFMT file-type bits of MODE."
  (declare (type (unsigned-byte 32) mode))
  (logand mode +s-ifmt+))

(defun %null-sap-p (sap)
  "Return true if SAP is the null pointer."
  (declare (type sb-sys:system-area-pointer sap))
  (sb-sys:sap= sap (sb-sys:int-sap 0)))

(defun %skip-digits (string start)
  "Return the first index from START of STRING that is not an ASCII digit."
  (declare (type cstring string)
           (type fixnum start)
           (inline decimal-digit-char-p))
  (loop with len of-type fixnum = (length string)
        with i of-type fixnum = start
        while (and (< i len) (decimal-digit-char-p (char string i) :ascii))
        do (incf i)
        finally (return i)))

(defun %format-code-offset (format idx)
  "Return where the letter of the directive at IDX of FORMAT is."
  (declare (type fixnum idx))
  (with-cstrings (format)
    (let* ((flags-end (%skip-flags format (1+ idx)))
           (width-end (%skip-digits format flags-end)))
      (if (and (< width-end (length format))
               (char= (char format width-end) #\.))
          (%skip-digits format (1+ width-end))
          width-end))))

(declaim (inline %mask-bits %modifier-p))
(defun %mask-bits (ch)
  "Return the statx mask bits the directive letter CH needs."
  (declare (type character ch))
  (case ch
    (#\N +statx-type+)
    ((#\d #\D #\a #\t #\T #\r #\R) +statx-mode+)
    (#\A (logior +statx-type+ +statx-mode+))
    (#\i +statx-ino+)
    ((#\f #\F) +statx-basic-stats+)
    (#\h +statx-nlink+)
    ((#\u #\U) +statx-uid+)
    ((#\g #\G) +statx-gid+)
    (#\m (logior +statx-type+ +statx-ino+))
    (#\s +statx-size+)
    (#\b +statx-blocks+)
    ((#\w #\W) +statx-btime+)
    ((#\x #\X) +statx-atime+)
    ((#\y #\Y) +statx-mtime+)
    ((#\z #\Z) +statx-ctime+)
    (t 0)))

(defun %modifierp (fch next fs-p)
  "Return true if FCH modifies the directive letter NEXT."
  (declare (type character fch)
           (type (or null character) next))
  (and next
       (or (and (char= fch #\Q) (char= next #\n))
           (and (not fs-p)
                (find fch "HL")
                (find next "dr")))))

(defun %directive-end (format percent)
  "Return the index of the last letter of the directive at PERCENT, or NIL."
  (declare (type cstring format)
           (type fixnum percent))
  (let ((len (length format))
        (end (%format-code-offset format percent)))
    (when (< end len)
      (let ((next (when (< (1+ end) len) (char format (1+ end)))))
        (if (%modifierp (char format end) next nil)
            (1+ end)
            end)))))

(defun format-to-mask (format)
  "Compute statx mask bits needed by FORMAT."
  (with-cstrings (format)
    (loop with mask of-type (unsigned-byte 32) = 0
          for percent = (position #\% format)
            then (position #\% format :start (1+ end))
          for end = (and percent (%directive-end format percent))
          while end
          do (setf mask (logior mask (%mask-bits (char format end))))
          finally (return (if (zerop mask) +statx-basic-stats+ mask)))))

(declaim (inline %statx-flags))
(defun %statx-flags (stdin-p follow-links-p cached-mode)
  "Return the flags argument of statx(2)."
  (logior (cond (stdin-p +at-empty-path+)
                ((not follow-links-p) +at-symlink-nofollow+)
                (t 0))
          (ecase cached-mode
            (:default +at-no-automount+)
            (:never +at-statx-force-sync+)
            (:always (logior +at-statx-dont-sync+ +at-no-automount+)))))

(defun %parse-statx (sap)
  "Return the struct statx at SAP as a STATX-INFO."
  (declare (type sb-sys:system-area-pointer sap))
  ;; The raw values are stored into structure slots (boxed unsigned/signed
  ;; words).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((has-btime (logtest (sb-sys:sap-ref-32 sap 0) +statx-btime+)))
    (make-statx-info
     :blksize (sb-sys:sap-ref-32 sap 4)
     :nlink (sb-sys:sap-ref-32 sap 16)
     :uid (sb-sys:sap-ref-32 sap 20)
     :gid (sb-sys:sap-ref-32 sap 24)
     :mode (sb-sys:sap-ref-16 sap 28)
     :ino (sb-sys:sap-ref-64 sap 32)
     :size (sb-sys:sap-ref-64 sap 40)
     :blocks (sb-sys:sap-ref-64 sap 48)
     :atime-sec (sb-sys:signed-sap-ref-64 sap 64)
     :atime-nsec (sb-sys:signed-sap-ref-32 sap 72)
     :btime-sec (if has-btime (sb-sys:signed-sap-ref-64 sap 80) -1)
     :btime-nsec (if has-btime (sb-sys:signed-sap-ref-32 sap 88) -1)
     :ctime-sec (sb-sys:signed-sap-ref-64 sap 96)
     :ctime-nsec (sb-sys:signed-sap-ref-32 sap 104)
     :mtime-sec (sb-sys:signed-sap-ref-64 sap 112)
     :mtime-nsec (sb-sys:signed-sap-ref-32 sap 120)
     :rdev-major (sb-sys:sap-ref-32 sap 128)
     :rdev-minor (sb-sys:sap-ref-32 sap 132)
     :dev-major (sb-sys:sap-ref-32 sap 136)
     :dev-minor (sb-sys:sap-ref-32 sap 140))))

(defun query-statx (filename follow-links-p cached-mode mask)
  "Invoke statx(2) on FILENAME, or on fd 0 when it is \"-\".

Returns (values info errno)."
  ;; The error number is boxed with the info.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (filename)
    (let ((stdin-p (equal filename "-")))
      ;; struct statx, which the kernel fills in whole.
      (sb-alien:with-alien ((buf (array (sb-alien:unsigned 64) 32)))
        (let ((sap (sb-alien:alien-sap buf)))
          (clear-errno)
          (if (< (%statx (if stdin-p 0 +at-fdcwd+)
                         (if stdin-p "" filename)
                         (%statx-flags stdin-p follow-links-p cached-mode)
                         mask sap)
                 0)
              (values nil (errno))
              (values (%parse-statx sap) 0)))))))

(defun query-statfs (filename)
  "Invoke statfs(2) on FILENAME. Returns (values statfs-info errno)."
  ;; The raw values are stored into structure slots (boxed words).
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((buf (array (sb-alien:unsigned 64) 16)))
    (let ((sap (sb-alien:alien-sap buf)))
      (clear-errno)
      (when (< (%statfs filename sap) 0)
        (return-from query-statfs (values nil (errno))))
      (values
       (make-statfs-info
        :f-type (sb-sys:sap-ref-64 sap 0)
        :f-bsize (sb-sys:sap-ref-64 sap 8)
        :f-blocks (sb-sys:signed-sap-ref-64 sap 16)
        :f-bfree (sb-sys:signed-sap-ref-64 sap 24)
        :f-bavail (sb-sys:signed-sap-ref-64 sap 32)
        :f-files (sb-sys:sap-ref-64 sap 40)
        :f-ffree (sb-sys:signed-sap-ref-64 sap 48)
        :f-fsid (logior (ash (sb-sys:sap-ref-32 sap 56) 32)
                        (sb-sys:sap-ref-32 sap 60))
        :f-namelen (sb-sys:sap-ref-64 sap 64)
        :f-frsize (sb-sys:sap-ref-64 sap 72))
       0))))


;;; Linux S_MAGIC_* filesystem name lookup

(defparameter *fs-magic-table*
  (let ((ht (make-hash-table :test #'eql)))
    (loop for (magic . name)
            in '((#x5A3C69F0 . "aafs") (#x61636673 . "acfs")
                 (#xADF5 . "adfs") (#xADFF . "affs") (#x5346414F . "afs")
                 (#x09041934 . "anon-inode FS") (#x61756673 . "aufs")
                 (#x0187 . "autofs") (#x13661366 . "balloon-kvm-fs")
                 (#xCA451A4E . "bcachefs") (#x42465331 . "befs")
                 (#x62646576 . "bdevfs") (#x1BADFACE . "bfs")
                 (#x6C6F6F70 . "binderfs") (#xCAFE4A11 . "bpf_fs")
                 (#x42494E4D . "binfmt_misc") (#x9123683E . "btrfs")
                 (#x73727279 . "btrfs_test") (#x00C36400 . "ceph")
                 (#x0027E0EB . "cgroupfs") (#x63677270 . "cgroup2fs")
                 (#xFF534D42 . "cifs") (#x73757245 . "coda")
                 (#x012FF7B7 . "coh") (#x62656570 . "configfs")
                 (#x28CD3D45 . "cramfs") (#x453DCD28 . "cramfs-wend")
                 (#x64646178 . "daxfs") (#x64626720 . "debugfs")
                 (#x1373 . "devfs") (#x454D444D . "devmem")
                 (#x1CD1 . "devpts") (#x444D4142 . "dma-buf-fs")
                 (#xF15F . "ecryptfs") (#xDE5E81E4 . "efivarfs")
                 (#x00414A53 . "efs") (#xE0F5E1E2 . "erofs")
                 (#x2011BAB0 . "exfat") (#x45584653 . "exfs")
                 (#x5DF5 . "exofs") (#x137D . "ext") (#xEF53 . "ext2/ext3")
                 (#xEF51 . "ext2") (#xF2F52010 . "f2fs")
                 (#x4641494C . "failfs") (#x4006 . "fat")
                 (#x19830326 . "fhgfs") (#x65735546 . "fuse")
                 (#x65735543 . "fusectl") (#x0BAD1DEA . "futexfs")
                 (#x01161970 . "gfs/gfs2") (#x47504653 . "gpfs")
                 (#x474D454D . "guest-memfd") (#x4244 . "hfs")
                 (#x482B . "hfs+") (#x4858 . "hfsx") (#x00C0FFEE . "hostfs")
                 (#xF995E849 . "hpfs") (#x958458F6 . "hugetlbfs")
                 (#x11307854 . "inodefs") (#x013111A8 . "ibrix")
                 (#x2BAD1DEA . "inotifyfs") (#x9660 . "isofs")
                 (#x4004 . "isofs") (#x4000 . "isofs") (#x07C0 . "jffs")
                 (#x72B6 . "jffs2") (#x3153464A . "jfs")
                 (#x6B414653 . "k-afs") (#xC97E8168 . "logfs")
                 (#x0BD00BD0 . "lustre") (#x5346314D . "m1fs")
                 (#x137F . "minix") (#x138F . "minix (30 char.)")
                 (#x2468 . "minix v2") (#x2478 . "minix v2 (30 char.)")
                 (#x4D5A . "minix3") (#x19800202 . "mqueue")
                 (#x4D44 . "msdos") (#x564C . "novell") (#x6969 . "nfs")
                 (#x6E667364 . "nfsd") (#x3434 . "nilfs")
                 (#x6E736673 . "nsfs") (#x5346544E . "ntfs")
                 (#x4E554C4C . "nullfs") (#x9FA1 . "openprom")
                 (#x7461636F . "ocfs2") (#x794C7630 . "overlayfs")
                 (#xAAD7AAEA . "panfs") (#x50494446 . "pidfs")
                 (#x50495045 . "pipefs") (#xC7571590 . "ppc-cmm-fs")
                 (#x7C7C6673 . "prl_fs") (#x9FA0 . "proc")
                 (#x6165676C . "pstorefs") (#x002F . "qnx4")
                 (#x68191122 . "qnx6") (#x858458F6 . "ramfs")
                 (#x07655821 . "rdt") (#x52654973 . "reiserfs")
                 (#x7275 . "romfs") (#x67596969 . "rpc_pipefs")
                 (#x5DCA2DF5 . "sdcardfs") (#x5345434D . "secretmem")
                 (#x73636673 . "securityfs") (#xF97CFF8C . "selinux")
                 (#x43415D53 . "smackfs") (#x517B . "smb")
                 (#xFE534D42 . "smb2") (#xBEEFDEAD . "snfs")
                 (#x534F434B . "sockfs") (#x73717368 . "squashfs")
                 (#x62656572 . "sysfs") (#x012FF7B6 . "sysv2")
                 (#x012FF7B5 . "sysv4") (#x01021994 . "tmpfs")
                 (#x74726163 . "tracefs") (#x24051905 . "ubifs")
                 (#x15013346 . "udf") (#x00011954 . "ufs")
                 (#x54190100 . "ufs") (#x9FA2 . "usbdevfs")
                 (#x01021997 . "v9fs") (#x786F4256 . "vboxsf")
                 (#xBACBACBC . "vmhgfs") (#xA501FCF5 . "vxfs")
                 (#x565A4653 . "vzfs") (#x53464846 . "wslfs")
                 (#xABBA1974 . "xenfs") (#x012FF7B4 . "xenix")
                 (#x58465342 . "xfs") (#x012FD16D . "xia")
                 (#x0033 . "z3fold") (#x2FC12FC1 . "zfs")
                 (#x5A4F4653 . "zonefs") (#x58295829 . "zsmallocfs"))
          do (setf (gethash magic ht) name))
    ht))

(defun human-fstype (f-type)
  (or (gethash f-type *fs-magic-table*)
      (format nil "UNKNOWN (0x~x)" f-type)))


;;; Access permissions, file type, human timestamps

(declaim (inline %type-char))
(defun %type-char (mode)
  "Return the ls letter for the file type in MODE."
  (declare (type (unsigned-byte 32) mode))
  (let ((type (mode-type mode)))
    (cond ((= type +s-ifreg+) #\-)
          ((= type +s-ifdir+) #\d)
          ((= type +s-ifblk+) #\b)
          ((= type +s-ifchr+) #\c)
          ((= type +s-iflnk+) #\l)
          ((= type +s-ififo+) #\p)
          ((= type +s-ifsock+) #\s)
          (t #\?))))

(defun %permission-chars (string at mode shift special-bit special)
  "Put the three ls letters for one class of users into STRING from AT on.

SHIFT       is where the class's permission bits start in MODE.
SPECIAL-BIT is the set-id or sticky bit shown in the execute position.
SPECIAL     is its letter when execute permission is set as well."
  (declare (type simple-string string)
           (type (integer 0 7) at)
           (type (unsigned-byte 32) mode)
           (type (integer 0 6) shift)
           (type (unsigned-byte 12) special-bit)
           (type base-char special))
  (let ((bits (ldb (byte 3 shift) mode)))
    (setf (char string at) (if (logtest bits 4) #\r #\-)
          (char string (+ at 1)) (if (logtest bits 2) #\w #\-)
          (char string (+ at 2))
          (cond ((logtest mode special-bit)
                 (if (logtest bits 1) special (char-upcase special)))
                ((logtest bits 1) #\x)
                (t #\-)))))

(defun human-access (mode)
  "Format file MODE bits as 10-character ls-style permission string (%A)."
  (declare (type (unsigned-byte 32) mode))
  (let ((string (make-string 10)))
    (setf (char string 0) (%type-char mode))
    (%permission-chars string 1 mode 6 #o4000 #\s)
    (%permission-chars string 4 mode 3 #o2000 #\s)
    (%permission-chars string 7 mode 0 #o1000 #\t)
    string))

(defun file-type-string (mode size)
  "Return GNU file_type string for MODE and SIZE (%F)."
  (declare (type (unsigned-byte 32) mode)
           (type u64 size))
  (let ((fmt (mode-type mode)))
    (cond
      ((= fmt +s-ifreg+) (if (zerop size) "regular empty file" "regular file"))
      ((= fmt +s-ifdir+) "directory")
      ((= fmt +s-iflnk+) "symbolic link")
      ((= fmt +s-ifblk+) "block special file")
      ((= fmt +s-ifchr+) "character special file")
      ((= fmt +s-ififo+) "fifo")
      ((= fmt +s-ifsock+) "socket")
      (t "weird file"))))

(defun %split-seconds (sec nsec precision)
  "Return seconds, fraction and minus-zero-p of the time SEC + NSEC.

PRECISION is the number of fraction digits wanted.  A negative time is
turned into the form it is printed in, rounding towards minus infinity."
  (declare (type s64 sec)
           (type (integer 0 999999999) nsec)
           (type (integer 0 #.+int-max+) precision))
  ;; Seconds are any signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((divisor (svref #(1 10 100 1000 10000 100000 1000000 10000000
                           100000000 1000000000)
                         (the (integer 0 9) (max 0 (- 9 precision)))))
         (frac (truncate nsec divisor)))
    (declare (type (integer 1 1000000000) divisor)
             (type fixnum frac))
    (if (not (and (< sec 0) (/= nsec 0)))
        (values sec frac nil)
        (let* ((units (truncate 1000000000 divisor))
               (neg-frac (- units frac)))
          (declare (type fixnum units neg-frac))
          (if (= neg-frac units)
              (values sec 0 nil)
              (let ((s (1+ (the (integer -9223372036854775808 -1) sec))))
                (values s neg-frac (zerop s))))))))

(declaim (inline %seconds-time))
(defun %seconds-time (sec nsec)
  "Format SEC and NSEC as a plain number, for times with no calendar date."
  (declare (type s64 sec)
           (type (integer -1 999999999) nsec))
  ;; Seconds are any signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (minusp nsec)
      (format nil "~d" sec)
      (multiple-value-bind (s frac minus-zero) (%split-seconds sec nsec 9)
        (format nil "~:[~;-~]~d.~9,'0d" minus-zero s frac))))

(defun %time-string (ymd n1 nsec zone n2)
  "Write the N1 bytes at YMD, the nine digits of NSEC and the N2 bytes at
ZONE."
  (declare (type sb-sys:system-area-pointer ymd zone)
           (type (integer 0 64) n1 n2)
           (type (integer 0 999999999) nsec))
  (let ((out (make-string (+ n1 n2 11)))
        (rest nsec))
    (declare (type (integer 0 999999999) rest))
    (dotimes (i n1)
      (setf (char out i) (code-char (sb-sys:sap-ref-8 ymd i))))
    (setf (char out n1) #\.
          (char out (+ n1 10)) #\Space)
    (loop for i of-type fixnum from (+ n1 9) downto (1+ n1)
          do (multiple-value-bind (more digit) (truncate rest 10)
               (setf (char out i) (code-char (+ 48 digit))
                     rest more)))
    (dotimes (i n2 out)
      (setf (char out (+ n1 11 i)) (code-char (sb-sys:sap-ref-8 zone i))))))

(defun %calendar-time (tmp sec nsec)
  "Format the struct tm at TMP and NSEC; SEC is used if strftime fails."
  (declare (type sb-sys:system-area-pointer tmp))
  ;; Seconds are any signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((ymd (array (sb-alien:unsigned 8) 64))
                        (zone (array (sb-alien:unsigned 8) 32)))
    (let* ((ymd-sap (sb-alien:alien-sap ymd))
           (zone-sap (sb-alien:alien-sap zone))
           (n1 (the (integer 0 64)
                    (%strftime ymd-sap 64 "%Y-%m-%d %H:%M:%S" tmp)))
           (n2 (the (integer 0 32) (%strftime zone-sap 32 "%z" tmp))))
      (if (or (zerop n1) (zerop n2) (minusp nsec))
          (%seconds-time sec nsec)
          (%time-string ymd-sap n1 nsec zone-sap n2)))))

(defun human-time (sec nsec)
  "Format (SEC . NSEC) as `%Y-%m-%d %H:%M:%S.<09d> %z'."
  (declare (type s64 sec)
           (type (integer -1 999999999) nsec))
  ;; Seconds are any signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (sb-alien:with-alien ((time (array sb-alien:long 1))
                        (tm (array (sb-alien:unsigned 64) 8)))
    (let ((time-sap (sb-alien:alien-sap time))
          (tm-sap (sb-alien:alien-sap tm)))
      (setf (sb-sys:signed-sap-ref-64 time-sap 0) sec)
      (if (%null-sap-p (%localtime-r time-sap tm-sap))
          (%seconds-time sec nsec)
          (%calendar-time tm-sap sec nsec)))))

;;; Per-run caches (WITH-RUN-CACHES) and lazy QUOTING_STYLE for %N and %Qn
;;;
;;; Inside WITH-RUN-CACHES, each value is looked up at most once per run.
;;; Outside it these specials remain NIL, so only *ACTIVE-QUOTING-STYLE* still
;;; caches lazily; directives, /proc/mounts, and the decimal point are resolved
;;; on every call.

(defvar *active-quoting-style* nil)
(defvar *directives* nil
  "For each format string seen, the parsed directives, cached by their start
index.")
(defvar *mounts* nil
  "A cons holding the entries of /proc/mounts once they have been read.")
(defvar *decimal-point* nil
  "A cons holding the locale's decimal point once it has been asked for.")
(defmacro with-run-caches (&body body)
  "Run BODY, making each lookup that holds for a whole run once."
  `(let ((*active-quoting-style* nil)
         (*directives* (make-hash-table :test #'equal))
         (*mounts* (list :unread))
         (*decimal-point* (list nil)))
     ,@body))

(declaim (inline %resolve-quoting-style))
(defun %resolve-quoting-style ()
  "Return the quoting style, which is shell-escape by default."
  (or *active-quoting-style*
      (setf *active-quoting-style* (default-quoting-style))))

(declaim (inline format-quoted-name))
(defun format-quoted-name (name)
  "Return NAME quoted in the active quoting style."
  (quote-string (string-bytes name) (%resolve-quoting-style)
                :escape-space nil))

;;; Mount point discovery (%m) & SELinux (%C)

(defun %read-mounts ()
  "Read mount entries from /proc/mounts as (devname . mountdir) pairs."
  ;; The lines are strings of any length.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (handler-case
      (with-open-file (in "/proc/mounts" :direction :input
                                         :external-format :latin-1)
        (loop with device = nil
              with directory = nil
              for line = (read-line in nil nil)
              while line
              do (setf (values device directory) (parse-mount-line line))
              when device
                collect (cons device directory)))
    (error () nil)))

(declaim (inline %mounts))
(defun %mounts ()
  "Return the entries of /proc/mounts.  They are read once per run."
  (cond ((null *mounts*) (%read-mounts))
        ((eq (car *mounts*) :unread) (setf (car *mounts*) (%read-mounts)))
        (t (car *mounts*))))

(defun %c-stat-dev-ino (path)
  ;; The device and inode numbers are unsigned longs, boxed on return.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-file-status (status path)
    (values (st-dev status) (st-ino status))))

(defun %bind-mount-of-p (mount name dev ino)
  "Return true if MOUNT binds the file with DEV and INO onto NAME."
  (declare (type cons mount)
           (type cstring name)
           (type u64 dev)
           (type u64 ino))
  ;; Device and inode numbers are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((source (the cstring (car mount))))
    (and (plusp (length source))
         (char= (char source 0) #\/)
         (string= (the cstring (cdr mount)) name)
         (multiple-value-bind (ddev dino) (%c-stat-dev-ino source)
           (and ddev (= ddev dev) (= dino ino))))))

(defun %find-bind-mount (name)
  "Return the source of a bind mount onto NAME, or NIL."
  ;; Device and inode numbers are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (name)
    (multiple-value-bind (dev ino) (%c-stat-dev-ino name)
      (and dev
           (car (find-if (lambda (m) (%bind-mount-of-p m name dev ino))
                         (%mounts)))))))

(defun %diag-errno (err control &rest args)
  "Flush stdout before writing a diagnostic with optional ERR."
  ;; Format strings and rest args are dynamic at diagnostic sites.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (out-flush)
  (apply #'diag-errno err control args))

(defun %enter-directory (dir)
  "Make DIR the working directory; on failure diagnose and return NIL."
  (handler-case (progn (sb-posix:chdir dir) t)
    (sb-posix:syscall-error (e)
      (%diag-errno (sb-posix:syscall-errno e) "cannot change to directory ~a"
                   (quoteaf-arg dir))
      nil)))

(defun %enter-start (filename info)
  "Change to the directory where the mount point search starts.

Returns the device and inode numbers to start from, or NIL on failure."
  (declare (type cstring filename)
           (type statx-info info))
  ;; Device and inode numbers are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (= (mode-type (statx-info-mode info)) +s-ifdir+)
      (and (%enter-directory filename)
           (values (gnu-dev-makedev (statx-info-dev-major info)
                                    (statx-info-dev-minor info))
                   (statx-info-ino info)))
      (let ((dir (cstr (dir-name filename))))
        (when (%enter-directory dir)
          (multiple-value-bind (dev ino) (%c-stat-dev-ino ".")
            (unless dev
              (%diag-errno (errno) "cannot stat current directory (now ~a)"
                           (quoteaf-arg dir)))
            (values dev ino))))))

(defun %climb-to-mount-point (dev ino)
  "Go up to the root of the file system on device DEV; true on success.

INO is the inode number of the working directory."
  ;; Device and inode numbers are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (loop
    (multiple-value-bind (pdev pino) (%c-stat-dev-ino "..")
      (cond ((not pdev)
             (%diag-errno (errno) "cannot stat ~a" (quoteaf-arg ".."))
             (return nil))
            ((or (/= pdev dev) (= pino ino)) (return t))
            ((not (%enter-directory "..")) (return nil))
            (t (setf dev pdev
                     ino pino))))))

(defun %find-mount-point (filename info)
  "Return the mount point of FILENAME by going up from it, or NIL."
  ;; Device and inode numbers are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (filename)
    (let ((cwd-fd (%open "." sb-posix:o-rdonly 0)))
      (if (< cwd-fd 0)
          (progn (%diag-errno (errno) "cannot get current directory")
                 nil)
          (unwind-protect
               (multiple-value-bind (dev ino) (%enter-start filename info)
                 (and dev
                      (%climb-to-mount-point dev ino)
                      (handler-case (sb-posix:getcwd)
                        (sb-posix:syscall-error (e)
                          (%diag-errno (sb-posix:syscall-errno e)
                                       "cannot get current directory")
                          nil))))
            (handler-case (sb-posix:fchdir cwd-fd)
              (sb-posix:syscall-error ()))
            (%close cwd-fd))))))

(defun %resolve-path (filename)
  "Return the canonical name of FILENAME, or diagnose and return NIL."
  ;; Raw C pointers are boxed.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (clear-errno)
  (let ((sap (%realpath filename (sb-sys:int-sap 0))))
    (if (%null-sap-p sap)
        (progn
          (%diag-errno (errno) "failed to canonicalize ~a"
                       (quoteaf-arg filename))
          nil)
        (prog1
            (sap-byte-string sap)
          (%free sap)))))

(defun %mount-point-name (filename info follow-links-p)
  "Return what %m shows for FILENAME, or NIL if it cannot be found."
  (let* ((resolve-p (or follow-links-p
                        (/= (mode-type (statx-info-mode info)) +s-iflnk+)))
         (resolved (and resolve-p (%resolve-path filename))))
    (cond ((and resolve-p (null resolved)) nil)
          ((and resolved (%find-bind-mount resolved)))
          (t (let ((mount (%find-mount-point filename info)))
               (and mount (or (%find-bind-mount mount) mount)))))))

(defun %out-mount-point (filename info follow-links-p spec)
  "Output the %m directive; return true on failure."
  (let ((name (if (equal filename "-")
                  (progn
                    (%diag-errno sb-posix:enoent "failed to canonicalize ~a"
                                 (quoteaf-arg filename))
                    nil)
                  (%mount-point-name filename info follow-links-p))))
    (%emit-string spec (or name "?"))
    (null name)))

;;; Seconds since the epoch (%W %X %Y %Z)

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (epoch-layout (:copier nil))
    "Parsed layout for an epoch seconds directive (%W, %X, %Y, %Z)."
    (sec-spec nil :type (or null printf-spec))
    (width 0 :type (integer 0))
    (precision 0 :type (integer 0))))

(defun %epoch-precision (prefix dot end)
  "Return the precision PREFIX[..END) asks for with the period at DOT."
  (declare (type cstring prefix)
           (type fixnum dot end)
           (inline decimal-digit-char-p))
  ;; A precision can be written with any number of digits.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (and (< (1+ dot) end)
           (decimal-digit-char-p (char prefix (1+ dot)) :ascii))
      (values (%read-count prefix (1+ dot) end))
      9))

(defun %width-start (prefix start dot)
  "Return where the digits that end before DOT in PREFIX[START..DOT) begin."
  (declare (type cstring prefix)
           (type fixnum start dot)
           (inline decimal-digit-char-p))
  (loop with p of-type fixnum = dot
        while (and (> p start)
                   (decimal-digit-char-p (char prefix (1- p)) :ascii))
        do (decf p)
        finally (return p)))

(defun %parse-epoch-layout (prefix start end)
  "Parse the directive PREFIX[START..END) of a time given in seconds."
  (declare (type cstring prefix)
           (type fixnum start end)
           (inline decimal-digit-char-p))
  ;; Widths and precisions may exceed fixnum while parsing.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((dot (position #\. prefix :start start :end end))
         (precision (if dot (%epoch-precision prefix dot end) 0)))
    (cond
      ((not dot)
       (make-epoch-layout :sec-spec (%parse-spec prefix "'-+ 0"
                                                 :start start :end end)
                          :width 0
                          :precision 0))
      ((not (and (plusp precision)
                 (> dot start)
                 (decimal-digit-char-p (char prefix (1- dot)) :ascii)))
       (make-epoch-layout :sec-spec (%parse-spec prefix "'-+ 0"
                                                 :start start :end dot)
                          :width 0
                          :precision precision))
      (t
       (let* ((p (%width-start prefix start dot))
              (width (%read-count prefix p dot)))
         (when (or (> width +int-max+) (> precision +int-max+))
           (return-from %parse-epoch-layout
             (make-epoch-layout :sec-spec nil
                                :width width
                                :precision precision)))
         (when (and (> width 1) (char= (char prefix p) #\0))
           (incf p))
         (if (<= width 1)
             (make-epoch-layout
              :sec-spec (%parse-spec prefix "'-+ 0" :start start :end dot)
              :width width
              :precision precision)
             (let* ((dp (cstr (cached-decimal-point *decimal-point*)))
                    (dp-len (length dp))
                    (sec-spec (%parse-spec prefix "'-+ 0"
                                           :start start :end p))
                    (room (if (< dp-len width) (- width dp-len) 0))
                    (sec-width (- room precision)))
               (when (and (> room 1) (> sec-width 1))
                 (if (printf-spec-left-p sec-spec)
                     (setf (printf-spec-left-p sec-spec) nil)
                     (setf (printf-spec-width sec-spec) sec-width)))
               (make-epoch-layout :sec-spec sec-spec
                                  :width width
                                  :precision precision))))))))

(defun %emit-fraction (dp frac precision width int-len)
  "Output the decimal point and the fraction of a time.

DP        is the decimal point.
FRAC      is the fraction, in at most nine digits.
PRECISION is the number of fraction digits wanted.
WIDTH     is the width of the whole directive.
INT-LEN   is the number of bytes the whole seconds took."
  (declare (type cstring dp)
           (type fixnum frac)
           (type (integer 1 #.+int-max+) precision)
           (type (integer 0 #.+int-max+) width)
           (type fixnum int-len))
  ;; Widths go up to the largest int.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((prec (min precision 9))
         (trailing-prec (- precision prec))
         (ilen (max 0 int-len))
         (dp-len (length dp))
         (trailing-width (if (and (< ilen width) (< dp-len (- width ilen)))
                             (- width ilen dp-len prec)
                             0))
         (buf (make-array 9 :element-type '(unsigned-byte 8)))
         (rest frac))
    (declare (dynamic-extent buf)
             (type (integer 0 999999999) rest))
    (loop for i of-type fixnum from (1- prec) downto 0
          do (multiple-value-bind (more digit) (truncate rest 10)
               (setf (aref buf i) (+ 48 digit)
                     rest more)))
    (out-push-string dp)
    (%push-octets buf 0 prec)
    (%push-repeated #\0 trailing-prec)
    (%push-repeated #\Space (max 0 (- trailing-width trailing-prec)))))

(defun %emit-epoch-sec (layout-or-prefix tv-sec tv-nsec)
  "Emit epoch seconds and a decimal fraction as stat.c's out_epoch_sec does."
  (declare (type (or string epoch-layout) layout-or-prefix)
           (type s64 tv-sec)
           (type (integer 0 999999999) tv-nsec))
  ;; The seconds are passed on as boxed integers.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((layout (if (typep layout-or-prefix 'epoch-layout)
                     layout-or-prefix
                     (with-cstrings (layout-or-prefix)
                       (%parse-epoch-layout layout-or-prefix 0
                                            (length layout-or-prefix)))))
         (width (epoch-layout-width layout))
         (precision (epoch-layout-precision layout))
         (sec-spec (epoch-layout-sec-spec layout)))
    (when (or (> width +int-max+) (> precision +int-max+) (null sec-spec))
      (return-from %emit-epoch-sec 0))
    (multiple-value-bind (sec frac minus-zero)
        (%split-seconds tv-sec tv-nsec precision)
      (let ((int-len (if minus-zero
                         (%emit-minus-zero sec-spec)
                         (%emit-int sec-spec sec))))
        (when (plusp precision)
          (%emit-fraction (cstr (cached-decimal-point *decimal-point*))
                          frac precision width int-len))))))

(declaim (inline %read-symlink))
(defun %read-symlink (filename size-hint)
  "Return the target of the link FILENAME, or NIL and the errno."
  ;; The size of the file is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  ;; The size the file claims is only a first guess, and not to be trusted.
  (readlink-string filename :size (max 128 (min 65536 (+ 1 size-hint)))))

;;; Per-specifier formatters (stat & statfs) and escape interpreter

(defun %print-quoted-link (spec filename info)
  "Output the %N directive; return true on failure."
  (declare (type statx-info info))
  ;; The size of the link is any unsigned long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (%emit-string spec (format-quoted-name filename))
  (if (/= (mode-type (statx-info-mode info)) +s-iflnk+)
      nil
      (multiple-value-bind (target err)
          (%read-symlink filename (statx-info-size info))
        (cond (target
               (out-push-string " -> ")
               (%emit-string spec (format-quoted-name target))
               nil)
              (t
               (%diag-errno err "cannot read symbolic link ~a"
                            (quoteaf-arg filename))
               t)))))

(declaim (inline %device-number))
(defun %device-number (mod major minor)
  "Return the number the modifier MOD asks for of a device MAJOR, MINOR."
  (declare (type u32 major)
           (type u32 minor))
  ;; Device numbers are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (case mod
    (#\H major)
    (#\L minor)
    (t (gnu-dev-makedev major minor))))

(defun %print-device-spec (prefix mod ch info)
  "Output one of the device directives %d %D %r %R %t %T."
  (declare (type statx-info info))
  ;; Device numbers are unsigned longs.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((major (statx-info-dev-major info))
        (minor (statx-info-dev-minor info))
        (rmajor (statx-info-rdev-major info))
        (rminor (statx-info-rdev-minor info)))
    (case ch
      (#\d (%emit-uint prefix (%device-number mod major minor)))
      (#\D (%emit-hex prefix (gnu-dev-makedev major minor)))
      (#\r (%emit-uint prefix (%device-number mod rmajor rminor)))
      (#\R (%emit-hex prefix (gnu-dev-makedev rmajor rminor)))
      (#\t (%emit-hex prefix rmajor))
      (#\T (%emit-hex prefix rminor)))))

(defun %print-owner-spec (prefix ch info)
  "Output one of the owner directives %u %U %g %G."
  (declare (type statx-info info))
  ;; Ids are boxed to be handed on.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (case ch
    (#\u (%emit-uint prefix (statx-info-uid info)))
    (#\g (%emit-uint prefix (statx-info-gid info)))
    (#\U (let ((pw (lookup-pwuid (statx-info-uid info))))
           (%emit-string prefix (if pw (user-entry-name pw) "UNKNOWN"))))
    (#\G (let ((gr (lookup-grgid (statx-info-gid info))))
           (%emit-string prefix
                         (if gr (group-entry-name gr) "UNKNOWN"))))))

(defun %print-birth-spec (prefix ch info)
  "Output %w or %W, the time of birth, which may be unknown."
  (declare (type statx-info info))
  ;; Seconds are any signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((sec (statx-info-btime-sec info))
        (nsec (statx-info-btime-nsec info)))
    (cond ((char= ch #\W)
           (if (< nsec 0)
               (%emit-epoch-sec prefix 0 0)
               (%emit-epoch-sec prefix sec nsec)))
          ((< nsec 0) (%emit-string prefix "-"))
          (t (%emit-string prefix (human-time sec nsec))))))

(defun %print-time-spec (prefix ch info)
  "Output one of the time directives %w %x %y %z, or its upper case form."
  (declare (type statx-info info))
  ;; Seconds are any signed long.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (flet ((readable (sec nsec)
           (%emit-string prefix (human-time sec nsec))))
    (case ch
      ((#\w #\W) (%print-birth-spec prefix ch info))
      (#\x (readable (statx-info-atime-sec info)
                     (statx-info-atime-nsec info)))
      (#\X (%emit-epoch-sec prefix (statx-info-atime-sec info)
                            (statx-info-atime-nsec info)))
      (#\y (readable (statx-info-mtime-sec info)
                     (statx-info-mtime-nsec info)))
      (#\Y (%emit-epoch-sec prefix (statx-info-mtime-sec info)
                            (statx-info-mtime-nsec info)))
      (#\z (readable (statx-info-ctime-sec info)
                     (statx-info-ctime-nsec info)))
      (#\Z (%emit-epoch-sec prefix (statx-info-ctime-sec info)
                            (statx-info-ctime-nsec info))))))

(defun %print-context-spec (prefix filename follow-links-p)
  "Output the %C directive; return true on failure."
  (multiple-value-bind (context err)
      (if (equal filename "-")
          (fd-context 0)
          (file-context filename follow-links-p))
    (unless context
      ;; What was printed before the failure comes first, as with GNU.
      (%diag-errno err "failed to get security context of ~a"
                   (quoteaf-arg filename)))
    (%emit-string prefix (or context "?"))
    (null context)))

(declaim (inline %emit-unknown-directive %print-name-spec))
(defun %emit-unknown-directive ()
  "Emit '?' for an unrecognized directive and return NIL."
  (out-push-byte #.(char-code #\?))
  nil)

(defun %print-name-spec (spec mod filename)
  "Output the %n or %Qn directive; return NIL."
  (%emit-string spec (if (eql mod #\Q)
                         (format-quoted-name filename)
                         filename))
  nil)

(defun %print-attribute-spec (spec ch info)
  "Output a directive about the file itself; \"?\" if CH is unknown."
  (declare (type statx-info info))
  ;; Unsigned long values are boxed to be handed on.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (case ch
    (#\i (%emit-uint spec (statx-info-ino info)))
    (#\a (%emit-oct spec (logand (statx-info-mode info) #o7777)))
    (#\A (%emit-string spec (human-access (statx-info-mode info))))
    (#\f (%emit-hex spec (statx-info-mode info)))
    (#\F (%emit-string spec (file-type-string (statx-info-mode info)
                                              (statx-info-size info))))
    (#\h (%emit-uint spec (statx-info-nlink info)))
    (#\s (%emit-uint spec (statx-info-size info)))
    (#\B (%emit-uint spec 512))
    (#\b (%emit-uint spec (statx-info-blocks info)))
    (#\o (%emit-uint spec (statx-info-blksize info)))
    (t (%emit-unknown-directive))))

(defun %print-stat-spec (spec mod ch filename info follow-links-p)
  "Output the directive CH about a file; return true on failure."
  (declare (type statx-info info)
           (type character ch))
  (case ch
    (#\n (%print-name-spec spec mod filename))
    (#\N (%print-quoted-link spec filename info))
    (#\m (%out-mount-point filename info follow-links-p spec))
    (#\C (%print-context-spec spec filename follow-links-p))
    ((#\d #\D #\r #\R #\t #\T)
     (%print-device-spec spec mod ch info)
     nil)
    ((#\u #\U #\g #\G) (%print-owner-spec spec ch info) nil)
    ((#\w #\W #\x #\X #\y #\Y #\z #\Z)
     (%print-time-spec spec ch info)
     nil)
    (t (%print-attribute-spec spec ch info) nil)))

(defun %print-statfs-spec (spec mod ch filename info)
  "Output the directive CH about a file system; return true on failure."
  (declare (type statfs-info info))
  ;; Unsigned long values are boxed to be handed on.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (case ch
    (#\n (%print-name-spec spec mod filename))
    (#\i (%emit-hex spec (statfs-info-f-fsid info)) nil)
    (#\l (%emit-uint spec (statfs-info-f-namelen info)) nil)
    (#\t (%emit-hex spec (statfs-info-f-type info)) nil)
    (#\T (%emit-string spec (human-fstype (statfs-info-f-type info))) nil)
    (#\b (%emit-int spec (statfs-info-f-blocks info)) nil)
    (#\f (%emit-int spec (statfs-info-f-bfree info)) nil)
    (#\a (%emit-int spec (statfs-info-f-bavail info)) nil)
    (#\s (%emit-uint spec (statfs-info-f-bsize info)) nil)
    (#\S
     (let ((fr (statfs-info-f-frsize info)))
       (%emit-uint spec (if (zerop fr) (statfs-info-f-bsize info) fr)))
     nil)
    (#\c (%emit-uint spec (statfs-info-f-files info)) nil)
    (#\d (%emit-int spec (statfs-info-f-ffree info)) nil)
    (t (%emit-unknown-directive))))

(defun %invalid-directive (prefix fch)
  "Diagnose the directive made of PREFIX and FCH."
  (declare (type cstring prefix)
           (type (or null character) fch))
  (out-flush)
  (let ((bad (if (null fch)
                 prefix
                 (concatenate 'string prefix "%"))))
    (diag "~a: invalid directive" (quote-arg bad))
    (maybe-exit +exit-failure+)))

(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (defstruct (cached-directive (:copier nil))
    "Parsed directive cached at one position of a format string."
    (end 0 :type fixnum)
    (fch nil :type (or null character))
    (mod nil :type (or null character))
    (fs-p nil :type boolean)
    (spec nil)))

(defun %parse-directive-spec (format start end fch fs-p)
  "Parse the printf spec or epoch layout for FCH in FORMAT[START..END)."
  (declare (type cstring format)
           (type fixnum start end)
           (type (or null character) fch))
  (when (or (null fch) (char= fch #\%))
    (return-from %parse-directive-spec nil))
  (if fs-p
      (case fch
        ((#\n #\T) (%parse-spec format "-" :start start :end end))
        ((#\i #\t) (%parse-spec format "-#0" :start start :end end))
        ((#\l #\s #\S #\c) (%parse-spec format "'-0" :start start :end end))
        ((#\b #\f #\a #\d) (%parse-spec format "'-+ 0" :start start :end end)))
      (case fch
        ((#\n #\N #\m #\C #\A #\F #\U #\G #\w #\x #\y #\z)
         (%parse-spec format "-" :start start :end end))
        ((#\d #\r #\u #\g #\i #\h #\s #\B #\b #\o)
         (%parse-spec format "'-0" :start start :end end))
        ((#\a #\D #\R #\t #\T #\f)
         (%parse-spec format "-#0" :start start :end end))
        ((#\W #\X #\Y #\Z)
         (%parse-epoch-layout format start end)))))

(defun %resolve-directive (format i fs-p cache)
  "Return END, FCH, MOD, parsed SPEC, and INVALID-P for FORMAT at I."
  (declare (type cstring format)
           (type fixnum i)
           (type (or null simple-vector) cache))
  (let ((entry (and cache (svref cache i))))
    (when (and entry (eq (cached-directive-fs-p entry) fs-p))
      (return-from %resolve-directive
        (values (cached-directive-end entry)
                (cached-directive-fch entry)
                (cached-directive-mod entry)
                (cached-directive-spec entry)
                nil)))
    (let* ((len (length format))
           (raw-end (%format-code-offset format i))
           (fch (when (< raw-end len) (char format raw-end)))
           (end (if (null fch) (1- raw-end) raw-end)))
      (when (and (or (null fch) (char= fch #\%))
                 (> (- raw-end i) 1))
        (%invalid-directive (subseq format i raw-end) fch)
        (return-from %resolve-directive (values end nil nil nil t)))
      (let ((mod nil)
            (spec nil))
        (unless (or (null fch) (char= fch #\%))
          (let ((next (when (< (1+ raw-end) len)
                        (char format (1+ raw-end)))))
            (when (%modifierp fch next fs-p)
              (setf mod fch
                    fch next
                    end (1+ raw-end))))
          (setf spec (%parse-directive-spec format i raw-end fch fs-p)))
        (when cache
          (setf (svref cache i)
                (make-cached-directive :end end :fch fch :mod mod
                                       :fs-p fs-p :spec spec)))
        (values end fch mod spec nil)))))

(defun %print-directive (format i fs-p cache filename data follow-links-p)
  "Output the directive that starts at index I of FORMAT.

Returns the index of its last character and whether it failed."
  (declare (type cstring format)
           (type fixnum i)
           (type (or null simple-vector) cache))
  (multiple-value-bind (end fch mod spec invalid-p)
      (%resolve-directive format i fs-p cache)
    (cond
      (invalid-p (values end t))
      ((or (null fch) (char= fch #\%))
       (out-push-byte (char-code #\%))
       (values end nil))
      (t
       (values
        end
        (if fs-p
            (%print-statfs-spec spec mod fch filename data)
            (%print-stat-spec spec mod fch filename data
                              follow-links-p)))))))

(declaim (inline %digit-value-at))
(defun %digit-value-at (format i radix)
  "Return the value of the digit of RADIX at I of FORMAT, or NIL."
  (declare (type cstring format)
           (type fixnum i)
           (type (member 8 16) radix)
           (inline octal-digit-char-p hex-digit-char-p))
  (and (< i (length format))
       (if (= radix 8)
           (octal-digit-char-p (char format i))
           (hex-digit-char-p (char format i)))))

(defun %print-numeric-escape (format start radix max-digits)
  "Output the byte written in RADIX at START of FORMAT.

At most MAX-DIGITS digits are read.  Returns the index of the last one."
  (declare (type cstring format)
           (type fixnum start)
           (type (member 8 16) radix)
           (type (integer 1 3) max-digits))
  (loop with value of-type (integer 0 4095) = 0
        with i of-type fixnum = start
        repeat max-digits
        for digit = (%digit-value-at format i radix)
        while digit
        do (setf value (+ (* value radix) (the (integer 0 15) digit)))
           (incf i)
        finally (out-push-byte (logand value #xff))
                (return (1- i))))

(defun %print-char-escape (char)
  "Output the byte the escape \\CHAR stands for."
  (declare (type character char))
  (out-push-byte
   (or (c-escape-byte char)
       (progn
         (out-flush)
         (diag "warning: unrecognized escape '\\~c'" char)
         (char-code char)))))

(defun %print-escape (format i)
  "Output the escape whose backslash is at I of FORMAT.

Returns the index of its last character."
  (declare (type cstring format)
           (type fixnum i))
  (let ((next (1+ i))
        (len (length format)))
    (cond
      ((>= next len)
       (out-flush)
       (diag "warning: backslash at end of format")
       (out-push-byte (char-code #\\))
       i)
      ((%digit-value-at format next 8)
       (%print-numeric-escape format next 8 3))
      ((and (char= (char format next) #\x)
            (%digit-value-at format (1+ next) 16))
       (%print-numeric-escape format (1+ next) 16 2))
      (t
       (%print-char-escape (char format next))
       next))))

(declaim (inline %ensure-format-entry))
(defun %ensure-format-entry (format)
  "Look up or create the (CSTRING . DIRECTIVE-CACHE) pair for FORMAT."
  (declare (type string format))
  ;; Hash-table lookup and vector allocation on generic format strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (or (gethash format *directives*)
      (let ((cfmt (cstr format)))
        (setf (gethash format *directives*)
              (cons cfmt (make-array (length cfmt) :initial-element nil))))))

(defun %format-entry (format)
  "Return (values cstring-format cache-vector) for FORMAT."
  (declare (type string format))
  ;; cstr on generic format strings.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (if (null *directives*)
      (values (cstr format) nil)
      (let ((entry (%ensure-format-entry format)))
        (values (car entry) (cdr entry)))))

(defun print-formatted (format fs-p interpret-escapes-p
                        trailing-delim filename data follow-links-p)
  "Interpret FORMAT directives and escapes for FILENAME/DATA.
Exits 1 on invalid directive (flushing output emitted before the directive)."
  (multiple-value-bind (cformat cache) (%format-entry format)
    (declare (type cstring cformat)
             (type (or null simple-vector) cache))
    (loop with fail = nil
          with i of-type fixnum = 0
          while (< i (length cformat))
          do (let ((c (char cformat i)))
               (cond
                 ((char= c #\%)
                  (multiple-value-bind (last failed)
                      (%print-directive cformat i fs-p cache filename data
                                        follow-links-p)
                    (setf i last
                          fail (or fail failed))))
                 ((and (char= c #\\) interpret-escapes-p)
                  (setf i (%print-escape cformat i)))
                 (t (out-push-byte (char-code c))))
               (incf i))
          finally (out-push-string trailing-delim)
                  (out-flush)
                  (return fail))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %build-default-file-format (device-p selinux-p)
    (with-output-to-string (out)
      (format out "  File: %N~%")
      (format out "  Size: %-10s~cBlocks: %-10b IO Block: %-6o %F~%" #\Tab)
      (if device-p
          (format out "Device: %Hd,%Ld~cInode: %-10i  Links: %-5h ~
                       Device type: %Hr,%Lr~%"
                  #\Tab)
          (format out "Device: %Hd,%Ld~cInode: %-10i  Links: %h~%" #\Tab))
      (format out "Access: (%04a/%10.10A)  Uid: (%5u/%8U)   Gid: (%5g/%8G)~%")
      (when selinux-p
        (format out "Context: %C~%"))
      (format out "Access: %x~%Modify: %y~%Change: %z~% Birth: %w~%"))))

(defparameter +default-fs-terse-format+
  #.(format nil "%Qn %i %l %t %s %S %b %f %a %c %d~%"))

(defparameter +default-fs-format+
  #.(with-output-to-string (out)
      (format out "  File: %Qn~%")
      (format out "    ID: %-8i Namelen: %-7l Type: %T~%")
      (format out "Block size: %-10s Fundamental block size: %S~%")
      (format out "Blocks: Total: %-10b Free: %-10f Available: %a~%")
      (format out "Inodes: Total: %-10c Free: %d~%")))

(defparameter +default-terse-format+
  #.(format nil "%Qn %s %b %f %u %g %D %i %h %t %T %X %Y %Z %W %o~%"))

(defparameter +default-terse-selinux-format+
  #.(format nil "%Qn %s %b %f %u %g %D %i %h %t %T %X %Y %Z %W %o %C~%"))

(defparameter +default-file-format+
  #.(%build-default-file-format nil nil))

(defparameter +default-file-device-format+
  #.(%build-default-file-format t nil))

(defparameter +default-file-selinux-format+
  #.(%build-default-file-format nil t))

(defparameter +default-file-device-selinux-format+
  #.(%build-default-file-format t t))

(declaim (inline default-format))
(defun default-format (fs-p terse-p device-p
                       &optional (selinux-p nil selinux-supplied-p))
  (cond (fs-p (if terse-p +default-fs-terse-format+ +default-fs-format+))
        (terse-p (if (if selinux-supplied-p selinux-p (selinux-enabled-p))
                     +default-terse-selinux-format+
                     +default-terse-format+))
        (t (let ((se (if selinux-supplied-p selinux-p (selinux-enabled-p))))
             (if device-p
                 (if se
                     +default-file-device-selinux-format+
                     +default-file-device-format+)
                 (if se
                     +default-file-selinux-format+
                     +default-file-format+))))))

;;; api.cl ends here

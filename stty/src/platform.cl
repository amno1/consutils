;;; platform.cl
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

;;; Platform termios bit masks, c_cc indices, and default control characters.
;;; Portable POSIX masks are derived from sb-posix; Linux/glibc x86_64 values
;;; fill in the extensions not exported by sb-posix.

;;; Code:

(in-package :stty.api)

(declaim (optimize (speed 3) (safety 1)))

;;; Control modes (c_cflag)

(defconstant +parenb+   sb-posix:parenb)
(defconstant +parodd+   sb-posix:parodd)
#+linux
(defconstant +cmspar+   #x40000000)
(defconstant +csize+    sb-posix:csize)
(defconstant +cs5+      sb-posix:cs5)
(defconstant +cs6+      sb-posix:cs6)
(defconstant +cs7+      sb-posix:cs7)
(defconstant +cs8+      sb-posix:cs8)
(defconstant +hupcl+    sb-posix:hupcl)
(defconstant +cstopb+   sb-posix:cstopb)
(defconstant +cread+    sb-posix:cread)
(defconstant +clocal+   sb-posix:clocal)
#+linux
(defconstant +crtscts+  #x80000000)
#-linux
(defconstant +cmspar+   0)
#-linux
(defconstant +crtscts+  0)

;;; Input modes (c_iflag)

(defconstant +ignbrk+   sb-posix:ignbrk)
(defconstant +brkint+   sb-posix:brkint)
(defconstant +ignpar+   sb-posix:ignpar)
(defconstant +parmrk+   sb-posix:parmrk)
(defconstant +inpck+    sb-posix:inpck)
(defconstant +istrip+   sb-posix:istrip)
(defconstant +inlcr+    sb-posix:inlcr)
(defconstant +igncr+    sb-posix:igncr)
(defconstant +icrnl+    sb-posix:icrnl)
#+linux (defconstant +iuclc+    #x200)
#-linux (defconstant +iuclc+    0)
(defconstant +ixon+     sb-posix:ixon)
#+linux (defconstant +ixany+    #x800)
#-linux (defconstant +ixany+    #x800)
(defconstant +ixoff+    sb-posix:ixoff)
#+linux (defconstant +imaxbel+  #x2000)
#-linux (defconstant +imaxbel+  #x2000)
#+linux (defconstant +iutf8+    #x4000)
#-linux (defconstant +iutf8+    0)

;;; Output modes (c_oflag)

(defconstant +opost+    sb-posix:opost)
#+linux (defconstant +olcuc+    #x2)
#-linux (defconstant +olcuc+    0)
#+linux (defconstant +onlcr+    #x4)
#-linux (defconstant +onlcr+    #x2)
(defconstant +ocrnl+    sb-posix:ocrnl)
(defconstant +onocr+    sb-posix:onocr)
(defconstant +onlret+   sb-posix:onlret)
(defconstant +ofill+    sb-posix:ofill)
(defconstant +ofdel+    sb-posix:ofdel)
#+linux (defconstant +nldly+    #x100)
#+linux (defconstant +nl0+      #x0)
#+linux (defconstant +nl1+      #x100)
#+linux (defconstant +crdly+    #x600)
#+linux (defconstant +cr0+      #x0)
#+linux (defconstant +cr1+      #x200)
#+linux (defconstant +cr2+      #x400)
#+linux (defconstant +cr3+      #x600)
#+linux (defconstant +tabdly+   #x1800)
#+linux (defconstant +tab0+     #x0)
#+linux (defconstant +tab1+     #x800)
#+linux (defconstant +tab2+     #x1000)
#+linux (defconstant +tab3+     #x1800)
#+linux (defconstant +bsdly+    #x2000)
#+linux (defconstant +bs0+      #x0)
#+linux (defconstant +bs1+      #x2000)
#+linux (defconstant +vtdly+    #x4000)
#+linux (defconstant +vt0+      #x0)
#+linux (defconstant +vt1+      #x4000)
#+linux (defconstant +ffdly+    #x8000)
#+linux (defconstant +ff0+      #x0)
#+linux (defconstant +ff1+      #x8000)

;;; Local modes (c_lflag) & baud field masks

(defconstant +isig+     sb-posix:isig)
(defconstant +icanon+   sb-posix:icanon)
#+linux (defconstant +xcase+    #x4)
#-linux (defconstant +xcase+    0)
(defconstant +echo+     sb-posix:echo)
(defconstant +echoe+    sb-posix:echoe)
(defconstant +echok+    sb-posix:echok)
(defconstant +echonl+   sb-posix:echonl)
(defconstant +noflsh+   sb-posix:noflsh)
(defconstant +tostop+   sb-posix:tostop)
#+linux (defconstant +echoctl+  #x200)
#+linux (defconstant +echoprt+  #x400)
#+linux (defconstant +echoke+   #x800)
#+linux (defconstant +flusho+   #x1000)
#-linux (defconstant +echoctl+  #x40)
#-linux (defconstant +echoprt+  #x20)
#-linux (defconstant +echoke+   #x1)
#-linux (defconstant +flusho+   #x800000)
(defconstant +iexten+   sb-posix:iexten)
#+linux (defconstant +extproc+  #x10000)
#-linux (defconstant +extproc+  #x800)

#+linux (defconstant +cbaud+    #x100f)
#+linux (defconstant +cibaud+   #x100f0000)
#-linux (defconstant +cbaud+    0)
#-linux (defconstant +cibaud+   0)

;;; Control character indices (c_cc) and sane defaults

(defconstant +posix-vdisable+
  #+linux sb-posix:vdisable
  #-linux sb-posix:vdisable)

(defconstant +vintr+    sb-posix:vintr)
(defconstant +vquit+    sb-posix:vquit)
(defconstant +verase+   sb-posix:verase)
(defconstant +vkill+    sb-posix:vkill)
(defconstant +veof+     sb-posix:veof)
(defconstant +vtime+    sb-posix:vtime)
(defconstant +vmin+     sb-posix:vmin)
#+linux (defconstant +vswtc+    7)
(defconstant +vstart+   sb-posix:vstart)
(defconstant +vstop+    sb-posix:vstop)
(defconstant +vsusp+    sb-posix:vsusp)
(defconstant +veol+     sb-posix:veol)
#+linux (defconstant +vreprint+ 12)
#+linux (defconstant +vdiscard+ 13)
#+linux (defconstant +vwerase+  14)
#+linux (defconstant +vlnext+   15)
#+linux (defconstant +veol2+    16)

(defconstant +cintr+    3)
(defconstant +cquit+    28)
(defconstant +cerase+   127)
(defconstant +ckill+    21)
(defconstant +ceof+     4)
(defconstant +ceol+     0)
(defconstant +ceol2+    0)
(defconstant +cswtch+   0)
(defconstant +cstart+   17)
(defconstant +cstop+    19)
(defconstant +csusp+    26)
(defconstant +crprnt+   18)
(defconstant +cwerase+  23)
(defconstant +clnext+   22)
(defconstant +cflusho+  15)

;;; platform.cl ends here

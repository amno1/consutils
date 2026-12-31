;;; packages.cl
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

(in-package #:cl-user)

(defpackage #:shellutils
  (:use #:cl)
  (:shadowing-import-from #:sleep
   #:sleep)
  (:import-from #:head
   #:head
   #:head-string)
  (:import-from #:tac
   #:tac
   #:tac-string)
  (:import-from #:tail
   #:tail
   #:tail-string)
  (:import-from #:arch
   #:arch
   #:arch-string)
  (:import-from #:basename
   #:basename
   #:basename-string)
  (:import-from #:cat
   #:cat
   #:cat-string)
  (:import-from #:chroot
   #:chroot)
  (:import-from #:cut
   #:cut
   #:cut-string)
  (:import-from #:date
   #:date
   #:date-string)
  (:import-from #:dirname
   #:dirname
   #:dirname-string)
  (:import-from #:du
   #:du
   #:du-string)
  (:import-from #:echo
   #:echo
   #:echo-string)
  (:import-from #:env
   #:env
   #:env-string)
  (:import-from #:expr
   #:expr
   #:expr-string)
  (:import-from #:factor
   #:factor
   #:factor-string)
  (:import-from #:false
   #:false)
  (:import-from #:groups
   #:groups
   #:groups-string)
  (:import-from #:hostid
   #:hostid
   #:hostid-string)
  (:import-from #:id
   #:id
   #:id-string)
  (:import-from #:lbracket
   #:test
   #:[)
  (:import-from #:link
   #:link)
  (:import-from #:logname
   #:logname
   #:logname-string)
  (:import-from #:nice
   #:nice
   #:nice-string)
  (:import-from #:nl
   #:nl
   #:nl-string)
  (:import-from #:nohup
   #:nohup)
  (:import-from #:nproc
   #:nproc
   #:nproc-string)
  (:import-from #:pathchk
   #:pathchk)
  (:import-from #:pinky
   #:pinky
   #:pinky-string)
  (:import-from #:printenv
   #:printenv
   #:printenv-string)
  (:import-from #:printf
   #:printf
   #:printf-string)
  (:import-from #:pwd
   #:pwd
   #:pwd-string)
  (:import-from #:readlink
   #:readlink
   #:readlink-string)
  (:import-from #:runcon
   #:runcon
   #:runcon-string)
  (:import-from #:seq
   #:seq
   #:seq-string)
  (:import-from #:stat
   #:stat
   #:stat-string)
  (:import-from #:stdbuf
   #:stdbuf)
  (:import-from #:stty
   #:stty
   #:stty-string)
  (:import-from #:tee
   #:tee
   #:tee-string)
  (:import-from #:timeout
   #:timeout)
  (:import-from #:tty
   #:tty
   #:tty-string)
  (:import-from #:uname
   #:uname
   #:uname-string)
  (:import-from #:unlink
   #:unlink)
  (:import-from #:uptime
   #:uptime
   #:uptime-string)
  (:import-from #:users
   #:users
   #:users-string)
  (:import-from #:who
   #:who
   #:who-string)
  (:import-from #:whoami
   #:whoami
   #:whoami-string)
  (:import-from #:yes
   #:yes
   #:yes-string)
  (:import-from #:wc
   #:wc
   #:wc-string)
  (:import-from #:true
   #:true)
  (:import-from #:basenc
   #:basenc
   #:basenc-string
   #:basenc-string)
  (:import-from #:base64
   #:base64
   #:base64-string
   #:base64-string)
  (:import-from #:base32
   #:base32
   #:base32-string
   #:base32-string)
  (:export
   #:arch
   #:arch-string
   #:base32
   #:base32-string
   #:base64
   #:base64-string
   #:basename
   #:basename-string
   #:basenc
   #:basenc-string
   #:cat
   #:cat-string
   #:chroot
   #:cut
   #:cut-string
   #:date
   #:date-string
   #:dirname
   #:dirname-string
   #:du
   #:du-string
   #:echo
   #:echo-string
   #:env
   #:env-string
   #:expr
   #:expr-string
   #:factor
   #:factor-string
   #:false
   #:groups
   #:groups-string
   #:head
   #:head-string
   #:hostid
   #:hostid-string
   #:id
   #:id-string
   #:link
   #:logname
   #:logname-string
   #:nice
   #:nice-string
   #:nl
   #:nl-string
   #:nohup
   #:nproc
   #:nproc-string
   #:pathchk
   #:pinky
   #:pinky-string
   #:printenv
   #:printenv-string
   #:printf
   #:printf-string
   #:pwd
   #:pwd-string
   #:readlink
   #:readlink-string
   #:runcon
   #:runcon-string
   #:seq
   #:seq-string
   #:sleep
   #:stat
   #:stat-string
   #:stdbuf
   #:stty
   #:stty-string
   #:tac
   #:tac-string
   #:tail
   #:tail-string
   #:tee
   #:tee-string
   #:test
   #:[
   #:timeout
   #:true
   #:tty
   #:tty-string
   #:uname
   #:uname-string
   #:unlink
   #:uptime
   #:uptime-string
   #:users
   #:users-string
   #:wc
   #:wc-string
   #:who
   #:who-string
   #:whoami
   #:whoami-string
   #:yes
   #:yes-string
   #:[))

;;; packages.cl ends here

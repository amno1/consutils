;;; driver.cl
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

;;; Main execution driver for stty: validates settings, opens -F device if any,
;;; reads termios, displays or modifies settings, and verifies tcsetattr.

;;; Code:

(in-package #:stty.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun %fail-device (err control device-name)
  "Diagnose errno ERR about DEVICE-NAME using format CONTROL, then exit."
  (diag-errno err control (quotef device-name))
  (maybe-exit +exit-failure+))

(defun %reopen-stdin (device-name)
  (let ((fd (the fixnum
                 (handler-case
                     (sb-posix:open device-name
                                    (logior sb-posix:o-rdonly
                                            sb-posix:o-nonblock))
                   (sb-posix:syscall-error (e)
                     (%fail-device (sb-posix:syscall-errno e)
                                   "~a" device-name))))))
    (when (/= fd 0)
      (clear-errno)
      (let ((d (%dup2 fd 0))
            (err (errno)))
        (%close fd)
        (when (< d 0)
          (%fail-device err "~a" device-name)))))
  (handler-case
      (let ((flags (sb-posix:fcntl 0 sb-posix:f-getfl)))
        (sb-posix:fcntl 0 sb-posix:f-setfl
                        (logandc2 flags sb-posix:o-nonblock)))
    (sb-posix:syscall-error (e)
      (%fail-device (sb-posix:syscall-errno e)
                    "~a: couldn't reset non-blocking mode" device-name))))

(declaim (inline %read-mode))
(defun %read-mode (mode device-name)
  "Read the settings of fd 0 into MODE; return true on success."
  (declare (type termios-buf mode))
  (let ((err (read-termios 0 mode)))
    (when err
      (diag-errno err "~a" (quotef device-name)))
    (not err)))

(defun %diag-mode-difference (old new)
  "Print byte by byte how the termios structures OLD and NEW differ."
  (declare (type termios-buf old new))
  (diag "indx: mode: actual mode")
  (let ((old-octets (termios-to-octets old))
        (new-octets (termios-to-octets new)))
    (declare (type (simple-array (unsigned-byte 8) (*)) old-octets)
             (type (simple-array (unsigned-byte 8) (*)) new-octets))
    (loop for i from 0 below (length old-octets)
          for oldc = (aref old-octets i)
          for newc = (aref new-octets i)
          do (diag "0x~(~2,'0x~), 0x~(~2,'0x~): 0x~(~2,'0x~)~a"
                   i oldc newc (if (= newc oldc) "" " *")))))

(defun %write-and-verify (config mode device-name)
  "Apply MODE to fd 0 and check that it took; return the exit status."
  (declare (type termios-buf mode))
  (let ((err (write-termios 0 *tcsetattr-options* mode))
        (new-mode (make-termios-buf)))
    (cond
      (err (diag-errno err "~a" (quotef device-name))
           +exit-failure+)
      ((not (%read-mode new-mode device-name)) +exit-failure+)
      ((eq-mode mode new-mode) 0)
      (t (when (stty-config-dev-debug-p config)
           (%diag-mode-difference mode new-mode))
         (diag "~a: unable to perform all requested operations"
               (quotef device-name))
         +exit-failure+))))

(declaim (inline %display-only-p))
(defun %display-only-p (config)
  "Return true if CONFIG only asks for the settings to be shown."
  (or (stty-config-verbose-p config)
      (stty-config-recoverable-p config)
      (stty-config-noargs-p config)))

(defun %show-or-change (config device-name)
  "Do what CONFIG asks with the settings of fd 0; return the exit status."
  (let ((mode (make-termios-buf))
        (settings (stty-config-settings config)))
    (cond
      ((not (%read-mode mode device-name)) +exit-failure+)
      ((%display-only-p config)
       (display-settings (stty-config-output-type config) mode device-name)
       (out-flush)
       0)
      (t
       (let ((need-set (apply-settings nil device-name settings mode)))
         (out-flush)
         (if need-set
             (%write-and-verify config mode device-name)
             0))))))

(defun run (config)
  "Validate, open device, and display or apply terminal settings."
  (let ((device-name (or (stty-config-file-name config) "standard input")))
    (setf *tcsetattr-options* +tcsadrain+)
    ;; Check the settings before the device is opened or read.
    (unless (%display-only-p config)
      (apply-settings t device-name (stty-config-settings config)
                      (make-termios-buf)))
    ;; Open -F device on stdin if given
    (when (stty-config-file-name config)
      (%reopen-stdin device-name))
    (%show-or-change config device-name)))

;;; driver.cl ends here

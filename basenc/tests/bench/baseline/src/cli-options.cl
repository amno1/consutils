;;; cli-options.cl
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

;;; CLI parser. MODE is :base64, :base32, or :basenc (from the entry
;;; point). basenc requires one of the --base* options; base64/base32
;;; fix the encoding type.

;;; Code:

(in-package :basenc)

(defstruct (basenc-config (:copier nil))
  (mode :basenc :type (member :base64 :base32 :basenc))
  (decode nil :type boolean)
  (ignore-garbage nil :type boolean)
  (wrap-column 76 :type integer)
  (encoding-type nil :type (or null keyword))
  (infile "-" :type string))

(defun mode-default-encoding (mode)
  (ecase mode
    (:base64 :base64)
    (:base32 :base32)
    (:basenc nil)))

;;; ---------------------------------------------------------------------------
;;; Help / version

(defun print-help (&optional (stream *standard-output*) (mode :basenc))
  (format stream "Usage: ~a [OPTION]... [FILE]~%" *program-name*)
  (format stream "~a~%"
          (ecase mode
            (:base64 "Base64 encode or decode FILE, or standard input, to standard output.")
            (:base32 "Base32 encode or decode FILE, or standard input, to standard output.")
            (:basenc "basenc encode or decode FILE, or standard input, to standard output.")))
  (format stream "~%With no FILE, or when FILE is -, read standard input.~%~%")
  (format stream "Mandatory arguments to long options are mandatory for short options too.~%")
  (when (eq mode :basenc)
    (format stream "      --base64          same as base64(1) program (RFC4648 section 4)~%")
    (format stream "      --base64url       file- and url-safe base64 (RFC4648 section 5)~%")
    (format stream "      --base58          visually unambiguous base58 encoding~%")
    (format stream "      --base32          same as base32(1) program (RFC4648 section 6)~%")
    (format stream "      --base32hex       extended hex alphabet base32 (RFC4648 section 7)~%")
    (format stream "      --base16          hex encoding (RFC4648 section 8)~%")
    (format stream "      --base2msbf       bit string with most significant bit (msb) first~%")
    (format stream "      --base2lsbf       bit string with least significant bit (lsb) first~%"))
  (format stream "  -d, --decode          decode data~%")
  (format stream "  -i, --ignore-garbage  when decoding, ignore non-alphabet characters~%")
  (format stream "  -w, --wrap=COLS       wrap encoded lines after COLS character (default 76).~%")
  (format stream "                        Use 0 to disable line wrapping~%")
  (when (eq mode :basenc)
    (format stream "      --z85             ascii85-like encoding (ZeroMQ spec:32/Z85);~%")
    (format stream "                        when encoding, input length must be a multiple of 4;~%")
    (format stream "                        when decoding, input length must be a multiple of 5~%"))
  (format stream "      --help            display this help and exit~%")
  (format stream "      --version         output version information and exit~%"))

(defun print-version (&optional (stream *standard-output*))
  (format stream "~a (CL) 0.1.0~%" *program-name*))

(defun usage-failure (fmt &rest args)
  (format *error-output* "~a: " *program-name*)
  (apply #'format *error-output* fmt args)
  (terpri *error-output*)
  (format *error-output* "Try '~a --help' for more information.~%" *program-name*)
  (finish-output *error-output*)
  (sb-ext:exit :code 1 :abort t))

;;; ---------------------------------------------------------------------------
;;; Parser

(defun parse-wrap-column (arg)
  (handler-case
      (let ((n (parse-integer arg :junk-allowed nil)))
        (when (minusp n)
          (usage-failure "invalid wrap size: '~a'" arg))
        n)
    (error ()
      (usage-failure "invalid wrap size: '~a'" arg))))

(defparameter +long-option-encodings+
  '(("base64"    . :base64)
    ("base64url" . :base64url)
    ("base32"    . :base32)
    ("base32hex" . :base32hex)
    ("base16"    . :base16)
    ("base2msbf" . :base2msbf)
    ("base2lsbf" . :base2lsbf)
    ("z85"       . :z85)
    ("base58"    . :base58)))

(defun parse-cli-args (args mode)
  "Parse ARGS (list after argv[0]) for MODE. Returns BASENC-CONFIG."
  (let ((config (make-basenc-config :mode mode
                                     :encoding-type (mode-default-encoding mode)))
        (operands nil)
        (end-of-options nil)
        (args (copy-list args)))
    (loop while args
          do (let ((arg (pop args)))
               (cond
                 (end-of-options
                  (push arg operands))
                 ((string= arg "--")
                  (setf end-of-options t))
                 ;; Long options
                 ((and (>= (length arg) 3)
                       (char= (char arg 0) #\-)
                       (char= (char arg 1) #\-))
                  (let* ((eq-pos (position #\= arg :start 2))
                         (opt (if eq-pos (subseq arg 2 eq-pos) (subseq arg 2)))
                         (val (if eq-pos (subseq arg (1+ eq-pos)) nil)))
                    (cond
                      ((string= opt "help")
                       (print-help *standard-output* mode)
                       (sb-ext:exit :code 0 :abort t))
                      ((string= opt "version")
                       (print-version)
                       (sb-ext:exit :code 0 :abort t))
                      ((string= opt "decode")
                       (when val (usage-failure "option '--decode' doesn't allow an argument"))
                       (setf (basenc-config-decode config) t))
                      ((string= opt "ignore-garbage")
                       (when val (usage-failure "option '--ignore-garbage' doesn't allow an argument"))
                       (setf (basenc-config-ignore-garbage config) t))
                      ((string= opt "wrap")
                       (let ((w (or val (pop args))))
                         (unless w (usage-failure "option '--wrap' requires an argument"))
                         (setf (basenc-config-wrap-column config)
                               (parse-wrap-column w))))
                      ((assoc opt +long-option-encodings+ :test #'string=)
                       (unless (eq mode :basenc)
                         (usage-failure "unrecognized option '--~a'" opt))
                       (when val (usage-failure "option '--~a' doesn't allow an argument" opt))
                       (setf (basenc-config-encoding-type config)
                             (cdr (assoc opt +long-option-encodings+ :test #'string=))))
                      (t
                       (usage-failure "unrecognized option '--~a'" opt)))))
                 ;; Short options
                 ((and (> (length arg) 1) (char= (char arg 0) #\-))
                  (let ((i 1) (n (length arg)))
                    (loop while (< i n)
                          do (let ((c (char arg i)))
                               (case c
                                 (#\d (setf (basenc-config-decode config) t)
                                      (incf i))
                                 (#\i (setf (basenc-config-ignore-garbage config) t)
                                      (incf i))
                                 (#\w
                                  (let ((val (if (< (1+ i) n)
                                                 (prog1 (subseq arg (1+ i))
                                                   (setf i n))
                                                 (progn
                                                   (incf i)
                                                   (pop args)))))
                                    (unless val
                                      (usage-failure "option requires an argument -- 'w'"))
                                    (setf (basenc-config-wrap-column config)
                                          (parse-wrap-column val))))
                                 (otherwise
                                  (usage-failure "invalid option -- '~c'" c)))))))
                 ;; Operand
                 (t (push arg operands)))))
    (setf operands (nreverse operands))
    (when (> (length operands) 1)
      (usage-failure "extra operand '~a'" (second operands)))
    (when operands
      (setf (basenc-config-infile config) (first operands)))
    ;; basenc requires an encoding type
    (when (and (eq mode :basenc)
               (null (basenc-config-encoding-type config)))
      (format *error-output* "~a: missing encoding type~%" *program-name*)
      (usage-failure "missing encoding type"))
    config))

;;; cli-options.cl ends here

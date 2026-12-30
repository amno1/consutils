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

(in-package #:basenc.driver)

(declaim (optimize (speed 3) (safety 1)))

(defun print-help (&optional (stream *standard-output*) (mode :basenc))
  "The text of GNU `--help'."
  (let ((name
         (ecase mode (:base64 "base64") (:base32 "base32")
           (:basenc "basenc"))))
    (format stream "Usage: ~a [OPTION]... [FILE]~%" *invocation-name*)
    (ecase mode
      (:base64
       (format stream "Base64 encode or decode FILE, or standard ~
                       input, to standard output.~%"))
      (:base32
       (format stream "Base32 encode or decode FILE, or standard ~
                       input, to standard output.~%"))
      (:basenc
       (format stream "basenc encode or decode FILE, or standard ~
                       input, to standard output.~%")))
    (format stream
            "~%With no FILE, or when FILE is -, read standard input.~%~%")
    (format stream
            "Mandatory arguments to long options are mandatory for short ~
             options too.~%")
    (when (eq mode :basenc)
      (format stream
              "      --base64~%         same as base64(1) program (RFC4648 ~
               section 4)~%")
      (format stream
              "      --base64url~%         file- and url-safe base64 (RFC4648 ~
               section 5)~%")
      (format stream
              "      --base58~%         visually unambiguous base58 encoding~%")
      (format stream
              "      --base32~%         same as base32(1) program (RFC4648 ~
               section 6)~%")
      (format stream
              "      --base32hex~%         extended hex alphabet base32 ~
               (RFC4648 section 7)~%")
      (format stream
              "      --base16~%         hex encoding (RFC4648 section 8)~%")
      (format stream
              "      --base2msbf~%         bit string with most significant ~
               bit (msb) first~%")
      (format stream
              "      --base2lsbf~%         bit string with least significant ~
               bit (lsb) first~%"))
    (format stream "  -d, --decode~%         decode data~%")
    (format stream
            "  -i, --ignore-garbage~%         when decoding, ignore ~
             non-alphabet characters~%")
    (format stream
            "  -w, --wrap=COLS~%         wrap encoded lines after COLS ~
             character (default 76).~%")
    (format stream "         Use 0 to disable line wrapping~%")
    (when (eq mode :basenc)
      (format stream
              "      --z85~%         ascii85-like encoding (ZeroMQ ~
               spec:32/Z85);~%")
      (format stream
              "         when encoding, input length must be a multiple of 4;~%")
      (format stream
              "         when decoding, input length must be a multiple of 5~%"))
    (format stream "      --help~%         display this help and exit~%")
    (format stream
            "      --version~%         output version information and exit~%")
    (terpri stream)
    (if (eq mode :basenc)
        (format stream
                "When decoding, the input may contain newlines in addition to ~
                 the bytes of~%the formal alphabet.  Use --ignore-garbage to ~
                 attempt to recover~%from any other non-alphabet bytes in the ~
                 encoded stream.~%")
        (format stream
                "The data are encoded as described for the ~a alphabet in RFC ~
                 4648.~%When decoding, the input may contain newlines in ~
                 addition to the bytes of~%the formal ~a alphabet.  Use ~
                 --ignore-garbage to attempt to recover~%from any other ~
                 non-alphabet bytes in the encoded stream.~%"
                name name))
    (format stream "~%~?" *help-header* (list name))))

(defun print-version (&optional (stream *standard-output*) (mode :basenc))
  "The text of `--version' for MODE."
  (print-version-info
   (ecase mode (:base64 "base64") (:base32 "base32") (:basenc "basenc"))
   (if (eq mode :basenc)
       "Simon Josefsson and Assaf Gordon"
       "Simon Josefsson")
   stream))


;;; Parser: what getopt_long does, including abbreviated long options

(defun %reject-wrap-size (arg)
  "Print that ARG is not a valid wrap size, and exit."
  (declare (type string arg))
  ;; The argument is quoted into a new string.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (diag "invalid wrap size: ~a" (quote-arg arg))
  (sb-ext:exit :code 1 :abort t))

(defun %digits-from-p (string start)
  "True if STRING holds only decimal digits, at least one, from START on."
  (declare (type cstring string)
           (type (and fixnum unsigned-byte) start))
  (and (< start (length string))
       (loop for i of-type fixnum from start below (length string)
             always (decimal-digit-char-p (char string i) :ascii))))

(defun parse-wrap-column (arg)
  "Return the value of the -w argument ARG as GNU computes it.  It may have
blanks, a sign and digits, and nothing else.  A negative or malformed number is
an error.  A number too large for a signed 64-bit integer means no wrapping."
  ;; The wrap size is parsed as an arbitrary-precision integer.
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (with-cstrings (arg)
    (let* ((n (length arg))
           (i (or (position-if-not (lambda (c) (whitespace-char-p c :ascii))
                                   arg)
                  n))
           (negative (and (< i n) (char= (char arg i) #\-)))
           (start (if (< i n)
                      (case (char arg i)
                        ((#\+ #\-) (1+ i))
                        (t i))
                      i)))
      (unless (%digits-from-p arg start)
        (%reject-wrap-size arg))
      ;; Strip leading zeros before bounding digit count so pathological inputs
      ;; do not allocate huge bignums.
      (let* ((nz (loop for k of-type fixnum from start below n
                       while (char= (char arg k) #\0)
                       finally (return k)))
             (digits (- n nz)))
        (declare (type (and fixnum unsigned-byte) nz digits))
        (cond
          ((zerop digits) 0)
          ((> digits 20)
           (if negative (%reject-wrap-size arg) 0))
          (t
           (let ((value (parse-integer arg :start nz)))
             (declare (type integer value))
             (when (and negative (plusp value))
               (%reject-wrap-size arg))
             ;; No line gets as long as a fixnum, but a wrap size that large
             ;; still ends the output with a newline.
             (if (typep value '(signed-byte 64))
                 (min value most-positive-fixnum)
                 0))))))))

(defparameter +long-options+
  ;; (name takes-argument key), in the order of GNU's table, which is the
  ;; order of the list of possibilities when an abbreviation is ambiguous.
  '(("decode" nil :decode)
    ("wrap" t :wrap)
    ("ignore-garbage" nil :ignore-garbage)
    ("base64" nil :base64)
    ("base64url" nil :base64url)
    ("base58" nil :base58)
    ("base32" nil :base32)
    ("base32hex" nil :base32hex)
    ("base16" nil :base16)
    ("base2msbf" nil :base2msbf)
    ("base2lsbf" nil :base2lsbf)
    ("z85" nil :z85)
    ("help" nil :help)
    ("version" nil :version)))

(declaim (type list *single-encoding-options*))
(defparameter *single-encoding-options*
  (remove-if (lambda (o) (member (third o) +all-encodings+))
             +long-options+)
  "The long options of base64 and base32, which choose no encoding.")

(defun long-options-for (mode)
  "Return the long options of the program MODE names."
  (if (eq mode :basenc)
      +long-options+
      *single-encoding-options*))

(defun parse-cli-args (args mode)
  "Parse ARGS (list after argv[0]) for MODE.  Returns BASENC-CONFIG; at --help
or --version parsing stops, and its action says which."
  (let* ((config (make-basenc-config :mode mode
                                     :encoding-type (mode-default-encoding
                                                     mode)))
         (operands
           (with-cli-args (args :long (lambda () (long-options-for mode))
                                :short "diw:"
                                :diag-long-arg-p t
                                :fail #'usage-failure
                                :key key
                                :value value)
             ((#\d :decode) (setf (basenc-config-decode config) t))
             ((#\i :ignore-garbage)
              (setf (basenc-config-ignore-garbage config) t))
             ((#\w :wrap) (setf (basenc-config-wrap-column config)
                                (parse-wrap-column value)))
             ((:help :version)
              (setf (basenc-config-action config) key)
              (return-from parse-cli-args config))
             (t (setf (basenc-config-encoding-type config) key)))))
    ;; We check that basenc has an encoding before we look at the operands.
    (when (and (eq mode :basenc) (null (basenc-config-encoding-type config)))
      (program-usage-failure "missing encoding type"))
    (when (> (length operands) 1)
      (program-usage-failure "extra operand ~a"
                             (quote-arg (second operands))))
    (when operands
      (setf (basenc-config-infile config) (first operands)))
    config))

;;; cli-options.cl ends here

# factor

## About

A clone of GNU `factor` written in Common Lisp for SBCL: factors
arbitrary-precision non-negative integers given on the command line or read
from standard input (` `, `\t`, `\n` delimited). Checked against GNU `factor`
9.12 by `tests/test-gnu.sh`.

For general information about the `factor` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Factor_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/factor.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#factor-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `factor`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Prime factors
$ factor 360
360: 2 2 2 3 3 5

# Several numbers, also from standard input
$ echo 17 100 | factor
17: 17
100: 2 2 5 5

# With exponents
$ factor -h 360
360: 2^3 3^2 5

# A big number
$ factor 18446744073709551615
18446744073709551615: 3 5 17 257 641 65537 6700417
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:factor 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Prime factors
(sh:factor 360)
;; prints: 360: 2 2 2 3 3 5
;; => (2 2 2 3 3 5)

;; With exponents
(sh:factor 360 :exponents t)
;; prints: 360: 2^3 3^2 5
;; => ((2 . 3) (3 . 2) (5 . 1))

;; Several numbers
(sh:factor '(17 100))
;; prints:
;;   17: 17
;;   100: 2 2 5 5
;; => ((17) (2 2 5 5))

;; Print them as the command does
(sh:factor '(17 100) :stream *standard-output*)
;; prints:
;;   17: 17
;;   100: 2 2 5 5
;; => ((17) (2 2 5 5))
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

`make` builds `../bin/factor`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `factor`.

```sh
make -C .. test-factor
# or directly:
sh tests/test-gnu.sh ../bin/factor
```

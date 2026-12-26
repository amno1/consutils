# seq

## About

A clone of GNU `seq` written in Common Lisp for SBCL: prints numeric sequences
from `FIRST` to `LAST` in steps of `INCREMENT`, supporting arbitrary-precision
integer ranges (`inf` and 80+ digit numbers), exact decimal/hex-float operands,
`-w`/`--equal-width`, `-s`/`--separator`, and `-f`/`--format`.

For general information about the `seq` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Seq_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/seq.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#seq-invocation).

## Differences from GNU

- Adding opposite infinities (`seq -- -inf inf 1` or `seq inf -inf 1`) stops
  after the initial value instead of printing `-nan` infinitely.
- Equal-width (`-w`) pads decimal output for hexadecimal integer operands
  (e.g. `seq -w 1 0x10` outputs `01`..`16`).
- Format output (`-f`) converts operands to IEEE 754 `double` rather than x87
  `long double`, so values $\ge 2^{1024} - 2^{970}$ format as `inf`/`-inf`.

Everything not listed here is meant to work as in GNU `seq`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Count to 3
$ seq 3
1
2
3

# From 2 to 5
$ seq 2 5
2
3
4
5

# With a step, and downwards
$ seq 0 5 20; seq 5 -2 1
0
5
10
15
20
5
3
1

# Fractions
$ seq 1 0.5 3
1.0
1.5
2.0
2.5
3.0

# A separator, and equal width
$ seq -s, 5; seq -w 8 10
1,2,3,4,5
08
09
10
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:seq 'function)` lists
them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Count to 3
(sh:seq 3)
;; prints:
;;   1
;;   2
;;   3
;; => T

;; From 2 to 5
(sh:seq '(2 5))
;; prints:
;;   2
;;   3
;;   4
;;   5
;; => T

;; With a step
(sh:seq 20 :first 0 :increment 5)
;; prints:
;;   0
;;   5
;;   10
;;   15
;;   20
;; => T

;; A separator, and equal width
(sh:seq 5 :separator ",")
;; prints: 1,2,3,4,5
;; => T
(sh:seq '(8 10) :equal-width t)
;; prints:
;;   08
;;   09
;;   10
;; => T
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/seq`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `seq`.

```sh
make -C .. test-seq
# or directly:
sh tests/test-gnu.sh ../bin/seq
```

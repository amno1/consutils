# printf

Everything not listed here is meant to work as in GNU `printf`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `printf` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Printf_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/printf.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#printf-invocation).

## Examples

```console
# Formats like C
$ printf '%5.2f|%d|%s\n' 3.14159 42 hi
 3.14|42|hi

# Hexadecimal and octal
$ printf '%x %o\n' 255 8
ff 10

# The format is reused for more arguments
$ printf '%s\n' a b c
a
b
c

# Padding
$ printf '%05d|%-5s|%5s\n' 42 ab cd
00042|ab   |   cd
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:printf 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Formats like C
(sh:printf "%5.2f|%d|%s\\n" 3.14159 42 "hi")
;; prints:  3.14|42|hi
;; => " 3.14|42|hi\n"

;; Hexadecimal and octal
(sh:printf "%x %o\\n" 255 8)
;; prints: ff 10
;; => "ff 10\n"

;; The format is reused
(sh:printf "%s\\n" "a" "b" "c")
;; prints:
;;   a
;;   b
;;   c
;; => "a\nb\nc\n"

;; Only the string, nothing is written
(sh:printf "%05d" 42 :stream nil)
;; => "00042"
```

## Differences from GNU

None known.

## About

A GNU `printf` clone for SBCL: `printf FORMAT [ARGUMENT]...`, all the C conversions
(`d i o u x X f F e E g G a A c s`), `%b`, `%q`, `%%`, the backslash escapes, `%N$` argument numbers,
`*` width and precision, and the reuse of FORMAT for leftover arguments. Output, diagnostics and exit
status are checked against GNU printf 9.12 by `tests/test-gnu.py` (2645 checks, fixed edge cases plus seeded
random directives; a fake `printf` that just echoes fails them).

## Why not libc printf, and why not el-fmt

coreutils printf builds a C format for each directive and calls libc `printf` with an `intmax_t` or a
`long double`. The long double is the issue: `sb-alien` has no such type, so a call through the foreign
interface could only pass a `double`, and `printf '%.25f' 0.1` or `%a` would not match GNU's output. So the
numbers are done here, exactly:

- **Parsing** (`numbers.cl`): `strtoimax`/`strtoumax` with base 0 and 64-bit clamping (`ERANGE`), character
  constants (`'A`), and `strtold` as exact rational arithmetic rounded to the 64-bit mantissa of the x87
  format, with its exponent range, denormals, hex floats, `inf` and `nan(...)`.
- **Formatting** (`float.cl`): `%f %e %g %a` on the exact binary value with bignums, rounded half to even as glibc
  does, including `#`, `+`, space, `0`, `-`, width and precision, `%a` in the long double style (`0x8p-3` for 1,
  leading digit 8 to f, denormals as `0x0.…p-16385`) and glibc's one quirk: with `#`, a `%g` that rounds up across the
  fixed/exponent boundary (`999999.5`) prints `1.e+06`.

[el-fmt](../../cl-emacs/el-fmt) is built on `double-float` (its own zmij with C rounding) and Emacs's conversion set (no
`%u`, `%a`, `%q`; `%b` is binary there; widths count characters), so only the idea of its parser was reused, and the
interpreter is a port of `print_formatted` instead. `lisp-case` is not needed: GNU printf's `%x`/`%X`, `%e`/`%E` and so on
are plain characters in the format string, not distinct symbols.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

`make` builds `../bin/printf`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `printf`.

```sh
make -C .. test-printf
# or directly:
sh tests/test-gnu.sh ../bin/printf
```

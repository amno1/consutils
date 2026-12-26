# expr

## About

A clone of GNU `expr` written in Common Lisp for SBCL: evaluates
arbitrary-precision arithmetic, comparisons (numeric or `strcoll`), boolean
short-circuit `&`/`|`, and POSIX BRE / multibyte string operations (`:`,
`match`, `substr`, `index`, `length`).

For general information about the `expr` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Expr). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/expr.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#expr-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `expr`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Arithmetic
$ expr 2 + 3; expr 7 \* 6; expr 17 % 5
5
42
2

# Comparison gives 1 or 0
$ expr 1 \< 2; expr 2 \< 1
1
0

# Strings
$ expr length hello; expr substr hello 2 3
5
ell

# Match a regexp from the start, and print what is in the group
$ expr abc : 'a\(.\)'
b
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:expr 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Arithmetic
(sh:expr 2 "+" 3)
;; => 5
(sh:expr 7 "*" 6)
;; => 42

;; Comparison gives 1 or 0
(sh:expr 1 "<" 2)
;; => 1

;; Strings
(sh:expr "length" "hello")
;; => 5
(sh:expr "substr" "hello" 2 3)
;; => "ell"

;; Match a regexp from the start
(sh:expr "abc" ":" "a\\(.\\)")
;; => "b"
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/expr`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `expr`.

```sh
make -C .. test-expr
# or directly:
sh tests/test-gnu.sh ../bin/expr
```

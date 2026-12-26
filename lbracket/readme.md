# `[` and `test`

## About

A clone of GNU `[` (and its `test` alias) written in Common Lisp for SBCL.

For general information about the `[` and `test` commands see the [Wikipedia
article](https://en.wikipedia.org/wiki/Test_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/test.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#test-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `[` and `test`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Test a file (run through env so that the program, not the shell builtin, runs)
$ env [ -f /etc/passwd ]; echo $?
0

# Compare numbers; the closing bracket is required for [
$ env [ 3 -lt 5 ]; echo $?
0

# The same as test
$ env test -d /tmp; echo $?
0

# Strings
$ env test abc = abc; echo $?
0
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:test 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Test a file
(sh:test "-f" "/etc/passwd")
;; => T

;; Compare numbers
(sh:test "3" "-lt" "5")
;; => T

;; Strings, and a directory
(sh:test "abc" "=" "abd")
;; => NIL
(sh:test "-d" "/tmp")
;; => T

;; Combine with -a and -o, and negate
(sh:test "!" "-e" "/no/such/file")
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

To build type `make`. It will build `../bin/lbracket`, with `../bin/[` and
`../bin/test` as links to it.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output and exit status with GNU `[` / `test`.

```sh
make -C .. test-lbracket
# or directly:
sh tests/test-gnu.sh ../bin/'['
```

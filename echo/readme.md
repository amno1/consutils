# echo

Everything not listed here is meant to work as in GNU `echo`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `echo` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Echo_(command)). For usage see [the
manual page](https://man7.org/linux/man-pages/man1/echo.1.html) installed on
your system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#echo-invocation).

## Examples

```console
# Print the arguments
$ echo hello world
hello world

# No newline at the end
$ echo -n hello; echo ' world'
hello world

# Interpret backslash escapes
$ echo -e 'one\ttwo\nthree'
one	two
three
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:echo 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Print the arguments
(sh:echo '("hello" "world"))
;; prints: hello world
;; => "hello world\n"

;; Without the newline
(sh:echo '("hello") :no-newline t)
;; prints: hello
;; => "hello"

;; Interpret backslash escapes
(sh:echo '("one\\ttwo") :escapes t)
;; prints: one	two
;; => "one	two\n"

;; Only return the text
(sh:echo '("quiet") :stream nil)
;; => "quiet\n"
```

## Differences from GNU

None known.

## About

A GNU `echo` clone for SBCL: `-n`, `-e`, `-E` and the backslash escapes `\\ \a \b \c \e \f \n \r \t \v \0NNN \NNN \xHH`.
Checked against GNU echo 9.12 by `tests/test-gnu.py` (2822 comparisons of stdout and exit status: fixed cases, every escape,
option prefixes, `POSIXLY_CORRECT`, and 1500 seeded random argument lists). `\u` and `\U` are not escapes in GNU echo and stay as typed.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

`make` builds `../bin/echo`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `echo`.

```sh
make -C .. test-echo
# or directly:
sh tests/test-gnu.sh ../bin/echo
```

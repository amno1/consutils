# tty

## About

A clone of GNU `tty` written in Common Lisp for SBCL: prints the file name of
the terminal connected to standard input, or only reports whether there is one
with `-s`/`--silent`/`--quiet`. Output, diagnostics and exit status are checked
against GNU `tty` 9.12 by `tests/test-gnu.sh`.

For general information about the `tty` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Tty_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/tty.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#tty-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `tty`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# The terminal on standard input
$ tty

# Not a terminal
$ tty < /dev/null; echo $?
not a tty
1

# Be quiet and only set the status
$ tty -s < /dev/null; echo $?
1
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:tty 'function)` lists
them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The terminal on standard input
(sh:tty)

;; Be quiet, and look at the second value
(sh:tty :silent t)
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

`make` builds `../bin/tty`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `tty`.

```sh
make -C .. test-tty
# or directly:
sh tests/test-gnu.sh ../bin/tty
```

There are 42 checks, including real terminals through `script(1)`; a fake `tty`
that always exits 0 fails all of them.

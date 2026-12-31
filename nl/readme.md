# nl

## About

A clone of GNU `nl` written in Common Lisp for SBCL: writes files with line
numbers added.

For general information about the `nl` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Nl_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/nl.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#nl-invocation).

## Differences from GNU

`cons-re` matches the regular expressions of `-bpBRE` and the like. It differs
from the GNU C library here:

- `.` matches a NUL byte.
- A range that ends before it starts, such as `[z-a]`, is an error.
- Some errors have other words: a lone `[` gives `Unmatched [ or [^`.

GNU `nl` 9.12 has two bugs with `-d` that later versions fixed. We behave like
the later versions: with `-d ''` we do not treat empty lines as header lines,
and a one-character `-d` after a longer one works.

Everything else not listed here is meant to work as in GNU `nl`; anything else
that differs is a bug. As in all programs here, `--help` ends with this
project's bug address, `--version` names this port, and messages are in English
and quote with `'…'` in every locale.

## Use from Lisp

The package `nl` has two functions, `nl` and `nl-string`, so it can be `:use`d.
It loads without the command line parser.

```lisp
(asdf:load-asd #p"/path/to/consutils/nl/nl.asd")
(asdf:load-system :nl)
(use-package :nl)

;; Number the nonempty lines of a file
(nl "file.txt")

;; Number all lines of a string, with leading zeros
(nl-string (format nil "a~%~%b~%") :body :all :format :rz)

;; Number only the lines that start with a semicolon
(nl "file.lisp" :body "^;")
```

`shellutils` exports the same two functions.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib`, `cons-re` and
`character-classes` cloned next to the `consutils` repository.

## Building

```sh
make
```

It builds `../bin/nl`, a self-contained executable. The build script uses the
`sbcl-512` fork when present, and stock SBCL otherwise;
`make LISP=/path/to/sbcl` picks another SBCL. Run `make clean` to remove what
was built.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, exit status and what is left
of standard input with GNU `nl`.

```sh
make -C .. test-nl
```

# tac

## About

A clone of GNU `tac` written in Common Lisp for SBCL: writes files with their
lines in reverse order.

For usage see [the manual
page](https://man7.org/linux/man-pages/man1/tac.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#tac-invocation).

## Differences from GNU

`cons-re` matches the regular expression of `-r`, in the Emacs syntax that GNU
`tac` uses. It differs from GNU here:

- Some errors have other words: a lone `[` gives `Unmatched [ or [^`.
- GNU `tac` reads a file backwards in pieces of 8192 bytes, so on a long file
  `^` can also match in the middle of a line, where a piece starts. We treat
  the whole file as one text. For example, `-b -r -s '^$'` can give other
  output than GNU on a long file.
- With a separator thousands of bytes long, GNU `tac` 9.12 can split at other
  places than a plain search from the end of the file does.

With `-r -s .` or `-r -s '$'`, which match nearly everywhere, we are slower than
GNU `tac`.

Everything else not listed here is meant to work as in GNU `tac`; anything else
that differs is a bug. As in all programs here, `--help` ends with this
project's bug address, `--version` names this port, and messages are in English
and quote with `'…'` in every locale.

## Use from Lisp

The package `tac` has two functions, `tac` and `tac-string`, so it can be
`:use`d. It loads without the command line parser.

```lisp
(asdf:load-asd #p"/path/to/consutils/tac/tac.asd")
(asdf:load-system :tac)
(use-package :tac)

;; The last line of a file first
(tac "file.txt")

;; Reverse the fields of a string
(tac-string "a:b:c:" :separator ":")

;; Split before each line that starts with a star
(tac "notes.org" :separator "^\\*" :regex t :before t)
```

`shellutils` exports the same two functions.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib`, `cons-re` and
`character-classes` cloned next to the `consutils` repository.

## Building

```sh
make
```

It builds `../bin/tac`, a self-contained executable. The build script uses the
`sbcl-512` fork when present, and stock SBCL otherwise;
`make LISP=/path/to/sbcl` picks another SBCL. Run `make clean` to remove what
was built.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, exit status and what is left
of standard input with GNU `tac`.

```sh
make -C .. test-tac
```

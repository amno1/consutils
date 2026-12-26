# basename

## About

A clone of GNU `basename` written in Common Lisp for SBCL.

For general information about the `basename` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Basename). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/basename.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#basename-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `basename`; anything else
that differs is a bug. As in all programs here, `--help` ends with this
project's bug address, `--version` names this port, and messages are in English
and quote with `'…'` in every locale; some show non-ASCII text as escapes such
as `'\303\251'`.

## Examples

```console
# Remove the directory part
$ basename /usr/bin/sort
sort

# Remove a suffix as well
$ basename include/stdio.h .h
stdio

# Several names at once
$ basename -a any/str1 any/str2
str1
str2

# Same with -s, which also implies -a
$ basename -s .tar.gz /tmp/a.tar.gz /tmp/b.tar.gz
a
b
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:basename 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Remove the directory part
(sh:basename "/usr/bin/sort")
;; => "sort"

;; Remove a suffix as well
(sh:basename "include/stdio.h" :suffix ".h")
;; => "stdio"

;; A list of names gives a list
(sh:basename '("any/str1" "any/str2"))
;; => ("str1" "str2")

;; Write the names to a stream, one for each line
(sh:basename '("a/b.c" "d/e.c") :suffix ".c" :stream *standard-output*)
;; prints:
;;   b
;;   e
;; => ("b" "e")
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/basename`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU
`basename`.

```sh
make -C .. build-basename
sh tests/test-gnu.sh ../bin/basename
```

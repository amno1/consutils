# link

## About

A clone of GNU `link` written in Common Lisp for SBCL: calls `link(2)` to
create a hard link named `FILE2` to an existing `FILE1`.

For general information about the `link` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Link_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/link.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#link-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `link`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Make a second name for a file
$ echo hi > a; link a b; cat b
hi
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:link 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Make a second name for a file
(sh:tee '("a.txt") :input "hi" :stream nil)
;; => T
(sh:link "a.txt" "b.txt")
;; => T

;; Both names are the same file
(sh:stat '("a.txt" "b.txt") :format "%h links, %s bytes: %n" :stream *standard-output*)
;; prints:
;;   2 links, 2 bytes: a.txt
;;   2 links, 2 bytes: b.txt
;; => T
```

## Implementation details

Structure follows the other utilities: `packages.cl`, `common.cl` (diagnostics,
gnulib `quote`/`quoteaf`), `api.cl` (`link-file` via `sb-posix:link`),
`cli-options.cl`, `driver.cl`, `main.cl`.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/link`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `link`.

```sh
make -C .. test-link
# or directly:
sh tests/test-gnu.sh ../bin/link
```

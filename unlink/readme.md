# unlink

## About

A clone of GNU `unlink` written in Common Lisp for SBCL.

For general information about the `unlink` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Unlink_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/unlink.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#unlink-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `unlink`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Remove a file
$ touch f; unlink f; [ -e f ] || echo gone
gone
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:unlink 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Remove a file
(sh:tee '("f") :input "x" :stream nil)
;; => T
(sh:unlink "f")
;; => T
(probe-file "f")
;; => NIL
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

From the `consutils` root, `make build-unlink` builds `bin/unlink` (a self-contained
SBCL executable), and `make` builds the multicall binary `bin/consutils`.
It uses `~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise;
`make LISP=/path/to/sbcl` picks another SBCL build.

```sh
make -C .. build-unlink
```

## Testing

`unlink` does not have a standalone `tests/test-gnu.sh` script yet; run the
repository test suite (`make -C .. test`) to exercise the `:shellutils` tests
and bundle smoke checks.

```sh
make -C .. test
```

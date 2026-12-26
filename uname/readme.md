# uname

## About

A clone of GNU `uname` written in Common Lisp for SBCL; the same binary is
`arch` when invoked under that name. The output formats, the field order, the
`-a`/`-A` rules and the diagnostics are checked against GNU `uname` 9.12 by
`tests/test-gnu.sh`.

For general information about the `uname` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Uname). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/uname.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#uname-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `uname`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# The kernel name, and the machine
$ uname -s; uname -m
Linux
x86_64

# Everything
$ uname -a

# The kernel release
$ uname -r
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:uname 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The kernel name
(sh:uname)
;; => "Linux", ((:SYSNAME . "Linux"))

;; The machine, and the kernel release
(sh:uname :machine t)
(sh:uname :kernel-release t)

;; Everything
(sh:uname :all t)
```

## Implementation details

The system information comes from a direct call to libc's `uname(2)`: neither
SBCL nor `sb-posix` has a binding for it (the older draft called
`sb-unix:unix-uname`, which does not exist), and the gage3 sources do not
contain a uname implementation to reuse.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

`make` builds `../bin/uname`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `uname`.

```sh
make -C .. test-uname
# or directly:
sh tests/test-gnu.sh ../bin/uname
```

There are 54 command lines; a fake `uname` fails 48 of them.

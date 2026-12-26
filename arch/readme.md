# arch

## About

A clone of GNU `arch` written in Common Lisp for SBCL: prints the machine
architecture (`uname -m`). Checked against `uname -m` and GNU `arch` semantics
by `tests/test-gnu.sh`.

For usage of the `arch` command see [the manual
page](https://man7.org/linux/man-pages/man1/arch.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#arch-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `arch`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Print the machine hardware name
$ arch
x86_64

# It is the same as uname -m
$ [ "$(arch)" = "$(uname -m)" ] && echo same
same
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, see `(documentation 'sh:arch 'function)`.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The machine hardware name
(sh:arch)
;; => "x86_64"

;; Print it as well
(sh:arch :stream *standard-output*)
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

`make` builds `../bin/arch`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `arch`.

```sh
make -C .. test-arch
# or directly:
sh tests/test-gnu.sh ../bin/arch
```

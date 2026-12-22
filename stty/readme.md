# stty

Everything not listed here is meant to work as in GNU `stty`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some show non-ASCII text as escapes such as `'\303\251'`.

For usage of the `stty` command see [the manual
page](https://man7.org/linux/man-pages/man1/stty.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#stty-invocation).

## Examples

```console
# The size of the terminal
$ stty size

# All settings, in a form to read
$ stty -a

# Turn echo off for a password, then on again
$ stty -echo; read -r secret; stty echo

# Save the settings and restore them
$ saved=$(stty -g); stty raw; stty "$saved"
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:stty 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; All settings
(sh:stty :all t)

;; Turn echo off, then on again
(sh:stty :settings '("-echo"))
(sh:stty :settings '("echo"))
```

## Differences from GNU

None known.

## About

Common Lisp (`SBCL`) implementation of GNU coreutils `stty`.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

`make` builds `../bin/stty`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` and `../tests/stty/run-tests.sh` compare output and exit
status with GNU `stty`.

```sh
make -C .. test-stty
# or directly:
sh tests/test-gnu.sh ../bin/stty
```

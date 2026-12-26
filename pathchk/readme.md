# pathchk

## About

A clone of GNU `pathchk` written in Common Lisp for SBCL: validates file names
for validity and POSIX portability (`-p`, `-P`, `--portability`). Checked
against GNU `pathchk` 9.12 by `tests/test-gnu.sh`.

For usage of the `pathchk` command see [the manual
page](https://man7.org/linux/man-pages/man1/pathchk.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#pathchk-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `pathchk`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# A name that is fine
$ pathchk /usr/bin/sort; echo $?
0

# Check for portable file names
$ pathchk -p 'bad name'; echo $?
pathchk: non-portable character ' ' in file name 'bad name'
1

# A name that starts with a hyphen
$ pathchk -P -- '-leading'; echo $?
pathchk: leading '-' in a component of file name '-leading'
1
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:pathchk 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; A name that is fine
(sh:pathchk '("/usr/bin/sort"))
;; => T, NIL

;; Check for portable names
(sh:pathchk '("good_name" "bad name") :portability t)
;; => NIL, ("bad name")
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

`make` builds `../bin/pathchk`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `pathchk`.

```sh
make -C .. test-pathchk
# or directly:
sh tests/test-gnu.sh ../bin/pathchk
```

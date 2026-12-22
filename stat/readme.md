# stat

## About

A GNU `stat` clone for SBCL: displays file (`statx`) and file system (`statfs`)
status in default, terse (`-t`), `--format` (`-c`), or `--printf` modes.
Checked against GNU `stat` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/stat
```

## Differences from GNU

- Fractional epoch timestamps (`%W`, `%X`, `%Y`, `%Z`) before 1970 round toward
  $-\infty$ rather than toward zero (so `-0.05` with `%.1Y` prints `-0.1` and
  `-0.999999999` prints `-1.0`).
- When a fractional epoch timestamp exceeds the directive's field width (e.g.
  `%13.6Y`), no bogus trailing spaces are emitted, and widths or precisions
  above `INT_MAX` emit nothing rather than clamping to `INT_MAX`.

Everything not listed here is meant to work as in GNU `stat`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Size and type
$ printf hello > f; stat -c '%s %F' f
5 regular file

# With the name
$ stat -c '%n: %s bytes' f
f: 5 bytes

# The permission bits, of a file just given a mode
$ chmod 640 f; stat -c %a f; stat -c %A f
640
-rw-r-----

# A directory, by file system
$ stat -f -c %T .
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:stat 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Make a file
(sh:tee '("f") :input "hello" :stream nil)

;; Size and type
(sh:stat "f" :format "%s %F")
;; prints: 5 regular file
;; => T

;; The name too
(sh:stat "f" :format "%n: %s bytes")
;; prints: f: 5 bytes
;; => T

;; The file system type
(sh:stat "." :file-system t :format "%T")
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

`make` builds `../bin/stat`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `stat`.

```sh
make -C .. test-stat
# or directly:
sh tests/test-gnu.sh ../bin/stat
```

For usage of the `stat` command see [the manual
page](https://man7.org/linux/man-pages/man1/stat.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#stat-invocation).

# sleep

## About

A clone of GNU `sleep` written in Common Lisp for SBCL: pauses for the sum of
one or more floating-point durations with optional `s`/`m`/`h`/`d` suffixes,
honoring both active locale and C-locale decimal syntax.

For general information about the `sleep` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Sleep_(command)). For usage see [the
manual page](https://man7.org/linux/man-pages/man1/sleep.1.html) installed on
your system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#sleep-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `sleep`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Wait a tenth of a second
$ sleep 0.1; echo done
done

# Suffixes add up: two and a half minutes
$ sleep 2m 30s
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:sleep 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Wait a tenth of a second
(sh:sleep 0.1)
;; => T

;; Several intervals add up, as strings too
(sh:sleep "2m" "30s")
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/sleep`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `sleep`.

```sh
make -C .. test-sleep
# or directly:
sh tests/test-gnu.sh ../bin/sleep
```

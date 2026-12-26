# nice

## About

A clone of GNU `nice` written in Common Lisp for SBCL: prints the current
process niceness when invoked without a command, or runs `COMMAND [ARG]...`
with adjusted scheduling niceness.

For general information about the `nice` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Nice_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/nice.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#nice-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `nice`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Run a command with a higher niceness (a lower priority)
$ nice -n 5 nice

# Without a command the current niceness is printed
$ nice
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:nice 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The current niceness
(sh:nice)

;; Run a command with a higher niceness
(sh:nice :command '("nice") :adjustment 5)
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/nice`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `nice`.

```sh
make -C .. test-nice
# or directly:
sh tests/test-gnu.sh ../bin/nice
```

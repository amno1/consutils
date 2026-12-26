# who

## About

A clone of GNU `who` written in Common Lisp for SBCL.

For general information about the `who` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Who_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/who.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#who-invocation).

## Differences from GNU

- `--lookup` is best effort and may show the host as recorded.

Everything not listed here is meant to work as in GNU `who`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Who is logged in
$ who

# With a heading, or only a count
$ who -H; who -q

# The time of the last boot
$ who -b
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:who 'function)` lists
them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Who is logged in
(sh:who)

;; With a heading, or only a count
(sh:who :heading t)
(sh:who :count t)
```

## Implementation details

The parts:

- `common/src/utmp.cl` — the 384-byte Linux utmp record parser (the format glibc writes on 32- and 64-bit; the `__WORDSIZE_TIME64_COMPAT32` variant with 32-bit `ut_tv`).
- `api.cl` — pure helpers: `idle-string`, `time-string`, `format-time-string`, `is-tty-writable-p`, `extract-trimmed-name`.
- `format.cl` — `print-line` and the per-record-type printers.
- `driver.cl` — `scan-entries`, `list-entries-who`, `who`.
- `cli-options.cl` — the flag labyrinth and its interactions (`-a`, `-u`, `-q`, `-s`, `-H`, `-m`, `-T`/`-w`, `--lookup`, `-b`, `-d`, `-l`, `-p`, `-r`, `-t`).

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/who`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`make -C .. test-who` runs the golden parity tests in `../tests/who/run-tests.sh`
against GNU `who`.

```sh
make -C .. test-who
```

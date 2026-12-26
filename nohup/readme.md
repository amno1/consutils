# nohup

## About

A clone of GNU `nohup` written in Common Lisp for SBCL: runs `COMMAND [ARG]...`
with `SIGHUP` ignored and redirects TTY stdin/stdout/stderr (`nohup.out` or
`$HOME/nohup.out` with `0600` mode overriding `umask`).

For general information about the `nohup` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Nohup). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/nohup.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#nohup-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `nohup`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Run a command that ignores the hangup signal
$ nohup echo hello
hello

# A long job that keeps running after the terminal closes
$ nohup ./long-job > out.log 2>&1 &
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:nohup 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Run a command that ignores the hangup signal
(sh:nohup '("echo" "hello"))
;; prints: hello
;; => 0
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/nohup`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `nohup`.

```sh
make -C .. test-nohup
# or directly:
sh tests/test-gnu.sh ../bin/nohup
```

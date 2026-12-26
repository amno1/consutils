# logname

## About

A clone of GNU `logname` written in Common Lisp for SBCL: prints the user's
login name, as `getlogin(3)` reports it. Without a login name it says
`logname: no login name` and exits 1. Checked against GNU `logname` 9.12 by
`tests/test-gnu.sh`.

For general information about the `logname` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Logname). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/logname.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#logname-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `logname`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# The name the user logged in with
$ logname
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:logname 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The name the user logged in with
(sh:logname)
```

## Implementation details

POSIX requires `getlogin` and forbids falling back to `$LOGNAME`, `$USER` or
the user database, so there is no fallback. `getlogin` is called through
`sb-alien`.

The structure is the one of the other utilities: `packages.cl`, `common.cl`,
`api.cl` (`login-name`), `cli-options.cl`, `driver.cl`, `main.cl`.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

`make` builds `../bin/logname`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `logname`.

```sh
make -C .. test-logname
# or directly:
sh tests/test-gnu.sh ../bin/logname
```

The checks cover stdout, stderr and exit status for about 50 command lines, run
with stdin from `/dev/null`, in a new session, on a pseudo-terminal through
`script(1)`, with standard output closed and full; a fake `logname` fails most
of them.

# hostid

## About

A clone of GNU `hostid` written in Common Lisp for SBCL: prints the 32-bit
numeric identifier for the current host in 8-digit lowercase hexadecimal
(`gethostid(3)` masked to `0xffffffff`).

For usage of the `hostid` command see [the manual
page](https://man7.org/linux/man-pages/man1/hostid.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#hostid-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `hostid`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# The numeric identifier of this host
$ hostid
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:hostid 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The identifier of this host
(sh:hostid)
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/hostid`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `hostid`.

```sh
make -C .. test-hostid
# or directly:
sh tests/test-gnu.sh ../bin/hostid
```

# readlink

## About

A clone of GNU `readlink` written in Common Lisp for SBCL: prints the value of
a symbolic link or canonical file name. Output, diagnostics, quoting styles,
canonicalization modes and exit statuses are checked against GNU `readlink`
9.12 by `tests/test-gnu.sh`.

For usage of the `readlink` command see [the manual
page](https://man7.org/linux/man-pages/man1/readlink.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#readlink-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `readlink`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Where a symbolic link points
$ ln -s /usr/bin/env mylink; readlink mylink
/usr/bin/env

# The full path, following every link
$ readlink -f mylink
/usr/bin/env

# Normalise a path that need not exist
$ readlink -m /a/b/../c
/a/c
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:readlink 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Make a symbolic link
(sb-posix:symlink "/usr/bin/env" "mylink")

;; Where it points
(sh:readlink "mylink")
;; => "/usr/bin/env"

;; The full path, following every link
(sh:readlink "mylink" :canonicalize t)
;; => "/usr/bin/env"

;; Normalise a path that need not exist
(sh:readlink "/a/b/../c" :canonicalize-missing t)
;; => "/a/c"
```

## Implementation details

Structure follows the other utilities in consutils: `packages.cl`, `common.cl`
(libc foreign bindings, diagnostics, exit statuses), `api.cl` (gnulib quotearg
compatibility, `read-symlink`, and canonicalize modes `CAN_ALL_BUT_LAST`,
`CAN_EXISTING`, `CAN_MISSING`), `cli-options.cl` (GNU getopt matching,
permutations, `--help`, `--version`), `driver.cl` (execution loop, quoting,
error formatting), and `main.cl` (entry point).

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

`make` builds `../bin/readlink`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `readlink`.

```sh
make -C .. test-readlink
# or directly:
sh tests/test-gnu.sh ../bin/readlink
```

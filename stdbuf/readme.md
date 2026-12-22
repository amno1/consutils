# stdbuf

Everything not listed here is meant to work as in GNU `stdbuf`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For usage of the `stdbuf` command see [the manual
page](https://man7.org/linux/man-pages/man1/stdbuf.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#stdbuf-invocation).

## Examples

```console
# Make the output of a command line buffered
$ seq 3 | stdbuf -oL cat
1
2
3

# No buffering at all, for the output and the error
$ stdbuf -o0 -e0 echo hi
hi
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:stdbuf 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Line buffer the output of a command
(sh:stdbuf '("echo" "hi") :output "L")
;; prints: hi
;; => 0

;; No buffering at all
(sh:stdbuf '("echo" "hi") :output "0" :error "0")
;; prints: hi
;; => 0
```

## Differences from GNU

None known.

## About

Common Lisp (`SBCL`) implementation of GNU coreutils `stdbuf`, paired with its
`LD_PRELOAD` helper `libstdbuf.so`.

## Requirements

Linux on x86-64, SBCL, and a C compiler (`cc`) for `libstdbuf.so`. You will need
`conslib` cloned next to the `consutils` repository.

## Building

`make` builds both `../bin/stdbuf` (a self-contained SBCL executable) and its
`LD_PRELOAD` helper `../bin/libstdbuf.so`. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output and exit status with GNU `stdbuf`.

```sh
make -C .. test-stdbuf
# or directly:
sh tests/test-gnu.sh ../bin/stdbuf
```

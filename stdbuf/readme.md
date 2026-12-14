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

## Differences from GNU

None known.

## About

Common Lisp (`SBCL`) implementation of GNU coreutils `stdbuf`, paired with its
`LD_PRELOAD` helper `libstdbuf.so`.

## Build

```sh
make
```

This builds both `stdbuf` and its `LD_PRELOAD` helper `libstdbuf.so`.

## Test

```sh
sh tests/test-gnu.sh ../bin/stdbuf
```

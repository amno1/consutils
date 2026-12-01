# stdbuf

Everything not listed here is meant to work as in GNU `stdbuf`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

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

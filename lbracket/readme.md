# `[` and `test`

Everything not listed here is meant to work as in GNU `[` and `test`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

Common Lisp (`SBCL`) implementation of GNU coreutils `[` (and its `test` alias).

## Build

```sh
make
```

Builds `bin/lbracket` with the `bin/[` and `bin/test` links to it.

## Test

```sh
sh tests/test-gnu.sh ./'['
```

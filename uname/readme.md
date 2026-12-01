# uname

Everything not listed here is meant to work as in GNU `uname`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `uname` clone for SBCL (the same binary is `arch` when invoked under that name). The
system information comes from a direct call to libc's `uname(2)`: neither SBCL nor `sb-posix` has a binding
for it (the older draft called `sb-unix:unix-uname`, which does not exist), and the gage3 sources do not contain a
uname implementation to reuse. The output formats, the field order, the `-a`/`-A` rules and the diagnostics are
checked against GNU uname 9.12 by `tests/test-gnu.sh` (54 command lines; a fake `uname` fails 48 of them).

```
make
sh tests/test-gnu.sh ../bin/uname
```

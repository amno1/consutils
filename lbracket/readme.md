# `[` and `test`

Everything not listed here is meant to work as in GNU `[` and `test`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `[` and `test` commands see the [Wikipedia
article](https://en.wikipedia.org/wiki/Test_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/test.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#test-invocation).

## Examples

```console
# Test a file (run through env so that the program, not the shell builtin, runs)
$ env [ -f /etc/passwd ]; echo $?
0

# Compare numbers; the closing bracket is required for [
$ env [ 3 -lt 5 ]; echo $?
0

# The same as test
$ env test -d /tmp; echo $?
0

# Strings
$ env test abc = abc; echo $?
0
```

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

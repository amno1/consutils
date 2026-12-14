# factor

Everything not listed here is meant to work as in GNU `factor`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `factor` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Factor_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/factor.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#factor-invocation).

## Differences from GNU

None known.

## About

A GNU `factor` clone for SBCL: factors arbitrary-precision non-negative integers
given on the command line or read from standard input (` `, `\t`, `\n` delimited).
Checked against GNU `factor` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/factor
```

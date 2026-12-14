# expr

Everything not listed here is meant to work as in GNU `expr`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `expr` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Expr). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/expr.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#expr-invocation).

## Differences from GNU

None known.

## About

A GNU `expr` clone for SBCL: evaluates arbitrary-precision arithmetic, comparisons
(numeric or `strcoll`), boolean short-circuit `&`/`|`, and POSIX BRE / multibyte string
operations (`:`, `match`, `substr`, `index`, `length`). Checked against GNU `expr` 9.12
by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/expr
```

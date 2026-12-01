# expr

Everything not listed here is meant to work as in GNU `expr`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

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

Structure follows the other utilities: `packages.cl`, `common.cl` (libc regex/locale/mbrtowc
FFI, raw octet I/O, diagnostics, quoting), `api.cl` (arbitrary-precision recursive-descent
evaluator and multibyte helpers), `cli-options.cl`, `driver.cl`, `main.cl`.

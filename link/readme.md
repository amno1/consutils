# link

Everything not listed here is meant to work as in GNU `link`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `link` clone for SBCL: calls `link(2)` to create a hard link named `FILE2`
to an existing `FILE1`. Checked against GNU `link` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/link
```

Structure follows the other utilities: `packages.cl`, `common.cl` (diagnostics, gnulib
`quote`/`quoteaf`), `api.cl` (`link-file` via `sb-posix:link`), `cli-options.cl`, `driver.cl`,
`main.cl`.

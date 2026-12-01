# false

Everything not listed here is meant to work as in GNU `false`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `false` clone for SBCL: exits with status 1, ignoring all arguments except a sole
`--help` or `--version` (both of which also exit with status 1). Checked against GNU `false` 9.12
by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/false
```

Structure follows the other utilities: `packages.cl`, `common.cl` (`write(2)`, exit status),
`api.cl` (`classify-args`), `cli-options.cl`, `driver.cl`, `main.cl`.

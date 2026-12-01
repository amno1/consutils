# nice

Everything not listed here is meant to work as in GNU `nice`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `nice` clone for SBCL: prints the current process niceness when invoked
without a command, or runs `COMMAND [ARG]...` with adjusted scheduling niceness.
Checked against GNU `nice` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/nice
```

Structure follows the other utilities: `packages.cl`, `common.cl` (libc `nice(2)`,
`execvp`, diagnostics, quoting), `api.cl` (adjustment parsing/clamping, niceness
query/adjust, command exec), `cli-options.cl`, `driver.cl`, `main.cl`.

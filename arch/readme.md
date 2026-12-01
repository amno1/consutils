# arch

Everything not listed here is meant to work as in GNU `arch`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `arch` clone for SBCL: prints the machine architecture (`uname -m`).
Checked against `uname -m` and GNU `arch` semantics by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/arch
```

Structure follows the other utilities: `packages.cl`, `common.cl` (`uname(2)` and `write(2)` via `sb-alien`),
`api.cl` (`machine-architecture`), `cli-options.cl`, `driver.cl`, `main.cl`.

# hostid

Everything not listed here is meant to work as in GNU `hostid`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `hostid` clone for SBCL: prints the 32-bit numeric identifier for the current host
in 8-digit lowercase hexadecimal (`gethostid(3)` masked to `0xffffffff`). Checked against
GNU `hostid` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/hostid
```

Structure follows the other utilities: `packages.cl`, `common.cl` (`gethostid(3)` and `write(2)`
via `sb-alien`), `api.cl` (`host-id`, `format-host-id`), `cli-options.cl`, `driver.cl`, `main.cl`.

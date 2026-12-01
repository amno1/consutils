# uptime

Everything not listed here is meant to work as in GNU `uptime`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known, but GNU `uptime` was not available to compare with: the `uptime`
installed here is from procps.

## About

Uses the shared utmp parser in `common/src/utmp.cl`. New pieces: `getloadavg` alien wrapper, uptime arithmetic, and the specific output format.

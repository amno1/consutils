# sleep

Everything not listed here is meant to work as in GNU `sleep`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `sleep` clone for SBCL: pauses for the sum of one or more floating-point
durations with optional `s`/`m`/`h`/`d` suffixes, honoring both active locale
and C-locale decimal syntax. Checked against GNU `sleep` 9.12 by
`tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/sleep
```

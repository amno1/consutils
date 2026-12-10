# stat

Everything not listed here is meant to work as in GNU `stat`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

- Fractional epoch timestamps (`%W`, `%X`, `%Y`, `%Z`) before 1970 round toward
  $-\infty$ rather than toward zero (so `-0.05` with `%.1Y` prints `-0.1` and
  `-0.999999999` prints `-1.0`).
- When a fractional epoch timestamp exceeds the directive's field width (e.g.
  `%13.6Y`), no bogus trailing spaces are emitted, and widths or precisions
  above `INT_MAX` emit nothing rather than clamping to `INT_MAX`.

## About

A GNU `stat` clone for SBCL: displays file (`statx`) and file system (`statfs`)
status in default, terse (`-t`), `--format` (`-c`), or `--printf` modes.
Checked against GNU `stat` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/stat

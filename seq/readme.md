# seq

Everything not listed here is meant to work as in GNU `seq`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `seq` clone for SBCL: prints numeric sequences from `FIRST` to `LAST` in
steps of `INCREMENT`, supporting arbitrary-precision integer ranges (`inf` and
80+ digit numbers), exact decimal/hex-float operands, `-w`/`--equal-width`,
`-s`/`--separator`, and `-f`/`--format`. Checked against GNU `seq` 9.12 by
`tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/seq
```

Structure follows the other utilities: `packages.cl`, `common.cl` (libc FFI for
`setlocale`, `localeconv`, `snprintf`, `write`, diagnostics, quoting), `api.cl`
(operand scanning, fast arbitrary-precision integer emitter `seq-fast`, exact
rational / fixed-point / `snprintf` sequence printing), `cli-options.cl`,
`driver.cl`, `main.cl`.

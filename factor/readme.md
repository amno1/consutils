# factor

Everything not listed here is meant to work as in GNU `factor`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `factor` clone for SBCL: factors arbitrary-precision non-negative integers
given on the command line or read from standard input (` `, `\t`, `\n` delimited).
Checked against GNU `factor` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/factor
```

Structure follows the other utilities: `packages.cl`, `common.cl` (buffered line/pipe
output, raw diagnostics, quoting), `api.cl` (trial division, Baillie-PSW primality test,
Pollard-Brent rho factorization, integer validation), `cli-options.cl`, `driver.cl`, `main.cl`.

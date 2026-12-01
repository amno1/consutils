# printenv

Everything not listed here is meant to work as in GNU `printenv`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

- `locale` and `clocale` quoting use ‘…’ in any UTF-8 locale; marks that GNU takes
  from a translation, such as ”…” in Swedish, are not reproduced.

## About

A GNU `printenv` clone for SBCL: print the environment, or the values of named variables, optionally
NUL-terminated (`-0`/`--null`) and quoted (`--quoting-style=WORD`, and by default on a terminal).
Checked by `tests/test-gnu.py` (1003 checks: against GNU printenv for lookup, options and quoting, and on a
pseudo-terminal through `script(1)`).

```
make
sh tests/test-gnu.sh ../bin/printenv
```

Structure follows the other utilities: `packages.cl`, `common.cl`, `api.cl` (quoting styles, lookup),
`cli-options.cl`, `driver.cl`, `main.cl`.

## Quoting

The styles are written after gnulib's quotearg. No coreutils release has `--quoting-style` yet, so the test compares the quoting with a GNU `printenv` built from the coreutils sources (`$GNU_PRINTENV`, else `~/repos/coreutils/src/printenv`) in every style: 47 awkward names (spaces, quotes, controls, non-ASCII, shell metacharacters, leading `~` and `#`) in the C locale and in a UTF-8 locale, apart from `locale` and `clocale` outside C.

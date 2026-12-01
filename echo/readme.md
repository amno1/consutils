# echo

Everything not listed here is meant to work as in GNU `echo`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `echo` clone for SBCL: `-n`, `-e`, `-E` and the backslash escapes `\\ \a \b \c \e \f \n \r \t \v \0NNN \NNN \xHH`.
Checked against GNU echo 9.12 by `tests/test-gnu.py` (2822 comparisons of stdout and exit status: fixed cases, every escape,
option prefixes, `POSIXLY_CORRECT`, and 1500 seeded random argument lists). `\u` and `\U` are not escapes in GNU echo and stay as typed.

```
make
sh tests/test-gnu.sh ../bin/echo
```

Structure follows the other utilities (`packages.cl`, `common.cl`, `api.cl` with `interpret-escapes`, `cli-options.cl`, `driver.cl`, `main.cl`).

Start-up of the SBCL runtime (about 7 ms) is the whole run time.

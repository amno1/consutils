# whoami

Everything not listed here is meant to work as in GNU `whoami`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

Structure: pure logic in `api.cl`, driver in `driver.cl`, CLI parser in `cli-options.cl`, entry point in `main.cl`.

`sb-posix` doesn't expose `geteuid` or `getpwuid`, so those go through small alien declarations in `api.cl`.

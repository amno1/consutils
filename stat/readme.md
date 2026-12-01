# stat

Everything not listed here is meant to work as in GNU `stat`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `stat` clone for SBCL: displays file (`statx`) and file system (`statfs`)
status in default, terse (`-t`), `--format` (`-c`), or `--printf` modes.
Checked against GNU `stat` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/stat
```

Structure follows the other utilities: `packages.cl`, `common.cl` (libc FFI for
`statx`, `statfs`, `localtime_r`, `strftime`, `realpath`, `dlopen`,
diagnostics, quoting), `printf.cl` (the printf subset the directives use, checked
against libc by `tests/test-printf.lisp`), `api.cl` (human fstype/mode/time formatters, `QUOTING_STYLE`,
epoch-second alignment, mount point discovery, directive/escape engine),
`cli-options.cl`, `driver.cl`, `main.cl`.

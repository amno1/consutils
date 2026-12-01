# pathchk

Everything not listed here is meant to work as in GNU `pathchk`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `pathchk` clone for SBCL: validates file names for validity and POSIX
portability (`-p`, `-P`, `--portability`). Checked against GNU `pathchk` 9.12
by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/pathchk
```

Structure follows the other utilities: `packages.cl`, `common.cl` (libc FFI for
`lstat`, `pathconf`, `mbrlen`, `setlocale`, diagnostics, `quote`/`quotef`/`quoteaf`),
`api.cl` (`validate-file-name`, portability/length checks), `cli-options.cl`,
`driver.cl`, `main.cl`.

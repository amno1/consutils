# du

Everything not listed here is meant to work as in GNU `du`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `du` clone for SBCL: summarizes device or apparent disk usage recursively for directories
and files. Checked against GNU `du` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/du
```

Structure follows the other utilities: `packages.cl`, `common.cl` (libc bindings for `stat`, `lstat`,
`fnmatch`, `isatty`, `write`, `localtime_r`, `tzset`, `strftime`, `setlocale`), `api.cl` (`duinfo`,
`stat-entry`, block-size & threshold parsing, gnulib `human_readable`, `excluded-file-name-p`,
`format-time`, `quotearg`), `cli-options.cl`, `driver.cl` (post-order directory walk, hard-link
deduplication, cycle detection, `--files0-from`, `--total`), `main.cl`.

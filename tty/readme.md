# tty

Everything not listed here is meant to work as in GNU `tty`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `tty` clone: print the file name of the terminal connected to standard input, or only report
whether there is one with `-s`/`--silent`/`--quiet`. Output, diagnostics and exit status are checked against
GNU tty 9.12 by `tests/test-gnu.sh` (42 checks, including real terminals through `script(1)`; a fake `tty`
that always exits 0 fails all of them).

Structure follows the other utilities: `packages.cl`, `common.cl` (the libc calls, exit statuses),
`api.cl` (`terminal-p`, `terminal-name`, `tty-status`: the decision, with no output), `cli-options.cl`,
`driver.cl`, `main.cl`.

```
make
sh tests/test-gnu.sh ../bin/tty
```

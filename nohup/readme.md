# nohup

Everything not listed here is meant to work as in GNU `nohup`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `nohup` clone for SBCL: runs `COMMAND [ARG]...` with `SIGHUP` ignored and
redirects TTY stdin/stdout/stderr (`nohup.out` or `$HOME/nohup.out` with `0600`
mode overriding `umask`). Checked against GNU `nohup` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/nohup
```

Structure follows the other utilities: `packages.cl`, `common.cl` (libc FFI for
`isatty`, `open`, `dup2`, `fcntl`, `umask`, `signal`, `execvp`, quoting), `api.cl`
(`fd-reopen`, `$HOME/nohup.out` fallback, `exec-command`), `cli-options.cl`,
`driver.cl`, `main.cl`.

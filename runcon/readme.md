# runcon

Everything not listed here is meant to work as in GNU `runcon`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `runcon` clone for SBCL: runs a command in a modified SELinux security
context, or prints the current process context when invoked with no command.
Tested by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/runcon
```

Structure follows the other utilities: `packages.cl`, `common.cl` (`execv`/`execvp`,
`dlopen`/`dlsym`, diagnostics, quoting), `api.cl` (optional runtime `libselinux.so.1`
loading with non-SELinux `ENOTSUP` / `is_selinux_enabled() == 0` parity, context
computation and `execv`/`execvp`), `cli-options.cl`, `driver.cl`, `main.cl`.

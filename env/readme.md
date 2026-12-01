# env

Everything not listed here is meant to work as in GNU `env`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `env` clone for SBCL: runs a program in a modified environment (or prints the
modified environment). Checked against GNU `env` 9.12 by `tests/test-gnu.sh`; `--quoting-style` and
`--env0-from` are from coreutils git and in no release yet.

```sh
make
sh tests/test-gnu.sh ../bin/env
```

Structure follows the other utilities: `packages.cl`, `common.cl` (libc bindings for `environ`,
`execvp`, `sigaction`, `sigprocmask`, `sigset` operations, `isatty`, `write`), `api.cl`
(gnulib `quotearg`, `-S`/`--split-string`, signal parsing/resetting/masking/listing,
`--env0-from`, and `exec-with-env`), `cli-options.cl`, `driver.cl`, `main.cl`.

# env

Everything not listed here is meant to work as in GNU `env`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `env` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Env). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/env.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#env-invocation).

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

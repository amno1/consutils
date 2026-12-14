# du

Everything not listed here is meant to work as in GNU `du`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `du` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Du_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/du.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#du-invocation).

## Differences from GNU

None known.

## About

A GNU `du` clone for SBCL: summarizes device or apparent disk usage recursively for directories
and files. Checked against GNU `du` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/du
```

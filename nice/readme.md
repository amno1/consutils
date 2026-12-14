# nice

Everything not listed here is meant to work as in GNU `nice`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `nice` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Nice_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/nice.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#nice-invocation).

## Examples

```console
# Run a command with a higher niceness (a lower priority)
$ nice -n 5 nice

# Without a command the current niceness is printed
$ nice
```

## Differences from GNU

None known.

## About

A GNU `nice` clone for SBCL: prints the current process niceness when invoked
without a command, or runs `COMMAND [ARG]...` with adjusted scheduling niceness.
Checked against GNU `nice` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/nice
```

# link

Everything not listed here is meant to work as in GNU `link`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `link` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Link_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/link.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#link-invocation).

## Examples

```console
# Make a second name for a file
$ echo hi > a; link a b; cat b
hi
```

## Differences from GNU

None known.

## About

A GNU `link` clone for SBCL: calls `link(2)` to create a hard link named `FILE2`
to an existing `FILE1`. Checked against GNU `link` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/link
```

Structure follows the other utilities: `packages.cl`, `common.cl` (diagnostics, gnulib
`quote`/`quoteaf`), `api.cl` (`link-file` via `sb-posix:link`), `cli-options.cl`, `driver.cl`,
`main.cl`.

# unlink

Everything not listed here is meant to work as in GNU `unlink`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `unlink` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Unlink_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/unlink.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#unlink-invocation).

## Examples

```console
# Remove a file
$ touch f; unlink f; [ -e f ] || echo gone
gone
```

## Differences from GNU

None known.

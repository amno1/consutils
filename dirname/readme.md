# dirname

Everything not listed here is meant to work as in GNU `dirname`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `dirname` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Dirname). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/dirname.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#dirname-invocation).

## Examples

```console
# Remove the last component
$ dirname /usr/bin/sort
/usr/bin

# A name without a directory
$ dirname stdio.h
.

# Several names at once
$ dirname a/b c/d/e
a
c/d
```

## Differences from GNU

None known.

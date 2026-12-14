# basename

Everything not listed here is meant to work as in GNU `basename`; anything else
that differs is a bug. As in all programs here, `--help` ends with this
project's bug address, `--version` names this port, and messages are in English
and quote with `'…'` in every locale; some show non-ASCII text as escapes such
as `'\303\251'`.

For general information about the `basename` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Basename). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/basename.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#basename-invocation).

## Examples

```console
# Remove the directory part
$ basename /usr/bin/sort
sort

# Remove a suffix as well
$ basename include/stdio.h .h
stdio

# Several names at once
$ basename -a any/str1 any/str2
str1
str2

# Same with -s, which also implies -a
$ basename -s .tar.gz /tmp/a.tar.gz /tmp/b.tar.gz
a
b
```

## Differences from GNU

None known.

# true

Everything not listed here is meant to work as in GNU `true`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `true` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/True_and_false_(commands)). For usage see
[the manual page](https://man7.org/linux/man-pages/man1/true.1.html) installed
on your system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#true-invocation).

## Examples

```console
# It only succeeds
$ true; echo $?
0

# Use it in a condition
$ true && echo ok
ok
```

## Differences from GNU

None known.

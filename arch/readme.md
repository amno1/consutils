# arch

Everything not listed here is meant to work as in GNU `arch`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For usage of the `arch` command see [the manual
page](https://man7.org/linux/man-pages/man1/arch.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#arch-invocation).

## Examples

```console
# Print the machine hardware name
$ arch
x86_64

# It is the same as uname -m
$ [ "$(arch)" = "$(uname -m)" ] && echo same
same
```

## Differences from GNU

None known.

## About

A GNU `arch` clone for SBCL: prints the machine architecture (`uname -m`).
Checked against `uname -m` and GNU `arch` semantics by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/arch
```

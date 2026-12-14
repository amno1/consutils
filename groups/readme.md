# groups

Everything not listed here is meant to work as in GNU `groups`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For usage of the `groups` command see [the manual
page](https://man7.org/linux/man-pages/man1/groups.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#groups-invocation).

## Examples

```console
# The groups of a user
$ groups root
root : root

# The groups of the current user
$ groups
```

## Differences from GNU

None known.

## About

A GNU `groups` clone for SBCL: prints group memberships for the current process or for each
specified `USERNAME`. Checked against GNU `groups` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/groups
```

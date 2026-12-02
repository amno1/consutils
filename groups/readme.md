# groups

Everything not listed here is meant to work as in GNU `groups`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `groups` clone for SBCL: prints group memberships for the current process or for each
specified `USERNAME`. Checked against GNU `groups` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/groups
```

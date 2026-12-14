# hostid

Everything not listed here is meant to work as in GNU `hostid`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For usage of the `hostid` command see [the manual
page](https://man7.org/linux/man-pages/man1/hostid.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#hostid-invocation).

## Examples

```console
# The numeric identifier of this host
$ hostid
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:hostid 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The identifier of this host
(sh:hostid)
```

## Differences from GNU

None known.

## About

A GNU `hostid` clone for SBCL: prints the 32-bit numeric identifier for the current host
in 8-digit lowercase hexadecimal (`gethostid(3)` masked to `0xffffffff`). Checked against
GNU `hostid` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/hostid
```

# timeout

Everything not listed here is meant to work as in GNU `timeout`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For usage of the `timeout` command see [the manual
page](https://man7.org/linux/man-pages/man1/timeout.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#timeout-invocation).

## Examples

```console
# Stop a command that runs too long: the status is 124
$ timeout 1 sleep 5; echo $?
124

# A command that finishes in time keeps its own status
$ timeout 5 sh -c 'exit 3'; echo $?
3

# Send a signal first, kill later
$ timeout -k 2 10 ./job
```

## Differences from GNU

None known.

## About

Common Lisp (`SBCL`) implementation of GNU coreutils `timeout`.

## Build

```sh
make
```

## Test

```sh
sh tests/test-gnu.sh ../bin/timeout
```

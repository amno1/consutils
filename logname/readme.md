# logname

Everything not listed here is meant to work as in GNU `logname`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `logname` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Logname). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/logname.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#logname-invocation).

## Examples

```console
# The name the user logged in with
$ logname
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:logname 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The name the user logged in with
(sh:logname)
```

## Differences from GNU

None known.

## About

A GNU `logname` clone for SBCL: print the user's login name, as `getlogin(3)` reports it. POSIX requires
getlogin and forbids falling back to `$LOGNAME`, `$USER` or the user database, so there is no fallback: without a login
name the program says `logname: no login name` and exits 1. `getlogin` is called through `sb-alien`.

```
make
sh tests/test-gnu.sh ../bin/logname
```

Checked against GNU logname 9.12 by `tests/test-gnu.sh` (stdout, stderr and exit status for about 50
command lines, run with stdin from `/dev/null`, in a new session, on a pseudo-terminal through `script(1)`, with
standard output closed and full; a fake `logname` fails most of them). The structure is the one of the other
utilities: `packages.cl`, `common.cl`, `api.cl` (`login-name`), `cli-options.cl`, `driver.cl`, `main.cl`.

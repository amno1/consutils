# uptime

Everything not listed here is meant to work as in GNU `uptime`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `uptime` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Uptime). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/uptime.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#uptime-invocation).

## Examples

```console
# How long the system has been up
$ uptime

# In words, or the time it started
$ uptime -p; uptime -s
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:uptime 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; How long the system has been up
(sh:uptime)
```

## Differences from GNU

None known, but GNU `uptime` was not available to compare with: the `uptime`
installed here is from procps.

## About

Uses the shared utmp parser in `common/src/utmp.cl`. New pieces: `getloadavg`
alien wrapper, uptime arithmetic, and the specific output format.

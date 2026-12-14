# date

Everything not listed here is meant to work as in GNU `date`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `date` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Date_(Unix_command)). For usage see [the
manual page](https://man7.org/linux/man-pages/man1/date.1.html) installed on
your system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#date-invocation).

## Differences from GNU

None known. The parser for date strings is our own, so unusual strings are the
likeliest place for one.

## About

A GNU `date` clone for SBCL: displays or sets the system date and time. Checked against GNU `date` 9.12
by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/date
```

Structure follows the other utilities: `packages.cl`, `common.cl` (libc bindings for `clock_gettime`,
`clock_getres`, `clock_settime`, `stat`, `localtime_r`, `mktime`, `timegm`, `tzset`, `strftime`,
`setlocale`, `nl_langinfo`, `write`), `api.cl` (GNU `nstrftime`-compatible formatting, POSIX
`MMDDhhmm[[CC]YY][.ss]` parsing, and `parse-datetime`), `cli-options.cl`, `driver.cl`, `main.cl`.

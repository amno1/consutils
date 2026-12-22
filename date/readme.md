# date

## About

A GNU `date` clone for SBCL: displays or sets the system date and time. Checked against GNU `date` 9.12
by `tests/test-gnu.sh`.

Structure follows the other utilities: `packages.cl`, `common.cl` (libc bindings for `clock_gettime`,
`clock_getres`, `clock_settime`, `stat`, `localtime_r`, `mktime`, `timegm`, `tzset`, `strftime`,
`setlocale`, `nl_langinfo`, `write`), `api.cl` (GNU `nstrftime`-compatible formatting, POSIX
`MMDDhhmm[[CC]YY][.ss]` parsing, and `parse-datetime`), `cli-options.cl`, `driver.cl`, `main.cl`.

For general information about the `date` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Date_(Unix_command)). For usage see [the
manual page](https://man7.org/linux/man-pages/man1/date.1.html) installed on
your system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#date-invocation).

## Differences from GNU

None known. The parser for date strings is our own, so unusual strings are the
likeliest place for one.

Everything not listed here is meant to work as in GNU `date`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# The Unix epoch
$ date -u -d @0 '+%F %T'
1970-01-01 00:00:00

# A time stamp in seconds
$ date -u -d @1700000000 '+%Y-%m-%d %H:%M:%S'
2023-11-14 22:13:20

# Seconds since the epoch
$ date -u -d '2026-12-14 15:30' +%s
1797262200

# Day of the week
$ date -u -d 2026-12-25 +%A
Friday

# The current date, formatted
$ date +%F
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:date 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The Unix epoch
(sh:date :date "@0" :utc t :format "%F %T")
;; prints: 1970-01-01 00:00:00
;; => "1970-01-01 00:00:00"

;; A time stamp
(sh:date :date "@1700000000" :utc t :format "%Y-%m-%d %H:%M:%S")
;; prints: 2023-11-14 22:13:20
;; => "2023-11-14 22:13:20"

;; Day of the week
(sh:date :date "2026-12-25" :utc t :format "%A")
;; prints: Friday
;; => "Friday"

;; In ISO 8601 form
(sh:date :date "2026-12-25 10:00" :utc t :iso-8601 "seconds")
;; prints: 2026-12-25T10:00:00+00:00
;; => "2026-12-25T10:00:00+00:00"

;; The current date
(sh:date :format "%F")
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

`make` builds `../bin/date`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `date`.

```sh
make -C .. test-date
# or directly:
sh tests/test-gnu.sh ../bin/date
```

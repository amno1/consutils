# printenv

## About

A clone of GNU `printenv` written in Common Lisp for SBCL: print the
environment, or the values of named variables, optionally NUL-terminated
(`-0`/`--null`) and quoted (`--quoting-style=WORD`, and by default on a
terminal).

For usage of the `printenv` command see [the manual
page](https://man7.org/linux/man-pages/man1/printenv.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#printenv-invocation).

## Differences from GNU

- `locale` and `clocale` quoting use ‘…’ in any UTF-8 locale; marks that GNU
  takes from a translation, such as ”…” in Swedish, are not reproduced.

Everything not listed here is meant to work as in GNU `printenv`; anything else
that differs is a bug. As in all programs here, `--help` ends with this
project's bug address, `--version` names this port, and messages are in English
and quote with `'…'` in every locale; some show non-ASCII text as escapes such
as `'\303\251'`.

## Examples

```console
# The value of one variable
$ FOO=bar printenv FOO
bar

# Several variables
$ FOO=1 BAR=2 printenv FOO BAR
1
2

# A variable that is not set gives status 1
$ printenv NO_SUCH_VARIABLE; echo $?
1
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:printenv 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The value of a variable
(sh:printenv :variables "A" :environment '("A=1" "B=2"))
;; prints: 1
;; => "1"

;; Several variables
(sh:printenv :variables '("A" "B") :environment '("A=1" "B=2"))
;; prints:
;;   1
;;   2
;; => (("A" . "1") ("B" . "2"))

;; A variable that is not set
(sh:printenv :variables "C" :environment '("A=1"))
;; => NIL

;; The real environment
(sh:printenv :variables "HOME")
```

## Quoting

The styles are written after gnulib's quotearg. No coreutils release has
`--quoting-style` yet, so the test compares the quoting with a GNU `printenv`
built from the coreutils sources (`$GNU_PRINTENV`, else
`~/repos/coreutils/src/printenv`) in every style: 47 awkward names (spaces,
quotes, controls, non-ASCII, shell metacharacters, leading `~` and `#`) in the C
locale and in a UTF-8 locale, apart from `locale` and `clocale` outside C.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/printenv`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `printenv`.

```sh
make -C .. test-printenv
# or directly:
sh tests/test-gnu.sh ../bin/printenv
```

The checks cover lookup, options and quoting, also on a pseudo-terminal through
`script(1)`.

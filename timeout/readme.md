# timeout

## About

A clone of GNU `timeout` written in Common Lisp for SBCL.

For usage of the `timeout` command see [the manual
page](https://man7.org/linux/man-pages/man1/timeout.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#timeout-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `timeout`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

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

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:timeout 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Stop a command that runs too long: the status is 124
(sh:timeout 1 '("sleep" "5"))
;; => 124

;; Keep the command's own status
(sh:timeout 5 '("sh" "-c" "exit 3"))
;; => 3

;; Keep the status of the signal
(sh:timeout 1 '("sleep" "5") :preserve-status t)
;; => 143
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/timeout`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output and exit status with GNU `timeout`.

```sh
make -C .. test-timeout
# or directly:
sh tests/test-gnu.sh ../bin/timeout
```

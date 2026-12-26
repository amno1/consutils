# runcon

## About

A clone of GNU `runcon` written in Common Lisp for SBCL: runs a command in a
modified SELinux security context, or prints the current process context when
invoked with no command.

For usage of the `runcon` command see [the manual
page](https://man7.org/linux/man-pages/man1/runcon.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#runcon-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `runcon`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Run a command in a SELinux context
$ runcon -t user_t id -Z
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:runcon 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Print the current SELinux context
(sh:runcon)

;; Run a command in another context
(sh:runcon :type "user_t" :command '("id" "-Z"))
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/runcon`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `runcon`.

```sh
make -C .. test-runcon
# or directly:
sh tests/test-gnu.sh ../bin/runcon
```

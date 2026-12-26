# pinky

## About

A clone of GNU `pinky` written in Common Lisp for SBCL: lightweight
`finger`-style user information in short (`/var/run/utmp` session table) and
long (`-l` passwd / `.project` / `.plan`) formats.

For usage of the `pinky` command see [the manual
page](https://man7.org/linux/man-pages/man1/pinky.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#pinky-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `pinky`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# A short list of who is logged in
$ pinky

# Information about one user, in the long format
$ pinky -l root
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:pinky 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; A short list of who is logged in
(sh:pinky)

;; One user, in the long format
(sh:pinky :users '("root") :long t)
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/pinky`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `pinky`.

```sh
make -C .. test-pinky
# or directly:
sh tests/test-gnu.sh ../bin/pinky
```

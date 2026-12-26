# nproc

## About

A clone of GNU `nproc` written in Common Lisp for SBCL: the number of
processing units available to the process (`--all` for the installed ones,
`--ignore=N` to leave some out).

For usage of the `nproc` command see [the manual
page](https://man7.org/linux/man-pages/man1/nproc.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#nproc-invocation).

## Differences from GNU

- Linux only: gnulib's fallbacks for other systems are not ported.

Everything not listed here is meant to work as in GNU `nproc`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# The processors available to the program
$ nproc

# All installed, or all but one
$ nproc --all; nproc --ignore=1
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:nproc 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The processors available
(sh:nproc)

;; All installed, or all but one
(sh:nproc :all t)
(sh:nproc :ignore 1)
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/nproc`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `nproc`.

```sh
make -C .. test-nproc
# or directly:
sh tests/test-gnu.sh ../bin/nproc
```

The checks compare stdout, stderr and exit status over `OMP_NUM_THREADS` and
`OMP_THREAD_LIMIT` variants, option lists, CPU affinity masks (`taskset`) and
cgroup CPU quotas (`systemd-run`).

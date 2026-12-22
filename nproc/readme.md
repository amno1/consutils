# nproc

Everything not listed here is meant to work as in GNU `nproc`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For usage of the `nproc` command see [the manual
page](https://man7.org/linux/man-pages/man1/nproc.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#nproc-invocation).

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

## Differences from GNU

- Linux only: gnulib's fallbacks for other systems are not ported.

## About

A GNU `nproc` clone for SBCL: the number of processing units available to the process (`--all` for the installed ones,
`--ignore=N` to leave some out). Checked against GNU nproc 9.12 by `tests/test-gnu.py`: 971 comparisons of stdout, stderr
and exit status over 24 environment variants (`OMP_NUM_THREADS`, `OMP_THREAD_LIMIT`), 35 option lists, CPU affinity masks
(`taskset`) and cgroup CPU quotas (transient `systemd-run --user` scopes with `CPUQuota=`). A fake `nproc` fails 959 of them.

```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

`make` builds `../bin/nproc`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `nproc`.

```sh
make -C .. test-nproc
# or directly:
sh tests/test-gnu.sh ../bin/nproc
```

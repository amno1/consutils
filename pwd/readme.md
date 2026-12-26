# pwd

## About

A clone of GNU `pwd` written in Common Lisp for SBCL.

For general information about the `pwd` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Pwd). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/pwd.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#pwd-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `pwd`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# The current directory
$ cd /usr && pwd
/usr

# Physical, with every symbolic link resolved
$ cd /usr/lib && pwd -P
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:pwd 'function)` lists
them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The current directory
(sh:pwd)

;; With symbolic links resolved
(sh:pwd :physical t)
```

## Implementation notes

find_dir_entry in the C version uses dirfd() / fchdir() to atomically switch the
cwd to the open directory handle. SBCL's sb-posix exposes neither, so the CL
port does chdir("..") after opendir(".."). This introduces a small window where
the parent directory could be renamed between the two calls — a case that even
the C fallback path (when dirfd is unavailable) has. In practice on Linux this
is unobservable.

xgetcwd vs sb-posix:getcwd — gnulib's xgetcwd already attempts a deleted-cwd
recovery internally. The CL port uses sb-posix:getcwd directly, so its failure
routes immediately to robust-getcwd. The result for a deleted cwd is the same
diagnostic either way (couldn't find directory entry … with matching i-node),
matching what the C program prints when xgetcwd's internal fallback also fails.

robust-getcwd has a side effect: it chdir's to / (mirroring pwd.c, which also
leaves the process at / after the walk). Library callers that need to preserve
cwd should chdir to the original location beforehand; there's no way to restore
it after getcwd(2) has already failed.

sb-posix:dirent-ino returns 0 on platforms without d_ino; %safe-dirent-ino also
wraps it in a handler-case so a missing accessor degrades to lstat-based
comparison rather than signalling.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/pwd`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`pwd` does not have a standalone `tests/test-gnu.sh` script yet; run the
repository test suite (`make -C .. test`) to exercise the `:shellutils` tests
and bundle smoke checks.

```sh
make -C .. test
```

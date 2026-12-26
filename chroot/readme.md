# chroot

## About

A clone of GNU `chroot` written in Common Lisp for SBCL: runs a command (or
`"$SHELL" -i`, defaulting to `"/bin/sh -i"`) with the root directory set to
`NEWROOT`. Checked against GNU `chroot` 9.12 by `tests/test-gnu.sh`.

For general information about the `chroot` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Chroot). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/chroot.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#chroot-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `chroot`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Run a shell with /srv/jail as its root (needs root)
$ sudo chroot /srv/jail /bin/sh

# Run one command, as another user and group
$ sudo chroot --userspec=nobody:nogroup /srv/jail /usr/bin/id
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:chroot 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Run a shell with /srv/jail as its root (needs root)
(sh:chroot "/srv/jail" :command '("/bin/sh"))

;; As another user and group
(sh:chroot "/srv/jail" :command '("/usr/bin/id") :userspec "nobody:nogroup")
```

## Implementation details

Structure follows the other utilities: `packages.cl`, `common.cl` (libc
bindings for `canonicalize_file_name`, `getgrouplist`, `setgroups`, `execvp`,
exit codes), `api.cl` (`is-root-p`, `parse-user-spec`,
`parse-additional-groups`, `apply-setgroups`, `exec-command`),
`cli-options.cl`, `driver.cl`, `main.cl`.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

`make` builds `../bin/chroot`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `chroot`.

```sh
make -C .. test-chroot
# or directly:
sh tests/test-gnu.sh ../bin/chroot
```

# chroot

Everything not listed here is meant to work as in GNU `chroot`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `chroot` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Chroot). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/chroot.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#chroot-invocation).

## Differences from GNU

None known.

## About

A GNU `chroot` clone for SBCL: runs a command (or `"$SHELL" -i`, defaulting to `"/bin/sh -i"`) with
the root directory set to `NEWROOT`. Checked against GNU `chroot` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/chroot
```

Structure follows the other utilities: `packages.cl`, `common.cl` (libc bindings for `canonicalize_file_name`,
`getgrouplist`, `setgroups`, `execvp`, exit codes), `api.cl` (`is-root-p`, `parse-user-spec`,
`parse-additional-groups`, `apply-setgroups`, `exec-command`), `cli-options.cl`, `driver.cl`, `main.cl`.

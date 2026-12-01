# id

Everything not listed here is meant to work as in GNU `id`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

- The SELinux/SMACK context is not implemented: `-Z` prints GNU's refusal and
  there is no `context=` suffix, even on kernels that have those modules.

## About

A GNU `id` clone for SBCL: user and group ids and names of the current process or of the named users, with
`-u -g -G -n -r -z` (and `-a` ignored; `-Z` declines as GNU does on a kernel without SELinux). Checked against
GNU id 9.12 by `tests/test-gnu.py`: 1238 comparisons of stdout, stderr and exit status over every option
combination, 22 user operands (names, numbers, unknown, empty, `+0`, `user:group`), several operands in one
call, permuted arguments, and the same inside user namespaces (`unshare -r` and `unshare -U`; `setpriv --groups` is not permitted there, so supplementary groups beyond
the user's own are only compared for the normal user) where the ids differ from the usual ones. A fake `id` fails nearly all of them.

```
make
sh tests/test-gnu.sh ../bin/id
```

Structure follows the other utilities: `packages.cl`, `common.cl` (the libc calls sb-posix lacks: `getgroups`,
`getgrouplist`), `api.cl` (names, user operands, group lists), `cli-options.cl`, `driver.cl` (`print_stuff` and friends),
`main.cl`. The user and group databases are read with `sb-posix:getpwnam/getpwuid/getgrgid`.

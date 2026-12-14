# users

Everything not listed here is meant to work as in GNU `users`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For usage of the `users` command see [the manual
page](https://man7.org/linux/man-pages/man1/users.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#users-invocation).

## Examples

```console
# The users who are logged in
$ users
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:users 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The users who are logged in
(sh:users)
```

## Differences from GNU

None known.

## About

Uses the shared utmp parser in `common/src/utmp.cl`.

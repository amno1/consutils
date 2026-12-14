# false

Everything not listed here is meant to work as in GNU `false`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `false` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/True_and_false_(commands)). For usage see
[the manual page](https://man7.org/linux/man-pages/man1/false.1.html) installed
on your system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#false-invocation).

## Examples

```console
# It only fails
$ false; echo $?
1

# Use it in a condition
$ false || echo failed
failed
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:false 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; It only fails
(sh:false)
;; => NIL
```

## Differences from GNU

None known.

## About

A GNU `false` clone for SBCL: exits with status 1, ignoring all arguments except a sole
`--help` or `--version` (both of which also exit with status 1). Checked against GNU `false` 9.12
by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/false
```

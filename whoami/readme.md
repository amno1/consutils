# whoami

Everything not listed here is meant to work as in GNU `whoami`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `whoami` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Whoami). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/whoami.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#whoami-invocation).

## Examples

```console
# The name of the effective user
$ whoami
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:whoami 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The name of the effective user
(sh:whoami)
```

## Differences from GNU

None known.

## About

Structure: pure logic in `api.cl`, driver in `driver.cl`, CLI parser in `cli-options.cl`, entry point in `main.cl`.

`sb-posix` doesn't expose `geteuid` or `getpwuid`, so those go through small alien declarations in `api.cl`.

# head

## About

A clone of GNU `head` written in Common Lisp for SBCL.

For general information about the `head` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Head_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/head.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#head-invocation).

## Differences from GNU

- When `head -n -N` on a file has nothing to print, because the file has no more
  than N lines, GNU `head` still leaves the file partly read. Here nothing is
  taken from it.
- When a short output cannot be written, GNU `head` says `write error`. Here the
  message is always `error writing 'standard output'`.

Everything not listed here is meant to work as in GNU `head`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale.

## Use from the REPL

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; The first two lines of a file
(sh:head "file.txt" :lines 2)

;; All but the last 100 bytes
(sh:head "file.txt" :bytes -100)
```

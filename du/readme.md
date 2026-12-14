# du

Everything not listed here is meant to work as in GNU `du`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `du` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Du_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/du.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#du-invocation).

## Examples

```console
# Size in bytes of a file
$ mkdir -p d/sub; head -c 10000 /dev/zero > d/sub/f; du -b d/sub/f
10000	d/sub/f

# Human readable, by the size of the contents
$ du -h --apparent-size d/sub/f
9.8K	d/sub/f

# A total for a whole directory
$ du -sh d
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:du 'function)` lists
them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Make a file
(sh:tee '("a.txt") :input (make-string 10000 :initial-element #\x) :stream nil)

;; Its size in bytes
(sh:du :files '("a.txt") :apparent-size t :bytes t)
;; prints: 10000	a.txt
;; => 0

;; Human readable
(sh:du :files '("a.txt") :apparent-size t :human-readable t)
;; prints: 9.8K	a.txt
;; => 0
```

## Differences from GNU

None known.

## About

A GNU `du` clone for SBCL: summarizes device or apparent disk usage recursively for directories
and files. Checked against GNU `du` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/du
```

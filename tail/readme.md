# tail

## About

A clone of GNU `tail` written in Common Lisp for SBCL.

For general information about the `tail` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Tail_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/tail.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#tail-invocation).

## Differences from GNU

- When a short output cannot be written, GNU `tail` says `write error`. Our
  message is `error writing 'standard output'`.

Everything else not listed here is meant to work as in GNU `tail`; anything else
that differs is a bug. As in all programs here, `--help` ends with this
project's bug address, `--version` names this port, and messages are in English
and quote with `'…'` in every locale.

## Use from Lisp

The package `tail` has two functions, `tail` and `tail-string`, so it can be
`:use`d.  It loads without the command line parser.

```lisp
(asdf:load-asd #p"/path/to/consutils/tail/tail.asd")
(asdf:load-system :tail/api)
(use-package :tail)

;; The last two lines of a file
(tail "file.txt" :lines 2)

;; Everything from the fifth line on
(tail "file.txt" :lines 5 :from-start t)

;; The last line of a string
(tail-string (format nil "a~%b~%") :lines 1)
```

`shellutils` exports the same two functions.  Neither follows files; only the
program has `-f` and `-F`.

## Implementation details

The end of a file that can be read backwards is found by reading it from the
end. A pipe is read forwards, and only its newest lines or bytes are kept. Both
come from `conslib/lastn`, which `head` uses for `-n -N`.

With `-f` or `-F` the files are watched with inotify where that works, through
the `sb-notify` library, and are polled otherwise, under the same conditions as
in GNU `tail`.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib`, `cons-re`,
`character-classes` and `sb-notify` cloned next to the `consutils` repository.

## Building

```sh
make
```

Run in `tail/`, this builds `../bin/tail`, a self-contained executable. The
build script uses the `sbcl-512` fork when present, and stock SBCL otherwise;
`make LISP=/path/to/sbcl` picks another SBCL. Run `make clean` to remove what
was built.

From the repository root, `make build-tail` builds it and `make test-tail`
builds it and runs its tests.

## Tests

`tests/test-gnu.sh` runs both programs on the same command lines and compares
their output, diagnostics and exit status. It also changes files while both
follow them, once by polling and once with inotify. It needs GNU `tail` in
`/usr/bin` and takes about two minutes.

```sh
sh tail/tests/test-gnu.sh bin/tail
```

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

## Implementation details

Lines are found with the SIMD kernels of `cons-re`, which use AVX-512 or AVX2
where the processor has them.

- The first N lines: each block that is read is searched for the Nth delimiter.
  A file is then left just after the last line that was printed.
- The first N bytes are copied with `splice` or `copy_file_range` where the
  descriptors allow it. No more than N bytes are taken from a pipe.
- All but the last N of a file: the file is read backwards to find where the
  last N lines begin, and what comes before is copied.
- All but the last N of a pipe: the newest data is held in memory, and what
  cannot be among the last N is printed as soon as it is read.

The last two, and the parsing of sizes such as `5K`, are in `conslib`, where
`tail` can use them too.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib`, `cons-re` and
`character-classes` cloned next to the `consutils` repository.

## Building

```sh
make
```

It builds `../bin/head`, a self-contained executable. The build script uses the
`sbcl-512` fork when present, and stock SBCL otherwise;
`make LISP=/path/to/sbcl` picks another SBCL. Run `make clean` to remove what
was built.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, exit status and what is left
of standard input with GNU `head`.

```sh
make -C .. test-head
```

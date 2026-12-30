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
  than N lines, GNU `head` still leaves the file partly read. We don't.
- When a short output cannot be written, GNU `head` says `write error`. Our
  message is `error writing 'standard output'`.

Everything else not listed here is meant to work as in GNU `head`; anything else
that differs is a bug. As in all programs here, `--help` ends with this
project's bug address, `--version` names this port, and messages are in English
and quote with `'…'` in every locale.

## Use from Lisp

The package `head` has two functions, `head` and `head-string`, so it can be
`:use`d.  It loads without the command line parser.

```lisp
(asdf:load-asd #p"/path/to/consutils/head/head.asd")
(asdf:load-system :head/api)
(use-package :head)

;; The first two lines of a file
(head "file.txt" :lines 2)

;; All but the last 100 bytes
(head "file.txt" :bytes -100)

;; The first line of a string
(head-string (format nil "a~%b~%") :lines 1)
```

`shellutils` exports the same two functions.

## Implementation details

Lines are found with the SIMD kernels of `cons-re`, which use AVX-512 or AVX2
when AVX2 or AVX-512 are available on the CPU. OBS: AVX-512 only work with
`[sbcl-512](https://github.com/amno1/sbcl)` fork of SBCL.

- The first N lines: each block that is read is searched for the Nth delimiter.
  A file is then left just after the last line that was printed.
- The first N bytes are copied with `splice` or `copy_file_range` where the
  descriptors allow it. No more than N bytes are taken from a pipe.
- All but the last N of a file: the file is read backwards to find where the
  last N lines begin, and the part before is copied.
- All but the last N of a pipe: the newest data is held in memory, and what
  cannot be among the last N is printed as soon as it is read.

The last two, and the parsing of sizes such as `5K`, are in `conslib`, so the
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

## Benchmarks

[`tests/bench/benchmark.cl`](tests/bench/benchmark.cl) times `head` against GNU
`head` on 256 MiB of text, about 4.6 million lines, with the input read as a
file or through a pipe, and the output sent to `/dev/null`, to a file or into
a pipe.
Run it with `make -C .. bench-head`.

These are median times in ms of 11 runs, with GNU coreutils 9.12 on an AMD Ryzen
AI 9 365.  The files are on a `tmpfs`, so no disk is involved.

| Case, GNU / ours in ms | to `/dev/null` | to a file | to a pipe |
|---|---|---|---|
| 10 lines, file | 4.0 / 9.6 | 4.1 / 9.6 | 4.0 / 9.5 |
| 10 lines, pipe | 4.1 / 9.4 | 4.4 / 9.5 | 4.1 / 9.5 |
| `-n 4000000`, file | 263.9 / 28.6 | 337.9 / 91.1 | 314.3 / 62.8 |
| `-n 4000000`, pipe | 281.0 / 28.9 | 353.8 / 92.6 | 333.5 / 68.3 |
| `-n -10`, file | 36.5 / 17.1 | 122.3 / 102.7 | 87.4 / 21.3 |
| `-n -10`, pipe | 99.4 / 38.0 | 182.1 / 117.7 | 152.6 / 78.6 |
| `-c 200M`, file | 29.1 / 14.9 | 98.1 / 85.5 | 73.2 / 16.7 |
| `-c 200M`, pipe | 34.2 / 15.9 | 105.6 / 78.7 | 84.2 / 26.8 |
| `-c -10`, file | 36.3 / 17.1 | 122.3 / 104.3 | 87.5 / 19.0 |
| `-c -10`, pipe | 46.2 / 29.4 | 139.6 / 111.4 | 108.5 / 71.6 |

Printing a few lines takes longer here because the program takes a few ms to
start.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, exit status and what is left
of standard input with GNU `head`.

```sh
make -C .. test-head
```

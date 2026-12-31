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
(asdf:load-system :head)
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

[`tests/bench/3x3.lisp`](tests/bench/3x3.lisp) times `head` against GNU `head`
on 64 MiB of text, about 1.4 million lines, with the input read as a file or
through a pipe, and the output sent to `/dev/null`, to a file or into a pipe.
Run it with `make -C .. bench-head`, which writes
[`tests/bench/3x3-result.txt`](tests/bench/3x3-result.txt).

Each case is run in 3 sets of 3 runs, and the median of the set bests is
reported.  These are in ms, with GNU coreutils 9.12 on an AMD Ryzen AI 9 365,
on battery and limited to 2.0 GHz.

| Case, GNU / ours in ms = ratio | to `/dev/null` | to a file | to a pipe |
|---|---|---|---|
| 10 lines, file | 4.5 / 5.1 = 0.88x | 4.6 / 5.2 = 0.88x | 5.0 / 5.4 = 0.94x |
| 10 lines, pipe | 5.0 / 5.3 = 0.96x | 5.2 / 5.7 = 0.91x | 5.5 / 6.0 = 0.91x |
| `-n 1000000`, file | 58.0 / 12.5 = 4.63x | 97.4 / 33.7 = 2.89x | 79.2 / 26.1 = 3.04x |
| `-n 1000000`, pipe | 55.8 / 10.6 = 5.27x | 86.5 / 30.7 = 2.82x | 68.0 / 19.9 = 3.42x |
| `-n -10`, file | 14.0 / 5.5 = 2.54x | 75.2 / 43.5 = 1.73x | 35.2 / 10.4 = 3.38x |
| `-n -10`, pipe | 33.0 / 15.6 = 2.11x | 82.4 / 50.5 = 1.63x | 55.2 / 29.3 = 1.89x |
| `-c 50M`, file | 14.1 / 6.3 = 2.24x | 60.4 / 35.9 = 1.68x | 29.6 / 9.4 = 3.16x |
| `-c 50M`, pipe | 15.3 / 6.4 = 2.40x | 54.6 / 32.8 = 1.66x | 30.6 / 10.2 = 3.02x |
| `-c -10`, file | 15.9 / 6.8 = 2.33x | 74.8 / 44.1 = 1.70x | 36.4 / 11.1 = 3.29x |
| `-c -10`, pipe | 19.3 / 13.5 = 1.43x | 74.6 / 48.8 = 1.53x | 39.8 / 27.9 = 1.43x |
| geomean ratio | 2.14x | 1.63x | 2.19x |

Each time includes the shell and `taskset` that start the program, about 4 to
5 ms.  Printing 10 lines takes a little longer here, since the program takes
longer to start.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, exit status and what is left
of standard input with GNU `head`.

```sh
make -C .. test-head
```

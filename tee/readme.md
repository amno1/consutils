# tee

Everything not listed here is meant to work as in GNU `tee`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `tee` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Tee_(command)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/tee.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#tee-invocation).

## Examples

```console
# Write a copy to a file
$ echo hi | tee out.txt; cat out.txt
hi
hi

# Append
$ echo more | tee -a out.txt; cat out.txt
more
hi
more

# Several files
$ echo x | tee a b > /dev/null; cat a b
x
x
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:tee 'function)` lists
them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Write a copy to a file
(sh:tee '("out.txt") :input (format nil "hi~%"))
;; prints: hi
;; => T

;; Append
(sh:tee '("out.txt") :input (format nil "more~%") :append t)
;; prints: more
;; => T

;; Several files, and no output to the stream
(sh:tee '("a" "b") :input "x" :stream nil)
;; => T
```

## Differences from GNU

- An option GNU `tee` does not have: `--method=auto|splice|read-write` chooses the
  copy loop.

## About

A GNU `tee` clone for SBCL. Copying runs without touching the data in user space
(`splice` and `tee(2)`), with a read/write loop as the fallback. Output, files
written, diagnostics and exit status are checked against GNU tee 9.12 by
`tests/test-gnu.sh` (412 checks; run against a deliberately broken tee it fails
375 of them).

Structure follows the other utilities here: `packages.cl`, `common.cl` (system
calls, `poll`, name quoting), `api.cl` (the `--output-error` policy), `copy.cl`
(the two copy loops), `cli-options.cl`, `driver.cl`, `main.cl`.

```
make            # builds ../bin/tee with ~/repos/sbcl-512 if present, else sbcl
sh tests/test-gnu.sh ../bin/tee
```

## How it copies (`copy.cl`)

GNU tee reads 8 KiB with `read` and `write`s it to every output. The splice loop
does, per round:

```
splice  stdin          -> main pipe          (up to 1 MiB)
tee(2)  main pipe      -> pipe of file K     (for each file)
splice  main pipe      -> standard output
splice  pipe of file K -> file K             (for each file)
```

Only page references move. stdin can be a pipe or a regular file; where `splice`
cannot read it (a terminal) the program starts with the read/write loop instead,
before anything has been consumed.

Some of the ideas from
[InstantTee](https://github.com/ArniDagur/InstantTee) are used. The differences from GNU tee:

- It does not check how much a splice moved. If standard output takes less than
  was read, the rest stays in the main pipe and the next `tee()` duplicates
  stale bytes into the files. Here every call is looped until its bytes are
  done.
- Its pipes stay at 64 KiB; these are enlarged to 1 MiB, which gives a third of
  the system calls.
- It drains the files one after the other; here each file has a thread after the
  first few megabytes.
- It exits on any error. Here an output that rejects `splice` (a terminal, a
  file in an odd state) falls back to `read`/`write` for that output alone and
  no data is lost; a failing output is dropped as in tee.c.
- Files are opened `O_WRONLY` with real `O_APPEND` and `O_TRUNC`, not read+write
  with a tracked offset.

### Threads

The drains of one round (pipe to file) are independent of each other and of the
one into standard output, and writing into the page cache is a copy that scales
across cores (two 1 GiB writes: 505 ms one after the other, 281 ms in
parallel). So once the stream has passed about 4 MiB (shorter ones are not worth
the thread start-up), every file output gets a thread. Per round the main thread
duplicates the data into each file's pipe, hands each thread its byte count,
drains standard output itself meanwhile, and waits for all of them before the
next round; that wait keeps the pipes from overflowing and the chunks in
order. A failure is recorded by the thread and dropped by the main thread at the
wait, so no state is shared except each output's own slot.

How much this helps depends on the file system. `TEE_NO_THREADS=1` turns the
threads off for comparison (`cat 1 GiB | tee o1 o2 | wc -c`, hyperfine):

| files on | GNU tee | this tee, no threads | this tee, threads |
|----------|--------:|---------------------:|------------------:|
| tmpfs    | 466 ms  | 429 ms               | 240 ms (1.9x GNU) |
| ext4     | 568 ms  | 550 ms               | 528 ms (1.1x GNU) |

On ext4 the threads gain only about 4%: buffered writes to disk-backed files are
limited by the file system and the dirty-page writeback, not by the copy. The
1.7x in the table below was measured on tmpfs (`/tmp`).

### System calls from Lisp

Calls go through `sb-alien` directly. A no-op alien call costs 2.7 ns, and a
1-byte `write` to `/dev/null` takes 54 ns from Lisp against 50 ns from C; with
transfers of 128 KiB to 1 MiB the marshaling is far below 0.01%.

## Measurements

1 GiB of text in the page cache, AMD Ryzen AI 9 365, hyperfine, 5 runs, mean
wall time. `cat file |` feeds the pipe. Output files are on tmpfs (`/tmp`); see
above for ext4.

| command                       | GNU tee |       this tee |              InstantTee |
|-------------------------------|--------:|---------------:|------------------------:|
| `cat f \| tee > /dev/null`    |   81 ms |   28 ms (2.9x) |                   28 ms |
| `cat f \| tee o1 > /dev/null` |  300 ms |  250 ms (1.2x) |                     n/a |
| `cat f \| tee o1 o2 \| wc -c` |  584 ms |  350 ms (1.7x) |    457 ms (earlier run) |
| `tee o1 > /dev/null < f`      |  278 ms | 268 ms (1.04x) | n/a (reads a pipe only) |

(The rows come from separate runs, so GNU's time varies a little from row to row.)

- With files the time is mostly the kernel writing into the page cache, which is
  why the threads matter and the copy loop alone did not. A regular file on
  stdin (last row) is a single stream into one file and gains little.
- About 7 ms of every run is the SBCL runtime starting (GNU tee starts in about
  1 ms).

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

`make` builds `../bin/tee`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `tee`.

```sh
make -C .. test-tee
# or directly:
sh tests/test-gnu.sh ../bin/tee
```

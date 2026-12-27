# cat

## About

A clone of  GNU `cat` for SBCL. 

For general information about the `cat` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Cat_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/cat.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#cat-invocation).

## Differences from GNU

Options that GNU `cat` does not have:

| Option                  | Meaning                                  |
|-------------------------|------------------------------------------|
| `--implementation=KIND` | `auto`, `generic`, `avx2` or `avx512`    |
| `--threads=N`           | workers for big files (default up to 4)  |
| `--chunk-size=BYTES`    | bytes per worker task (default 1 MiB)    |

Everything else not listed is meant to work as in GNU `cat`; anything else that
differs, but not mentioned is a bug. As in all programs here, `--help` ends with
this project's bug address, `--version` names this port, and messages are in
English and quote with `'…'` in every locale; some show non-ASCII text as
escapes such as `'\303\251'`.

## Examples

```console
# Join files
$ printf 'one\n' > a.txt; printf 'two\n' > b.txt; cat a.txt b.txt
one
two

# Number the lines
$ printf 'a\nb\n' | cat -n
     1	a
     2	b

# Squeeze runs of empty lines
$ printf 'a\n\n\nb\n' | cat -s
a

b

# Show tabs and line ends
$ printf 'a\tb\n' | cat -A
a^Ib$
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:cat 'function)` lists
them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Make two files
(sh:tee '("a.txt") :input (format nil "one~%") :stream nil)
(sh:tee '("b.txt") :input (format nil "two~%") :stream nil)

;; Join them
(sh:cat '("a.txt" "b.txt"))
;; prints:
;;   one
;;   two
;; => 0

;; Number the lines
(sh:cat '("a.txt" "b.txt") :number t)
;; prints:
;;        1	one
;;        2	two
;; => 0

;; Show line ends
(sh:cat '("a.txt") :show-ends t)
;; prints: one$
;; => 0
```

## Requirements

Linux on x86-64 and SBCL. The AVX2 and AVX-512 kernels are compiled in when the
SBCL builds the program on platform that has them (`:avx2` / `:avx512` in
`sb-impl:+internal-features+`). The CPU path is chosen at start-up (AVX512F+BW,
then AVX2); otherwise the portable kernel is used.  `CAT_NO_SIMD=1` at run time
also selects the portable one.

You will need `conslib` cloned next to the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/cat`.

The file is a self-contained executable of about 70 MB with the SBCL runtime
embedded and needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`make test` runs the kernel tests and then `tests/test-gnu.sh` (needs GNU
`cat`). You can also run `make -C .. test-cat` from this directory
(`CAT_TEST_MODE=quick|full`).

```sh
make                 # builds ../bin/cat with ~/repos/sbcl-512 if present, else sbcl
make test            # kernel tests, then tests/test-gnu.sh (needs GNU cat)
CAT_NO_SIMD=1 make   # portable build without the SIMD kernels
```

`make` only looks at file times, so use `make -B` when you switch between the
portable build and the normal one.

## Implementation details

Structure follows the other utilities here: `packages.cl`, `common.cl` (system
calls, line counter, name quoting), `kernels/format.cl` (the formatting
engine), `kernels/popcount.cl`, `api.cl` (in-memory entry point),
`stream.cl` (sequential formatting), `scheduler.cl` (parallel
formatting), `cli-options.cl`, `driver.cl` and `main.cl`. The plain copy and
the buffers are in `conslib/io`, where `head` uses the copy too.

Plain copying goes through the kernel (`copy_file_range`, `splice`); the
formatting options (`-n -b -s -E -T -v`, `-A -e -t`) run on an AVX-512 kernel
and, for big regular files, on several threads.

### Plain copy (`copy-plain.cl` in `conslib`)

No option, so the data only has to move. Between two regular files:
`copy_file_range`, and when that fails (`EXDEV` across file systems) `splice`
through a pipe of our own. From a regular file into a pipe: also through our own
pipe, as GNU cat does. From a pipe: `splice` directly. From a regular file to
anything else (`/dev/null`, a socket): `sendfile`, then our own pipe. Last comes
`read`/`write` through a 256 KiB buffer. Pipes are grown to 1 MiB, and a regular
input gets `posix_fadvise(SEQUENTIAL)`. Any failure hands over to the next
mechanism, and the `read`/`write` loop reports the real error.

### Formatting kernel (`kernels/format.cl`)

cat.c runs the state machine on every byte. Here a classifier looks at 64 bytes
at a time and returns a 64-bit mask with a bit for each byte that matters under
the chosen options: a newline, a control or high byte (`-v`), a TAB (`-T`), or
CR (`-E`). Runs of ordinary bytes between marked bytes are copied with one
unaligned 64-byte load and store; only marked bytes go through the state
machine, with a table lookup for the `^X`/`M-X` sequences. A block with no
marked byte costs a classify, a test and a copy. That is why `-T` and `-v` on
ordinary text are nearly free.

- AVX-512 classifier: a subtract and an unsigned compare for `-v` (`(b - 32) >=
  95` is "below 32 or at least 127"), one compare per other byte class, `kmov`
  to a general register, `tzcnt` to walk the bits.
- AVX2 classifier: two 32-byte halves per block, `movemask` for the bits, the
  unsigned compare as `max(t, 95) = t`; the same state machine.
- Portable classifier: the same mask by SWAR, eight bytes per step.
- Both are instantiated from one macro, so they cannot disagree about the state
  machine.
- The AVX-512 kernel is declared `unpin-nil` (the sbcl-512 extension), so `r12`
  is a general register inside it; it compiles with no calls and no consing.
- `tests/test-kernels.lisp` compares both kernels with a byte-at-a-time
  reference model for all 64 option combinations and a range of read sizes
  (`make test-kernels`).

### Threads (`scheduler.cl`)

For a regular file of at least 4 MiB (or any file of two chunks or more when
`--threads` is given) the file is cut into chunks and worker threads take them
in order. Each worker `pread`s its chunk, formats it into a private buffer and
writes it when it is that chunk's turn. Nothing waits for another chunk's
formatting:

- the state at the start of a chunk is a function of the three bytes before it
  (the worker reads them along with the chunk), so every chunk starts with the
  right `newlines`;
- a trailing CR looks at the first byte of the next chunk (also read along);
- for `-n`/`-b` the first line number of a chunk is the number of numbered lines
  before it. A worker first counts its own with a SIMD pass (`count-numbered`:
  newlines preceded by a newline, and non-newlines preceded by one), publishes
  the running total for the next chunk, and only then does the slower
  formatting.

The state at the end of the last chunk goes back into the sequential state, so
the next operand, or bytes appended to the file in the meantime, continue
seamlessly. `tests/test-gnu.sh` runs the whole option matrix with chunk sizes
down to one byte.

## Measurements

[`tools/bench-hyperfine.sh FILE`](tools/bench-hyperfine.sh) runs a benchmark.
The report from my machine is saved in
[`tools/bench-report.md`](tools/bench-report.md) (hyperfine, 7 runs per
command); `tools/bench.sh` is a quicker best-of-N with plain `date`. Test file:
1 GiB of text (`../wc/tests/plato1g.txt`) in the page cache, AMD Ryzen AI 9 365,
default settings (AVX-512 kernel, 4 threads). Mean wall time in ms, GNU / ours:

| mode  | to /dev/null      | to pipe (`wc -c`) | to file           |
|-------|-------------------|-------------------|-------------------|
| plain | 31 / 39 (0.80x)   | 67 / 85 (0.79x)   | 226 / 238 (0.95x) |
| `-n`  | 571 / 167 (3.41x) | 711 / 365 (1.95x) | 780 / 371 (2.10x) |
| `-A`  | 426 / 142 (3.00x) | 563 / 330 (1.71x) | 596 / 325 (1.83x) |
| `-s`  | 452 / 121 (3.73x) | 582 / 289 (2.01x) | 632 / 318 (1.99x) |
| `-E`  | 466 / 135 (3.46x) | 581 / 294 (1.98x) | 664 / 333 (1.99x) |
| `-T`  | 451 / 47 (9.54x)  | 591 / 225 (2.63x) | 638 / 229 (2.78x) |
| `-v`  | 420 / 55 (7.65x)  | 557 / 230 (2.42x) | 606 / 242 (2.51x) |

The kernels against each other, one thread, to /dev/null (speed-up over GNU in
parentheses):

| mode |    GNU |        generic |           avx2 |         avx512 |
|:-----|-------:|---------------:|---------------:|---------------:|
| -n   | 569 ms | 440 ms (1.29x) | 254 ms (2.24x) | 240 ms (2.37x) |
| -A   | 436 ms | 540 ms (0.81x) | 236 ms (1.85x) | 208 ms (2.10x) |
| -v   | 426 ms | 446 ms (0.96x) | 119 ms (3.59x) |  99 ms (4.29x) |


Plain copy is not faster than GNU. To a regular file it is within a few percent;
to a pipe (`| wc -c`) it takes 71 ms against 64 ms, and `cat small-file` takes 8
ms against 0.4 ms. About 8 ms of every run is the SBCL runtime mapping its 70 MB
core. Pipes of 512 KiB measured the same as 1 MiB within the noise.

SBCL's startup time takes its toll on one-shot runs on small files, and there is
nothing we can do about that. The utilities are meant to be run as Lisp
functions from Lisp programs or the REPL anyway (see [Use from the
REPL](#use-from-the-repl)), where there is no startup to pay per call.

Formatting to a pipe or a file is bounded by the write side; the threads mostly
pay off when the output is cheap to consume.

AVX2 is almost as efficient as AVX-512 here (32 bytes per step, the unsigned
compare done with `max`, masks through `movemask`); the 512-bit kernel is ~5% to
~20% faster.

Threads: one thread with AVX-512 `-n` takes 240 ms; two to four threads about
160 ms; eight or more get slower (memory bandwidth and hand-over), hence the
default of at most 4.

### Against ziggycat

[ziggycat](https://github.com/AkashPriyadarshii/ziggycat) is a `cat` written in
Zig. `tests/bench/3x3-ziggycat.lisp` compares it with GNU `cat` and ours. These
figures are from a short check with one run per case, on a laptop on battery, so
take them as rough. Test file: 128 MiB of mixed text.

| `-T`, MB/s   |  GNU | ziggycat | ours, 1 thread | ours | ours / ziggycat |
|:-------------|-----:|---------:|---------------:|-----:|----------------:|
| to /dev/null | 1086 |      933 |           3121 | 8697 |            9.3x |
| to a pipe    |  691 |      834 |           1618 | 1989 |            2.4x |
| to a file    |  888 |      786 |           1690 | 2411 |            3.1x |

| 4 KiB file, ms per run |  GNU | ziggycat | ours | ours / ziggycat |
|:-----------------------|-----:|---------:|-----:|----------------:|
| plain                  | 0.95 |     1.10 | 8.30 |           0.13x |
| `-n`                   | 0.94 |     1.14 | 8.66 |           0.13x |

Above 1x means ours is faster. The lead in formatting is largest when the output
costs nothing to consume, and shrinks when a pipe or a file has to take the
data. On the small file the time is almost all startup.

On a plain copy of the big file to /dev/null, GNU `cat` uses `splice` through a
pipe of its own (513 calls), we use `sendfile` (2 calls), and ziggycat uses
`read` and `write`. `splice` needs a pipe at one end, while `sendfile` uses one
of its own inside the kernel. Neither of those two copies the data into the
program, and the difference in the number of calls is too small to matter next
to the startup time.

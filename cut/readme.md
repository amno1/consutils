# cut

## About

A GNU `cut` clone written in Common Lisp and SBCL.

For general information about the `cut` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Cut_(Unix)). For usage and command line
options see [the manual page](https://man7.org/linux/man-pages/man1/cut.1.html)
installed on your system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/html_node/cut-invocation.html).

## Differences from GNU

- Full UTF-8 is supported (`-c`, `-b -n`, multibyte `-d`, Unicode `-w`/`-F`),
  but legacy non-UTF-8 multibyte encodings (such as `EUC-JP` or `GB18030`) are
  processed as raw bytes.
- `cut -d: -f1- --complement`, with a line without a delimiter in an input where
  another line has one, writes that line. GNU 9.12 writes an empty line.

Everything not listed here is meant to work as in GNU `cut`; anything else that
differs is a bug. Visible differences:

- `--help` ends with this project's bug address
- `--version` names this port
- all messages are in English only
- diagnostics quote arguments with ASCII `'...'` in every locale
- some messages show non-ASCII text as octal escapes such as `'\303\251'`

## Examples

```console
# The second and fourth field of a comma-separated file
$ printf 'a,b,c,d\n' | cut -d, -f2,4
b,d

# The first three bytes of each line
$ printf 'abcdef\n' | cut -b1-3
abc

# Everything but the second field, written with another delimiter
$ printf 'a:b:c\n' | cut -d: -f2 --complement --output-delimiter=-
a-c

# Characters 2 to 4 in a UTF-8 locale
$ printf 'åäöé\n' | LC_ALL=C.UTF-8 cut -c2-4
äöé

```

## Use from the REPL

Load `shellutils` and bind a short package-local nickname (`sh`) for the current
package:

```lisp
(asdf:load-system :shellutils)
(sb-ext:add-package-local-nickname :sh :shellutils)

;; Select fields 2 and 4 from a CSV file
(sh:cut "data.csv" :delimiter "," :fields "2,4")

;; Complement byte ranges with a custom output delimiter
(sh:cut "data.txt" :bytes "1-3" :complement t :output-delimiter "-")

;; Trim leading/trailing blanks and select whitespace-delimited fields
(sh:cut "table.txt" :whitespace :trimmed :fields "2,5")

;; Cut an in-memory string (or octet vector) without temporary files
(sh:cut-string (format nil "åäöé~%") :chars "2-4" :utf8 t)
;; => "äöé\n"

(sh:cut-string (format nil "a,b,c~%d,e,f~%") :delimiter #\, :fields "2,3")
;; => "b,c\ne,f\n"

(sh:cut-string "åäö" :chars "1,3" :utf8 t)
;; => "åö"

(sh:cut-string "a—b—c" :delimiter "—" :fields "2" :output-delimiter "|" :utf8 t)
;; => "b"

(sh:cut-string #(97 44 98 10) :delimiter #\, :fields "2")
;; => #(98 10)
```

The difference between `sh:cut` and `sh:cut-string`:

**`sh:cut`** ([shellutils.cl](../shellutils/src/shellutils.cl#L307-L352)) works
on **files** (a path, a list of paths, or `nil`/`"-"` for stdin fd `0`) and
writes to `:stream` (default `*standard-output*`). It returns an exit status
(`0` or `1` on file open/read/write errors).

**`sh:cut-string`** ([shellutils.cl](../shellutils/src/shellutils.cl#L354-L381))
works strictly **in memory** on a `string` or octet vector (`(vector
(unsigned-byte 8))`) and returns the same type (`string` or `(simple-array
(unsigned-byte 8) (*))`).

| | `sh:cut` | `sh:cut-string` |
|---|---|---|
| **Input** | File path(s), or `nil`/`"-"` (stdin fd `0`) | `string` or octet vector |
| **Output** | Written to `:stream` (default `*standard-output*`; any Lisp output stream via `call-with-output-fd`, or `nil` for `/dev/null`) | Returned as a `string` or `(simple-array (unsigned-byte 8) (*))` |
| **Return value** | Exit status (`0` or `1`) | Cut result |
| **Engine** | `cut.api:cut-fd` (streaming, optional `:threads`) | `cut.api:cut-octets` (single-threaded, no files/FDs) |
| **`:utf8` option** | Uses `conslib.common:utf8-locale-p` | Configurable `:utf8` (defaults to `utf8-locale-p`) |

`sh:cut-string` never returns `nil`. On no results (empty input, all lines
suppressed with `:only-delimited t`, or no matching field/byte on a line without
a trailing newline), it returns an empty sequence matching the input type (`""`
or `#()`).

On invalid input or options, it signals an error:

- **`TYPE-ERROR`** ([shellutils.cl](../shellutils/src/shellutils.cl#L369-L377))
  if `input` is not a `string` or `(vector (unsigned-byte 8))` (e.g., `nil`, a
  pathname, or a stream).
- **`SIMPLE-ERROR`** (`error`) from `%cut-build-plan`
  ([shellutils.cl](../shellutils/src/shellutils.cl#L224-L280), shared with
  `sh:cut`) for:
  - Missing or multiple mode specs (`:bytes`, `:chars`, `:fields`).
  - Invalid range list (e.g., `"0"`, `"3-1"`, `"abc"`) — re-signals
    `cut.api:list-error` as `"cut: ~a"`.
  - Invalid `:whitespace` mode (expected `nil`, `t`, `:untrimmed`, `:trimmed`,
    or `"trimmed"`).
  - Invalid `:delimiter` / `:output-delimiter` designator, or a multi-character
    `:delimiter`.
  - Conflicting options (`:delimiter` with `:whitespace`, or `:delimiter` /
    `:whitespace` / `:only-delimited` without `:fields`).

Edge cases that do not error:

- Invalid UTF-8 bytes (when `:utf8 t`): treated as 1-byte characters by `cut`;
  when returning a string, `%decode`
  ([streams.cl](../shellutils/src/streams.cl#L46-L52)) catches
  `sb-int:character-decoding-error` and falls back to `:latin-1`.
- Wide characters (`char-code >= 256`) with `:utf8 nil`:
  `conslib.common:string-bytes` (`conslib/src/common.cl`) truncates each code to
  its low 8 bits instead of signaling.

To capture `sh:cut` output as a string, wrap it in `with-output-to-string` and
pass `:stream` (handled by `conslib.io:call-with-output-fd` in
`conslib/src/io.cl`). To write `sh:cut-string` output to a stream, pass its
return value to `write-string` (or `write-sequence` for octets).

## Details

### Architecture

`cut` bypasses Lisp streams and talks directly to POSIX `read(2)`, `pread(2)`,
and `write(2)` over page-aligned foreign buffers (`reader` and `outbuf`). For
single-byte ASCII fields and `-b` byte ranges, `masks.cl` and `walk.cl` run
call-free, zero-allocation AVX-512 (64-byte) or AVX2 (32-byte) loops via
`sb-simd`, selected safely at run time via CPUID (AVX-512 → AVX2 → scalar).
Adjacent selected fields with
an unchanged delimiter are merged into a single copy span, and open-ended ranges
like `-f N-` stream straight through without growing the output buffer.

In UTF-8 locales, `-c` and `-b -n` stay on an ASCII-fast-path SIMD scanner and
only switch to UTF-8 handling on lines that actually contain non-ASCII bytes
(`plan.cl`, `walk.cl`). Even on multibyte text, the engine avoids decoding one
byte at a time: `-c` advances 8 bytes per step with 64-bit strict UTF-8 SWAR,
`-b -n` snaps range boundaries in constant time (looking back at most 3 bytes)
and copies the interior in bulk, `-w` and `-F` scan blanks 8 bytes at a time via
SWAR (matching all 13 non-ASCII glibc `iswblank` characters inline), and
multibyte `-d` searches via `cons-re`'s literal SIMD kernel (with a scalar
fallback when that compiled width is not supported on the runtime CPU).

Regular files large enough to pay for thread wake-up (estimated at 1 ms or more
of single-threaded work) are processed in parallel by `scheduler.cl` across up
to `min(8, ncpus)` persistent workers from `conslib.pool`. Workers claim 512 KiB
chunks atomically, read one look-behind byte and a 4 KiB look-ahead tail in a
single `pread(2)` to determine line ownership without a pre-pass, cut into a
borrowed scratch buffer, and write their results in file order.

You can use environment variables to override the defaults: `CUT_NO_SIMD=1`
disables SIMD scanning, `CUT_SIMD=avx512|avx2|none` selects a tier explicitly,
and `CUT_THREADS=N` sets the thread count (`1` forces single-threaded execution).

Correctness is verified by 3,812 GNU parity tests across both `C` and `C.UTF-8`
locales (`tests/test-gnu.sh`). Included are also tests with AVX-512/AVX2,
parallel chunking, and GC-stress tests (`tests/test-masks.lisp`).

### Performance

I use a forked SBCL with full AVX-512 support and patches to unpin r12 and r13
(nil and thread) registers. These three operations are a bit heavy on GPRs:

1. **`%walk-words/<tier>`** ([walk.cl](src/walk.cl))
   — fused single-pass SIMD field scanner (`-f` with single-byte delimiter):
   `(sb-ext:unpin-nil)`.
2. **`%walk-bytes-words/<tier>`** ([walk.cl](src/walk.cl))
   — SIMD newline scanner for byte mode (`-b` without `-n`, or `-c` in `C`
   locale): `(sb-ext:unpin-nil)`.
3. **`%walk-utf8-bytes-words/<tier>`** ([walk.cl](src/walk.cl))
   — ASCII-fast-path SIMD newline scanner for UTF-8 `-c` and `-b -n`:
   `(sb-ext:unpin-nil)` and `(sb-ext:unpin-thread)`.

While unpinning those two registers is not necessary, there is still plenty of
performance ahead of GNU cut, unpinning them gives a bit extra oomph:

A live in-process A/B test on [walk.cl](src/walk.cl) (no files
modified; `threads=1`, 20 iters / 3 warmup, same SBCL process):

| case | both pinned (`:none`) | current (`unpin-nil`; both in `u8`) | all 3 `unpin-nil` + `unpin-thread` (`:both`) | `current / none` |
|---|---:|---:|---:|---:|
| `csv -f1` | 7610.9 | **7817.5** | 7796.6 | **+2.7%** |
| `csv -f2,9` | 2976.1 | **3122.9** | 3130.1 | **+4.9%** |
| `csv -f1,2,3` | 4979.3 | **5418.1** | 5348.4 | **+8.8%** |
| `wide -f2,6` | 5790.5 | **6029.3** | 5977.5 | **+4.1%** |
| `short -f2,6` | 1128.6 | **1150.6** | 1156.5 | **+1.9%** |
| `bytes -b1-20` | 11950.7 | **11958.1** | 11874.5 | +0.1% |
| `u8-asc -c1-20` | 11323.5 | **11564.5** | 11429.6 | **+2.1%** |
| `u8-asc -b1-20 -n` | 11013.2 | **11857.8** | 11431.6 | **+7.7%** |


### Summary (geomean across these 8 cases)

- **`current` vs. both pinned:** **`+4.0%`** (won 8/8 cases; peaked at **+8.8%**
  on `csv -f1,2,3` and **+7.7%** on `u8-asc -b1-20 -n`).
- **`both` (also unpinning `R13` in `%walk-words` / `%walk-bytes-words`)
  vs. both pinned:** **`+3.1%`** (`−0.9%` vs. `current`, so within noise —
  adding `unpin-thread` to the first two loops doesn't buy anything over
  `unpin-nil` alone).

Disassembly also confirms unpinning takes effect (`R13` refs go `0 → 8` in
`%walk-words` and `0 → 14` in `%walk-bytes-words` / `%walk-utf8-bytes-words`).

### AVX2 Fallback

When built with `sb-simd` AVX-512 and AVX2 packages present, `walk.cl` compiles
both `/AVX512` and `/AVX2` versions of the three fused walkers (plus a scalar
fallback) and `common.cl` parameterizes inline copies by tier so the AVX2 path
contains zero `ZMM`/`KMOV`/EVEX instructions. At run time, `simd-tier` in
[masks.cl](src/masks.cl) checks CPUID and selects **AVX-512 → AVX2 → scalar**
automatically (`CUT_SIMD=avx512|avx2|none` or `CUT_NO_SIMD=1` overrides it).
For multibyte `-d`, `cons-re:simd-find-literal-sap-forward` is guarded behind
`delim-simd-p` with a scalar fallback so an AVX-512 binary cannot `SIGILL` on
an AVX2-only CPU.

### Performance difference AVX-512 vs. AVX2

In-process `threads=1`, 20 iters / 3 warmup on an AMD Ryzen AI 9 365:

| case                  | AVX-512 (`w=64`) | AVX2 (`w=32`) | `a512 / avx2` |
|-----------------------|-----------------:|--------------:|--------------:|
| `csv -f1`             |           7555.2 |        7724.3 |         −2.2% |
| `csv -f2,9`           |           2849.0 |        2880.8 |         −1.1% |
| `csv -f1,2,3`         |           5297.9 |        5202.4 |         +1.8% |
| `csv -f3-`            |       **6021.2** |        5387.5 |    **+11.8%** |
| `wide -f2,6`          |           5631.8 |        5664.2 |         −0.6% |
| `wide -f3-`           |       **8490.5** |        7879.9 |     **+7.7%** |
| `short -f2,6`         |           1079.5 |        1093.1 |         −1.2% |
| `bytes -b1-20`        |          12102.6 |       11959.2 |         +1.2% |
| `bytes -b10-30,50-80` |           9874.0 |        9941.3 |         −0.7% |
| `long -f1 -O10`       |      **31374.2** |       29203.4 |     **+7.4%** |
| `long -f2-`           |      **30421.3** |       28593.7 |     **+6.4%** |
| `u8-asc -c1-20`       |          11446.2 |       11737.5 |         −2.5% |
| `u8-asc -b1-20 -n`    |          11528.8 |       11876.6 |         −2.9% |

**Geomean: `1.018×` (+1.8%).** AVX-512 wins clearly on scan/copy-dominated cases
(`csv -f3-` +11.8%, `wide -f3-` +7.7%, `long` +6.4–7.4%), while short-field
cases are virtually identical because bitmask walking and field extraction
dominate over the 64-byte load/compare.

### Stock SBCL with AVX2 (no unpin-nil / unpin-thread, w=32)

Pinned R12/R13: −3.9% geomean (0.961×, worst case −8.1% on csv -f1,2,3, −7.1% on
u8-asc -b1-20 -n) AVX-512 → AVX2 (w=64 → 32): −1.8% geomean (0.982×, worst case
−10.5% on csv -f3-, −7.2% on wide -f3-, −6.0%–−6.9% on long) Combined estimate:
0.961 × 0.982 ≈ 0.944× → ~5–6% slower geomean, with worst individual cases
around 10–12% slower.

Assuming stock SBCL still uses sb-simd AVX2 and conslib's fpopcount/ftzcnt VOPs,
if cut runs on a build or CPU without SIMD at all — CUT_NO_SIMD=1 — the loss
from `3x3-result.txt` is ~26% geomean (`1 / 1.36×`), and ~37–53% on the
SIMD-heavy `u8-asc` / `csv` / `short` cases.

To be honest, I don't think you lose much if you run stock SBCL, in a place which
is probably hidden by I/O and memory latencies. 

### Measured on my CPU with forked SBCL

Measured cold-CLI (3 sets x 3 interleaved runs, median of per-set best,
`md5sum` stdout parity verified upfront) against GNU `cut` 9.12 on an AMD Ryzen
AI 9 365 (`SCALE=4`: 256 MiB / 128 MiB inputs). Full results are in
[3x3-result.txt](tests/bench/3x3-result.txt).

| Case                           | GNU (MB/s) | 1T AVX-512 | Auto (≤8T) AVX-512 | 1T / GNU  | Auto / GNU |
|--------------------------------|------------|------------|------------|-----------|------------|
| `csv 256M -d, -f1`             | 4,089.5    | 5,027.1    | 17,758.4   | 1.23x     | 4.34x      |
| `csv 256M -d, -f3-`            | 676.4      | 4,273.9    | 15,112.9   | 6.32x     | 22.34x     |
| `bytes 256M -b1-20`            | 4,784.3    | 6,473.3    | 19,494.3   | 1.35x     | 4.07x      |
| `ws 128M -w -f2,5`             | 419.3      | 1,003.9    | 4,454.2    | 2.39x     | 10.62x     |
| `u8-asc 256M -b1-20 -n`        | 772.1      | 6,388.0    | 17,786.6   | 8.27x     | 23.04x     |
| `utf8 128M -c1-20`             | 230.8      | 1,184.7    | 5,235.1    | 5.13x     | 22.68x     |
| `utf8 128M -b1-20 -n`          | 223.3      | 2,181.7    | 9,093.4    | 9.77x     | 40.72x     |
| `u8-ws 128M -w=trim -f2,5`     | 370.4      | 541.6      | 2,540.0    | 1.46x     | 6.86x      |
| **Geomean (all 25 cases)**     | —          | —          | —          | **2.57x** | **9.02x**  |
| **Geomean (C, 19 cases)**      | —          | —          | —          | **2.22x** | **7.53x**  |
| **Geomean (C.UTF-8, 6 cases)** | —          | —          | —          | **4.10x** | **15.92x** |

Without process startup overhead (`cut-benchmark:cut-suite` in the REPL, 8 threads),
in-process throughput in [repl-result.txt](tests/bench/repl-result.txt) ranges from
3.0 GB/s median (`u8-ws -w=trim`) to 52.5 GB/s median / 58.9 GB/s best
(`u8-asc -b1-20 -n`, `bytes -b1-20`), with zero hot-path consing.

Note: all these runs read from the warm OS page cache (on `ext4`/NVMe) and write
to `/dev/null`, so they measure CPU and memory bandwidth. Cold reads or real
file writes are bounded by storage bandwidth and latency.

## Requirements

Linux on x86-64 and SBCL. AVX-512 tiers are used with the `sbcl-512` fork,
stock SBCL on x86-64 uses AVX2, and builds without SIMD fall back to portable
SWAR/scalar code.

You will need `conslib`, `cons-re`, and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/cut`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

From the `consutils` root, `make build-cut` does the same.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU
`cut`, and `tests/test-masks.lisp` tests the mask kernels.

```sh
make -C .. test-cut
# or directly:
sh tests/test-gnu.sh ../bin/cut
```

## License

Copyright (C) 2026 Arthur Miller.

This program is free software: you can redistribute it and/or modify it under
the terms of the GNU General Public License as published by the Free Software
Foundation, either version 3 of the License, or (at your option) any later
version. See
[https://www.gnu.org/licenses/gpl-3.0.html](https://www.gnu.org/licenses/gpl-3.0.html)
for the full text.

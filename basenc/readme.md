# basenc, base64, base32

## About

A clone of GNU `basenc`, `base64` and `base32` written in Common Lisp for SBCL.

For usage of the `basenc` command see [the manual
page](https://man7.org/linux/man-pages/man1/basenc.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#basenc-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `basenc`, `base64` and `base32`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Encode in base64, base32 and base16
$ printf 'hello' | basenc --base64; printf 'hello' | basenc --base32; printf 'hello' | basenc --base16
aGVsbG8=
NBSWY3DP
68656C6C6F

# Decode
$ printf 'aGVsbG8=' | basenc --base64 -d; echo
hello

# The base64 and base32 programs are the same with the encoding fixed
$ printf 'hi' | base64; printf 'hi' | base32
aGk=
NBUQ====

# Wrap the output at 8 columns
$ printf 'hello world' | base64 -w 8
aGVsbG8g
d29ybGQ=

# One byte as bits
$ printf 'A' | basenc --base2msbf
01000001
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:basenc 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Make a file to encode
(sh:tee '("hello.txt") :input "hello" :stream nil)
;; => T

;; Encode it in base64 (the default), base32 and base16
(sh:basenc "hello.txt")
;; prints: aGVsbG8=
;; => 0
(sh:basenc "hello.txt" :base32 t)
;; prints: NBSWY3DP
;; => 0
(sh:basenc "hello.txt" :base16 t)
;; prints: 68656C6C6F
;; => 0

;; Decode
(sh:tee '("b64.txt") :input "aGVsbG8=" :stream nil)
;; => T
(sh:basenc "b64.txt" :decode t)
;; prints: hello
;; => 0

;; The base64 and base32 functions have the encoding fixed
(sh:base64 "hello.txt" :wrap 4)
;; prints:
;;   aGVs
;;   bG8=
;; => 0
(sh:base32 "hello.txt")
;; prints: NBSWY3DP
;; => 0
```

## SIMD base64 encoding

Base64 encoding (`base64`, `basenc --base64` and `--base64url`) runs on AVX-512
VBMI when the build machine has it, using the method of Muła and Lemire
(*Base64 encoding and decoding at almost the speed of a memory copy*, 2020).
Three instructions turn 48 input bytes into 64 characters: `VPERMB` spreads
the bytes, `VPMULTISHIFTQB` picks the 6-bit groups, `VPERMB` looks them up in
the alphabet.  Wrapped output (the default 76 columns, or any width of 64 or
more) puts the newlines in with one more `VPERMI2B` per 64 characters, in the
same pass.  Narrower lines, and CPUs without AVX-512 VBMI, use a plain
version: an 8 KiB table of character pairs,.

The structure is the one of `wc/`:

| file | what |
|---|---|
| `src/kernels/base64-encode.cl` | the portable and the AVX-512 encoder, on raw memory (SAPs) |
| `src/kernels/base64-lines.cl` | the AVX-512 encoder that also wraps lines |
| `src/kernels/wrap.cl` | line wrapping alone, for the portable path and for lines under 64 characters |
| `src/dispatch.cl` | chooses the kernel (`:generic` or `:avx512`), once per run |
| `src/driver.cl` | `encode-base64-fd`: read(2) into an aligned buffer, kernel, write(2), 192 KiB at a time |

`basenc.asd` looks at the build machine like `wordcount.asd` does and
pushes `:avx512vbmi` onto `*features*` if it can use it; set `BASENC_NO_SIMD=1`
to build without.  The two builds keep separate fasls, but `make` only looks at
file times, so use `make -B build-basenc` when you switch between them.  The
AVX-512 support comes from the SBCL fork with the AVX-512 `sb-simd`; run it with
`~/repos/sbcl-512/run-sbcl.sh`.

`encode-base64-into` encodes into an output array the caller owns, without
allocating; `encode-base64` allocates the result for each call, and for inputs
under a few hundred KiB that allocation costs several times what the encoding does.

### Decoding

Decoding is a port of GNU's streaming decoders (`src/decode.cl`, one state machine
per encoding), so that the same input is accepted or refused, and the same bytes
are written before an error: `base64 -d` on `aGVsbG8==` writes `hello` and then
says `invalid input`.  `src/driver.cl` has the loop of GNU's `do_decode`: read,
drop the bytes outside the alphabet with `-i`, decode, write, check.  Quirks that
are GNU's are kept: base64url refuses a whole block of 5600 bytes that has a `+`
or `/` in it, base32hex lets W to Z through with their base32 values, and `-i`
keeps a NUL byte for z85.

`decode-base64` and the other array decoders decode straight from the input array
into the result, with no buffers or copies; with `-i`, and for base64url input that
has a `+` or `/` in it, they use the stream decoder that the command line uses.

On AVX-512 VBMI base64 and base64url decode 64 characters at a time
(`src/kernels/base64-decode.cl`, `VPERMI2B` lookup, `VPMADDUBSW`, `VPMADDWD`,
`VPERMB`).  It does only whole groups of four characters and the line breaks
between them, and hands anything else, such as a bad byte or a `=`, to the
portable decoder, which is the one that decides what to do.

### Tests

```
sbcl --non-interactive --load tests/test-kernels.lisp
```

checks the encoding kernels, every input length up to 700 and a number of larger
ones, with several line widths and start columns, against the original array
encoder and a plain line wrapper, and the vector decoder against the portable one
on damaged input.

```
sbcl --non-interactive --load tests/test-gnu-decode.lisp     # CASES=n per encoding
BIN=/dir/with/the/built/programs tests/test-gnu-cli.sh
```

compare with GNU `basenc`, which has to be on the PATH.  The first decodes random
data that has been damaged in the usual ways (a changed, removed or added byte,
padding in the wrong place, a cut, glued texts, line breaks, long input that fails
late), for all nine encodings with and without `-i`, and compares the bytes
written and the exit status.  The second runs about 870 command lines through the
GNU and our versions of `basenc`, `base64` and `base32` and compares standard
output, standard error and the exit status.

### Benchmarks

`tests/bench/` has a 3x3 benchmark in the style of the decompress one: three
implementations (the version before the kernels, this one, and C: simdutf for
arrays, through `shim.c`, GNU `base64` for the command line), for encoding and
decoding, 3 sets of 3 runs, median of
the best of each set, every output checksummed and compared.

```
tests/bench/make-data.sh            # once: the input files, and the C shim (needs cc, libsimdutf)
sbcl --script tests/bench/3x3.lisp "" tests/bench/3x3-result.txt
```

The `into` cases encode into a buffer that exists already, the `array` cases
allocate the result each time, the `cli` cases are whole runs of the program.
`tests/bench/3x3-result.txt` has the last result.  The old version is the
snapshot in `tests/bench/baseline/`.  The `cli` cases run `basenc:run` inside the
worker process for the Lisp versions and start `base64` for C, minus what it
costs to start it on an empty file.

## Implementation details

`basenc.c` is three binaries sharing one implementation. Unlike simpler
utilities, it provides a dispatch table for nine supported encodings and
separate handling for padding vs no-padding modes. This port is structured as
one shared system (`:basenc/common`) plus three thin binary systems (`:base64`,
`:base32`, and `:basenc`).

## Requirements

Linux on x86-64 and SBCL. Base64 AVX-512 VBMI encoding is used with the
`sbcl-512` fork when the build machine supports it; otherwise a portable table
implementation is used.

You will need `conslib` cloned next to the `consutils` repository.

## Building

From the `consutils` root, `make build-basenc` builds `bin/basenc` (plus
`make build-base64` and `make build-base32`). The standalone binaries are
self-contained executables (about 75 MB). `make` uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build.

```sh
make -C .. build-basenc
make -C .. build-base64
make -C .. build-base32
```

Or directly from the REPL via ASDF:

```lisp
(asdf:load-asd (truename "basenc/basenc.asd"))
(asdf:load-system :basenc)

;; Or to produce stand-alone executables:
(asdf:make :base64)   ; → bin/base64
(asdf:make :base32)   ; → bin/base32
(asdf:make :basenc)   ; → bin/basenc
```

## Testing

`make -C .. test-basenc` runs `tests/test-kernels.lisp`,
`tests/test-gnu-decode.lisp`, and `tests/test-gnu-cli.sh` against GNU
`basenc`/`base64`/`base32`.

```sh
make -C .. test-basenc
```

# yes

## About

A clone of GNU `yes` written in Common Lisp for SBCL.

For general information about the `yes` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Yes_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/yes.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#yes-invocation).

## Differences from GNU

- On Ctrl+C, GNU `yes` is killed by SIGINT, while this one exits with status 130.
  A shell reports 130 for both.

Everything not listed here is meant to work as in GNU `yes`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Repeat y
$ yes | head -n 3
y
y
y

# Repeat a line
$ yes hello world | head -n 2
hello world
hello world

# Answer a prompt
$ yes | rm -i oldfile

# Count a gigabyte of them
$ yes | head -c 1000000000 | wc -c
1000000000
```

## Use from the REPL

There are two ways to call `yes` as a library. Both stop after a count unless
you ask for the endless loop.

With only the `yes` system loaded:

```lisp
(asdf:load-system "yes")

(yes:run '("hello" "world") :max-iterations 3 :stream *standard-output*)
;; prints "hello world" three times, returns 0

(with-output-to-string (s)
  (yes:run nil :max-iterations 2 :stream s))
;; => "y\ny\n"

(yes.api:build-yes-pattern '("a" "b"))   ; => "a b\n"
```

`yes:run` takes `operands` (a list of strings, or NIL for `"y"`) and the
keywords `:max-iterations`, `:stream` and `:error-stream`. It returns the exit
status: 0 after `:max-iterations` lines, 1 for a write error, 130 for Ctrl+C.
`yes.api` also exports `build-yes-pattern`, `build-filled-buffer` and
`write-forever`.

With the `shellutils` system, which has one Lisp function for each program:

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

(sh:yes :count 3)                              ; y / y / y to *standard-output*
(sh:yes :operands '("hello" "world") :count 2) ; hello world, twice
(sh:yes :operands '(1 2 3) :count 1)           ; operands are printed with princ
(sh:yes :count 5 :stream s)                    ; write to your own stream S
```

The keywords of `sh:yes` are:

- `:operands`, default `("y")`. Each item goes through `princ-to-string`.
- `:count`, the number of lines. NIL means forever.
- `:stream`, default `*standard-output*`.

With `:count` it writes to the stream and returns T. This is the form to use in
a REPL.

### The endless loop

Without `:count` (`sh:yes`), or without both `:max-iterations` and `:stream`
(`yes:run`), and with standard output as the stream, the real loop of
`fastio.cl` runs on file descriptor 1, using `vmsplice`, `splice` and `write`.
It only ends when a write fails or on Ctrl+C: `sh:yes` returns the errno,
`yes:run` returns 1 or 130. It writes to fd 1 directly, so inside Emacs/SLIME
the output goes to the process's stdout, not to your REPL window, and in a
plain terminal REPL it floods the screen until you press Ctrl+C. You probably
**don't want** to call this in a REPL.

`sh:yes` without `:count` and with any other stream loops writing to that
stream until you interrupt it.

For lower-level use, `yes.api:write-forever` is the file-descriptor-1 loop.

## Implementation notes

Structure: pure logic in `api.cl`, output driver in `driver.cl`, CLI parser in
`cli-options.cl`, entry point in `main.cl`.

The write loop follows yes.c's `splice_write` (`src/fastio.cl`): one minimal
`write(2)` first, then the pattern is repeated into a page-aligned buffer (a
quarter of the pipe capacity, after asking for a 1 MiB pipe) and `vmsplice(2)`d
over and over with `SPLICE_F_GIFT`, so the kernel references the pages instead
of copying them. If standard output is not a pipe, the buffer goes into a pipe
of our own and is `splice(2)`d on to standard output. If that cannot be set up
before any output was produced, a plain `write(2)` loop on a 64 KiB buffer of
repeated patterns takes over. Library callers that pass `:stream` or
`:max-iterations` to `run` still get the stream loop.

Measured (on my laptop, Zen 5, 2026) with `yes | head -c 2G > /dev/null`
(hyperfine, 7 runs): GNU yes 145 ms; this yes 170 ms, down from 213 ms with the
stream loop. About 7 ms of that is the SBCL runtime starting.

- **`reuse_operand_strings` micro-optimization** — the C code reuses the argv
  strings when they happen to be contiguous in memory, avoiding a copy. Not
  applicable to CL (each string is a separate Lisp object), so we always copy
  into the pattern buffer. Correctness identical.

- **`build-filled-buffer` uses floor, not ceiling** — matches C's `bufused =
  bufalloc / copysize * copysize`. For the common case (`copysize` divides
  `target-size`) they coincide; when `copysize` doesn't divide `target-size`, C
  keeps the buffer at the largest multiple *under* `bufalloc`, and so do we.

- **`run` returns the status** rather than calling `sb-ext:exit` directly, so
  library users can call `(yes:run '("hello") :max-iterations 3)` from a
  REPL. The CLI wrapper in `main` does the actual exit.

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` cloned next to the
`consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/yes`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`yes` does not have a standalone `tests/test-gnu.sh` script yet; run the
repository test suite (`make -C .. test`) to exercise the `:shellutils` tests
and bundle smoke checks.

```sh
make -C .. test
```

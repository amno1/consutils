# yes

Everything not listed here is meant to work as in GNU `yes`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

- On Ctrl+C, GNU `yes` is killed by SIGINT, while this one exits with status 130.
  A shell reports 130 for both.

## About

Structured: pure logic in `api.cl`, output driver in `driver.cl`, CLI parser in `cli-options.cl`, entry point in `main.cl`.

The write loop follows yes.c's `splice_write` (`src/fastio.cl`): one minimal `write(2)` first, then the
pattern is repeated into a page-aligned buffer (a quarter of the pipe capacity, after asking for a 1 MiB
pipe) and `vmsplice(2)`d over and over with `SPLICE_F_GIFT`, so the kernel references the pages instead of
copying them. If standard output is not a pipe, the buffer goes into a pipe of our own and is
`splice(2)`d on to standard output. If that cannot be set up before any output was produced, a plain
`write(2)` loop on a 64 KiB buffer of repeated patterns takes over. Library callers that pass `:stream`
or `:max-iterations` to `run` still get the stream loop.

Measured with `yes | head -c 2G > /dev/null` (hyperfine, 7 runs): GNU yes 145 ms; this yes 170 ms, down
from 213 ms with the stream loop. About 7 ms of that is the SBCL runtime starting.

## The write loop

The write loop follows yes.c's `splice_write` (`src/fastio.cl`): one minimal `write(2)` first, then the
pattern is repeated into a page-aligned buffer (a quarter of the pipe capacity, after asking for a 1 MiB
pipe) and `vmsplice(2)`d over and over with `SPLICE_F_GIFT`, so the kernel references the pages instead of
copying them. If standard output is not a pipe, the buffer goes into a pipe of our own and is
`splice(2)`d on to standard output. If that cannot be set up before any output was produced, a plain
`write(2)` loop on a 64 KiB buffer of repeated patterns takes over. Library callers that pass `:stream`
or `:max-iterations` to `run` still get the stream loop.

Measured with `yes | head -c 2G > /dev/null` (hyperfine, 7 runs): GNU yes 145 ms; this yes 170 ms, down
from 213 ms with the stream loop. About 7 ms of that is the SBCL runtime starting.

## Implementation notes

- **`reuse_operand_strings` micro-optimization** — the C code reuses the argv strings when they happen to be contiguous in memory, avoiding a copy. Not applicable to CL (each string is a separate Lisp object), so we always copy into the pattern buffer. Correctness identical.

- **`build-filled-buffer` uses floor, not ceiling** — matches C's `bufused = bufalloc / copysize * copysize`. For the common case (`copysize` divides `target-size`) they coincide; when `copysize` doesn't divide `target-size`, C keeps the buffer at the largest multiple *under* `bufalloc`, and so do we.

- **`run` returns the status** rather than calling `sb-ext:exit` directly, so library users can call `(yes:run '("hello") :max-iterations 3)` from a REPL. The CLI wrapper in `main` does the actual exit.

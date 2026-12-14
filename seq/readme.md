# seq

Everything not listed here is meant to work as in GNU `seq`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `seq` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Seq_(Unix)). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/seq.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#seq-invocation).

## Differences from GNU

- Adding opposite infinities (`seq -- -inf inf 1` or `seq inf -inf 1`) stops
  after the initial value instead of printing `-nan` infinitely.
- Equal-width (`-w`) pads decimal output for hexadecimal integer operands
  (e.g. `seq -w 1 0x10` outputs `01`..`16`).
- Format output (`-f`) converts operands to IEEE 754 `double` rather than x87
  `long double`, so values $\ge 2^{1024} - 2^{970}$ format as `inf`/`-inf`.

## About

A GNU `seq` clone for SBCL: prints numeric sequences from `FIRST` to `LAST` in
steps of `INCREMENT`, supporting arbitrary-precision integer ranges (`inf` and
80+ digit numbers), exact decimal/hex-float operands, `-w`/`--equal-width`,
`-s`/`--separator`, and `-f`/`--format`. Checked against GNU `seq` 9.12 by
`tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/seq
```

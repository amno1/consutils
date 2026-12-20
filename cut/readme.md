# cut


A GNU `cut` clone written in Common Lisp and SBCL.

Everything not listed here is meant to work as in GNU `cut`; anything else that
differs is a bug. Visible differences:

- `--help` ends with this project's bug address
- `--version` names this port
- all messages are in English only
- quote with `'…'` in every locale;
- some messages show non-ASCII text as escapes such as `'\303\251'`.

For general information about the `cut` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Cut_(Unix)). For usage and command line options
see [the manual page](https://man7.org/linux/man-pages/man1/cut.1.html)
installed on your system or the [GNU
manual](https://www.gnu.org/software/cut/manual/cut.html).


## Differences from GNU

- In UTF-8 locales, `-c`, `-b -n`, multibyte `-d`, and Unicode `-w`/`-F`
  (Unicode `Zs` blanks excluding `U+00A0`, `U+2007`, and `U+202F`, matching
  glibc's `iswblank`) are enabled automatically. In `C`/`POSIX` locales they
  stay byte-oriented.
- `cut -d: -f1- --complement`, with a line without delimiter in an input where
  another line has one, writes that line. GNU 9.12 writes an empty line (looks
  like a bug in GNU).
- Single-byte ASCII fields and byte ranges are scanned with SIMD kernels from
  cons-re (AVX-512 or AVX2, including an ASCII fast path for UTF-8 `-c` and
  `-b -n`). `CUT_NO_SIMD=1` in the environment disables SIMD scanning.


## Examples from Command Line

```console
# The second and fourth field of a comma separated file
$ printf 'a,b,c,d\n' | cut -d, -f2,4
b,d

# The first three bytes of each line
$ printf 'abcdef\n' | cut -b1-3
abc

# Everything but the second field, written with another delimiter
$ printf 'a:b:c\n' | cut -d: -f2 --complement --output-delimiter=-
a-c
```

## Examples from Repl

todo: add example to load shellutils, add local nicname 'sh' and few examples of (sh:cut ...) from repl

## Details

### Architecture

### Performance

## License

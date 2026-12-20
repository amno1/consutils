# cut


A GNU `cut` clone written in Common Lisp and SBCL. The project is called
`cons-cut`, however the generated binary is still called `cut`.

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

## Examples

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

## Differences from GNU

This is a prototype.

- `-w` takes only spaces and tabs as blanks, as GNU does in the C locale.
  GNU may count other blanks in a UTF-8 locale.
- `-c` selects bytes, as `-b`, and `-n` is accepted and ignored. The program
  does not decode multibyte characters.
- `cut -d: -f1- --complement`, with a line without delimiter in an input where
  another line has one, writes that line. GNU 9.12 writes an empty line.
- Fields with a single-byte `-d` are found from SIMD bit masks of where the
  delimiters are (AVX-512 or AVX2, through the kernels of cons-re). That is
  faster than GNU's `cut` on lines with some tens of bytes and a few selected
  fields, and slower on very short fields or when most of the line is written.
  `CUT_NO_SIMD=1` in the environment turns it off, and `-w` and `-b` never use
  it. Byte selection is within about 30% of GNU's.

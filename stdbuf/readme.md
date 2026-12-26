# stdbuf

## About

A clone of GNU `stdbuf` written in Common Lisp for SBCL, paired with its
`LD_PRELOAD` helper `libstdbuf.so`.

For usage of the `stdbuf` command see [the manual
page](https://man7.org/linux/man-pages/man1/stdbuf.1.html) installed on your
system or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#stdbuf-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `stdbuf`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Make the output of a command line buffered
$ seq 3 | stdbuf -oL cat
1
2
3

# No buffering at all, for the output and the error
$ stdbuf -o0 -e0 echo hi
hi
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:stdbuf 'function)`
lists them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Line buffer the output of a command
(sh:stdbuf '("echo" "hi") :output "L")
;; prints: hi
;; => 0

;; No buffering at all
(sh:stdbuf '("echo" "hi") :output "0" :error "0")
;; prints: hi
;; => 0
```

## Requirements

Linux on x86-64, SBCL, and a C compiler (`cc`) for `libstdbuf.so`. You will need
`conslib` cloned next to the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/stdbuf` and its `LD_PRELOAD` helper
`../bin/libstdbuf.so`.

The `stdbuf` file is a self-contained executable with the SBCL runtime embedded
and needs nothing else installed to run, apart from that helper.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output and exit status with GNU `stdbuf`.

```sh
make -C .. test-stdbuf
# or directly:
sh tests/test-gnu.sh ../bin/stdbuf
```

## Implementation Details

In order to get this to work, we use a small C `LD_PRELOAD` helper
in `stdbuf/src/libstdbuf.c` (GNU does the same). 

The reason is because that code runs **inside the program you're adjusting**,
not inside our `stdbuf`.

Buffering for `stdin`, `stdout` and `stderr` is a setting held by the C library
in each process's own memory. There's no system call to change another program's
buffering, so something inside that process has to call `setvbuf`. It works like
this:

1. Our Lisp `stdbuf` sets `_STDBUF_I`, `_STDBUF_O` and `_STDBUF_E` to the modes
   asked for, and adds `libstdbuf.so` to `LD_PRELOAD`.
2. It runs the command, which replaces the Lisp program.
3. The dynamic loader loads the helper into the command, and the helper's
   constructor calls `setvbuf` before `main` starts.

So the helper has to be a small shared library that any C program can load. SBCL
can build shared libraries, but Lisp code in one still needs the runtime and the
core. Every command ran under `stdbuf` would then load tens of megabytes, plus a
garbage collector with its own signal handlers, which could clash with the
program's.

The C version is about 80 lines with nothing to set up. GNU `stdbuf` works the
same way, with its own `libstdbuf.c`.

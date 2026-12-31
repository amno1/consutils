# consutils

*A GNU coreutils port in Common Lisp that doesn't cons. (Well, mostly.)*

## About

Consutils is an implementation of GNU coreutils for SBCL on Linux, written in
Common Lisp with SBCL and a touch of inlined assembly and SIMD instructions
where possible to achieve more speed.

This is SBCL only, unfortunately, since I use VOPs, assembly, sb-simd, and also
access the internal data vector of Lisp vectors which is SBCL specific.  With
all that in use, there was no point to use CFFI either. Instead I use direct
`sb-alien`/`sb-posix` syscalls too.

I had to use a small C `LD_PRELOAD` helper (`stdbuf/src/libstdbuf.c`) for
`stdbuf` to get it to work. It would be perhaps possible with SBCL as a shared
library too, but would be costly in terms of load time and memory, and more
complex to implement. GNU stdbuf does the same, nothing new we do there.

Currently all of `shellutils` (54 commands) are provided alongside heavily
optimized `basenc`, `cat`, `cut` and `wc`. The rest is planned over time. `grep`
and `sed` are not coreutils; they have repositories of their own, but they are
also staples of command line so they are also implemented. For each utility, GNU
behavior is replicated as closely as possible; the known differences are listed
in the `readme.md` of each utility. The CLI programs are meant to serve as
drop-in replacements; anything that differs, but not explicitly mentioned, is a
bug.

## Motivation

Why reimplement coreutils in Common Lisp if the existing C tools already do the
same thing? Isn't SBCL slower and heavier with huge saved-core executables?

Standalone SBCL executables do carry core image size and ~7 ms+ runtime startup
overhead on tiny one-shot invocations, though on sustained I/O and
SIMD/multithreaded workloads (`wc`, `cat`, `basenc`, `yes`) throughput matches
or exceeds GNU coreutils.

The real goal, however, is not merely to rewrite the binaries in another
language. While the UNIX philosophy works great interactively, complex pipelines
and shell scripts in loops pay process creation and teardown overhead (~1 ms per
fork/exec, plus runtime startup and pipe serialization). Exposing coreutils
directly as callable Lisp functions removes that overhead while giving us the
benefits of interactive debugging, stepping, and IDE completion.

I am fine with Bash, there was time in my life when I was writing lots of shell
scripts. I am though not a huge fan of shell syntax (nor Perl, C++, etc) —
overuse of punctuation and quoting rules makes complex scripts hard to
read. Python avoids some of that noise, yet tends to be slow and still ends up
cluttered with unnecessary punctuation. Common Lisp is cleaner to my eye, and on
SBCL it gives me native multithreading, an interactive debugger, a stepper, and
mature IDE tooling. Turning coreutils into composable Lisp functions let me
write scripts with the efficiency of an in-process library without giving up
drop-in CLI compatibility. As a bonus, any script can also be compiled to
machine code or even native executables, which is virtually impossible with
plain shell scripts. In other words, I see Common Lisp on SBCL as a better shell
for scripting purposes than Bash or Python.

## Quick Start

### Use from Lisp (`shellutils`)

Load `shellutils.asd` to load it without loading CLI option parsers:

```lisp
(asdf:load-system :shellutils)

(shellutils:basename "/usr/bin/sort")
;; => "sort"
(shellutils:uname :kernel-name t :machine t)
(shellutils:expr 2 "+" 3 "*" 4)
;; => 14
```

### Build Standalone or Bundled Executables

If you want to, you can build standalone executables, single BusyBox-style
multicall binary (`consutils`, 52 applets) and optional applet symlinks
(`bin/`):

```sh
make bundle     # builds ./bin/consutils
./bin/consutils --list
./bin/consutils basename /usr/bin/sort

make multicall  # creates ./bin/multi/<applet> -> ../consutils
```

Or build an individual utility from its directory when it provides a `makefile`:

```sh
make -C stat
./bin/stat --format="%s" readme.md
```

AVX-512 backends in `wc`, `cat`, and `basenc` target an SBCL have to be build
with AVX-512 `sb-simd` support which currently is only supported by SBCL-512
fork, falling back to AVX2 / scalar SWAR kernels if hardware does not support
AVX-512 or you use stock SBCL.

## Note about using consutils as Lisp functions

You can load consutils via shellutils system, and use them in programs and from
repl as any ordinary Lisp function, because that is what they are. Note that not
all makes sense to be used that way. Some of them, like basename or dirname are
pure functions implemented as programs. Others make sense to use only on other
programs. `Nohup` for example. I haven't implemented any guards against improper
usage, so if you try to use said `nohup` as a function on other function, or say
`yes` from repl, it might have unexpected results :). You can use both from
repl, just be sure how you use them. For example don't flood with `yes` because
it will make your repl unusable and don't invoke `nohup` on an a consutils
program run as a function because you will act on your Lisp image which
certainly isn't what you want. But you can call nohup from repl on another
process, that should work.

## Docs

Typically read man pages or GNU manual. However, for using as Lisp functions, I
have tried to make the interface uniform. Each program has a package of its own
which exports only its functions, so `(:use #:cat)` brings in `cat` and
`cat-string` and nothing from the command line. Load the system with the same
name, such as `(asdf:load-system :cat)`.

There are two forms: `program` and `program-string`. The first one prints its
result to a stream, by default *standard-output*. The second one returns a
string instead. For a program which reads text, `program-string` also takes the
text to read as a string.

The programs which write nothing have only the first form: `chroot`, `false`,
`link`, `nohup`, `pathchk`, `sleep`, `stdbuf`, `test` (`[`), `timeout`, `true`
and `unlink`. `sleep` is also a symbol in `cl`, so a package which uses `sleep`
has to shadow it.

For both variants of the function, the command line long options are turned into
keyword arguments. If you need to know which arguments a say `sed`or `grep` take,
look at the manual page or the GNU manual for the program in question, and simply
replace '--' with ':'. In case that an argument does not take a value, provide
't'. There are no `:help` or `:version`, since those belong to the command line.
Example:

CL-USER> (cat "readme.md" :number t)

## Requirements

Linux on x86-64 and SBCL. AVX-512 backends in `wc`, `cat`, `cut` and `basenc`
are used with the `sbcl-512` fork. With stock SBCL, `wc`, `cat` and `cut` use
AVX2 and `basenc` uses its portable code. Builds without SIMD fall back to
portable SWAR/scalar code. `stdbuf` also needs a C compiler (`cc`) for its
`LD_PRELOAD` helper `libstdbuf.so`.

`wc`, and with it the default bundle, also needs
[Quicklisp](https://www.quicklisp.org/) installed in `~/quicklisp`, for
[`with-user-abort`](https://github.com/compufox/with-user-abort). Install the
library once from a REPL that has Quicklisp loaded:

```lisp
(ql:quickload "with-user-abort")
```

You will need `conslib`, `sb-notify` for `tail`, and (for `cut`, `head`, `nl`,
`tac`, `tail` and utilities using Unicode character classes) `cons-re` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
this directory, in the same parent.

## Building

From the repository root, `make` (default target `bundle`) builds
`bin/consutils` and `bin/libstdbuf.so`. It uses `~/repos/sbcl-512/run-sbcl.sh`
when present, and stock `sbcl` otherwise; `make LISP=/path/to/sbcl` picks
another SBCL build.

```sh
make            # builds ./bin/consutils and ./bin/libstdbuf.so
make multicall  # creates ./bin/multi/<applet> symlinks
make programs   # builds all standalone binaries into ./bin/
make build-cat  # builds a single standalone binary (e.g. ./bin/cat)
make clean      # removes bundle build artifacts
make clean-all  # removes bundle and standalone binaries
```

## Testing

`make test` runs the `:shellutils` Lisp test suite, `stty`/`who` parity tests,
and bundle smoke tests. Per-utility tests run via `make test-<prog>` (and
`make test-all` runs every suite).

```sh
make test
make test-cat   # CAT_TEST_MODE=quick|full
make test-all
```

## Performance

In general performance is OK, in some places even better than GNU coreutils,
notably wc, cat and basenc if you have simd. Both AVX2 and AVX-512 are currently
faster than GNU implementations. Wordcount lacks one option, -L, but all the
rest should now be implemented. Implemented utils should implement 100% of GNU
parity. It is definitely possible that some flag somewhere is missed. Report a
bug. If you use these as functions from your repl or programmatically in the
code, I believe this is the fastest wc, base32/64 and cat in the world currently
(until someone LLMs it in Rust or C++ :)).

When it comes to standalone utilities, SBCL startup time is ~7 ms on my machine
where C utilities need only ~0.2 ~1 ms depending on which one. Unless there is
enough work to compensate for startup time, GNU coreutils are faster as
standalone one-shot processes and should be preferred. However, the purpose is
to load and only those systems you need, or entire shellutils if you want, as a
library and write your scripts as Common Lisp scripts instead of shell scripts
if you can.

In some places, consutils are notably slower, not because we can't do better,
but because I haven't had time to replace the generic Lisp implementation for
something better, notably `factor` program. The implemented algorithm is the one
from GNU factor, but there are other known algorithms which could be used in
some places that are more SIMD-friendly and faster. Will I optimize it depends,
I have personally never used GNU factor for anything, so I am not sure.


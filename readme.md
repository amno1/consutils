# consutils

*A GNU coreutils port in Common Lisp that doesn't cons. (Well, mostly.)*

## About

Consutils is an implementation of GNU coreutils for SBCL on Linux, written in
Common Lisp with SBCL with touch of inlined assembly and SIMD instructions where
needed. This is SBCL only, unfortunately, since I use VOPs, assembly, sb-simd,
and also access the internal data vector of Lisp vectors which is SBCL specific.
With all that in use, there was no point to use CFFI either. Instead I use direct
`sb-alien`/`sb-posix` syscalls too.

I had to use a small C `LD_PRELOAD` helper (`stdbuf/src/libstdbuf.c`) for
`stdbuf` to get it to work, so this is Linux only too. That part shouldn't be
hard to implement for win32 or MacOS, but I haven't done it yet.

Currently all of `shellutils` (44 commands across 43 directories, plus a
programmatic `:shellutils` ASDF system) are provided alongside heavily optimized
`basenc`, `cat` and `wc`. The rest is planned over time. `grep` and `sed`
are not coreutils; they have repositories of their own next to this one. For each
utility, GNU behavior is replicated as closely as possible; the known
differences are listed in the `readme.md` of each utility. The CLI programs are
meant to serve as drop-in replacements; anything else that differs is a bug.

## Motivation

Why reimplement coreutils in Common Lisp if the existing C tools already do the
same thing? Isn't SBCL slower and heavier with huge saved-core executables?

Standalone SBCL executables do carry core image size and ~7 ms+ runtime startup
overhead on tiny one-shot invocations, though on sustained I/O and
SIMD/multithreaded workloads (`wc`, `cat`, `basenc`, `yes`) throughput matches
or exceeds GNU coreutils. But, more importantly, the real goal is not merely to
rewrite the binaries in another language. While the UNIX philosophy works great
interactively, complex pipelines and shell scripts in loops pay process creation
and teardown overhead (~1 ms per fork/exec, plus runtime startup and pipe
serialization). Exposing coreutils directly as callable Lisp functions removes
that overhead while giving us the benefits of interactive debugging, stepping,
and IDE completion.

I am fine with Bash, there was time in my life when I was writing lots of shell
script. I am though not a huge fan of shell syntax (nor Perl, C++, etc) —
overuse of punctuation and quoting rules makes complex scripts hard to
read. Python avoids some of that noise, yet tends to be slow and still ends up
cluttered with unnecessary punctuation. Common Lisp is cleaner to my eye, and on
SBCL it gives me native multithreading, an interactive debugger, a stepper, and
mature IDE tooling. Turning coreutils into composable Lisp functions let me
write scripts with the efficiency of an in-process library without giving up
drop-in CLI compatibility. As a bonus, any script can also be compiled to
machine code or even native executables, which is virtually impossible with
plain shell scripts. In other words, I see Common Lisp on SBCL as a better shell
for scripting purposes than Bash.

## Quick Start

### Use from Lisp (`shellutils`)

Load `shellutils.asd` to bring in the programmatic `:api` layers (without
loading CLI option parsers):

```lisp
(require :asdf)
(asdf:load-asd (truename "shellutils.asd"))
(asdf:load-system "shellutils")

(shellutils:basename "/usr/bin/sort")
;; => "sort"
(shellutils:uname :kernel-name t :machine t)
(shellutils:expr 2 "+" 3 "*" 4)
;; => 14
```

### Build Standalone or Bundled Executables

Build a single BusyBox-style multicall binary (`consutils`, 49 applets) and
optional applet symlinks (`bin/`):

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

## Use as a library

### Performance

In general performance is OK, in some places even better than GNU coreutils,
notably wc, cat and basenc if you have simd, both AVX2 and AVX-512 are
currently faster than GNU implementations. Wordcount does less than wc though
(no Unicode white-spaces), but cat and basenc implement 100% of GNU parity. If
you use these as functions from your repl or programmatically in the code, I
believe this is the fastest wc, base32/64 and cat in the world currently
(until someone LLMs is it in Rust or C++).

When it comes to standalone utilities, SBCL startup time is ~7 ms on my machine
where C utilities need only ~0.2 ~1 ms depending on which. Unless there is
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


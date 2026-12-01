#!/bin/sh
# tests/bench/make-data.sh -- the input files of the CLI cases, in tests/bench/data/.
#
# Random bytes from a fixed seed, so every machine encodes the same input.
set -e
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
LISP="${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}"
[ -x "$LISP" ] || LISP=$(command -v sbcl || echo sbcl)
data="$here/data"
mkdir -p "$data"
"$LISP" --noinform --no-userinit --non-interactive --load "$here/make-data.cl" -- "$data"
# the C shim for the decode cases
(cd "$here" && cc -O2 -shared -fPIC shim.c -lsimdutf -o libb64shim.so)
ls -l "$data"

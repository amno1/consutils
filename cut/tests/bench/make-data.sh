#!/bin/sh
# tests/bench/make-data.sh -- generate input files for cut 3x3 benchmarks.
#
# Deterministic data from fixed seeds, so every machine cuts the same input.
set -e
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
LISP="${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}"
[ -x "$LISP" ] || LISP=$(command -v sbcl || echo sbcl)
data="$here/data"
mkdir -p "$data"
"$LISP" --noinform --no-userinit --non-interactive --load "$here/make-data.cl" -- "$data"
ls -lh "$data"

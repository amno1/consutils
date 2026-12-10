#!/bin/sh
# wc/tests/bench/make-data.sh -- build test corpora and ~64 MiB benchmark files in data/.
set -eu
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
LISP="${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}"
[ -x "$LISP" ] || LISP=$(command -v sbcl || echo sbcl)
data="$here/data"
mkdir -p "$data"
"$LISP" --noinform --no-userinit --non-interactive \
    --load "$here/make-data.cl" -- "$data" "$@"
ls -lh "$data"

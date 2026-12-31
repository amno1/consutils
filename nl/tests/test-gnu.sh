#!/bin/sh
# test-gnu.sh -- run test-gnu.cl
set -eu
DIR=$(cd "$(dirname "$0")" && pwd)
LISP="${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}"
[ -x "$LISP" ] || LISP=$(command -v sbcl || echo sbcl)
exec "$LISP" --noinform --no-userinit --non-interactive --load "$DIR/test-gnu.cl" -- "$@"

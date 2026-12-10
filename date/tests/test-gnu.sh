#!/bin/sh
set -eu
DIR=$(cd "$(dirname "$0")" && pwd)
LISP="${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}"
[ -x "$LISP" ] || LISP=$(command -v sbcl || echo sbcl)
"$LISP" --noinform --no-userinit --non-interactive --load "$DIR/test-unit.cl"
exec "$LISP" --noinform --no-userinit --non-interactive --load "$DIR/test-gnu.cl" -- "$@"

#!/bin/sh
set -eu
DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$DIR/../.." && pwd)"
LISP="${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}"
if [ ! -x "$LISP" ]; then
    LISP="sbcl"
fi
STTY_BIN="${1:-$ROOT/bin/stty}"
exec "$LISP" --noinform --no-userinit --non-interactive --load "$DIR/test-stty.cl" -- "$STTY_BIN"

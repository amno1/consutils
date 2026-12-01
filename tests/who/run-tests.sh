#!/bin/sh
set -eu
DIR="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$DIR/../.." && pwd)"
LISP="${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}"
if [ ! -x "$LISP" ]; then
    LISP="sbcl"
fi
BUNDLE="${1:-$ROOT/consutils}"
exec "$LISP" --noinform --no-userinit --non-interactive --eval '(require :asdf)' --load "$DIR/test-who.cl" -- "$BUNDLE"

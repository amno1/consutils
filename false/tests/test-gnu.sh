#!/bin/sh
OURS=${1:-$(dirname "$0")/../../bin/false}
case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac
GNU=/usr/bin/false
export LC_ALL=C
W=$(mktemp -d "${TMPDIR:-/tmp}/false-test.XXXXXX"); trap 'rm -rf "$W"' EXIT
pass=0; fail=0

check() {
    "$GNU" "$@" >"$W/g.out" 2>"$W/g.err"; echo $? >"$W/g.rc"
    "$OURS" "$@" >"$W/o.out" 2>"$W/o.err"; echo $? >"$W/o.rc"
    sed "s|$GNU|false|g" "$W/g.out" >"$W/go"
    sed "s|$OURS|false|g" "$W/o.out" >"$W/oo"
    if cmp -s "$W/go" "$W/oo" && cmp -s "$W/g.err" "$W/o.err" && cmp -s "$W/g.rc" "$W/o.rc"; then
        pass=$((pass+1))
    else
        fail=$((fail+1)); echo "FAIL: false $*"
        diff "$W/go" "$W/oo" | head -5
        diff "$W/g.rc" "$W/o.rc" | head -3
    fi
}

check
check foo
check -x
check --foo
check --he
check --ve
check --
check -- --help
check --help extra
check extra --help
check --version extra
POSIXLY_CORRECT=1 "$OURS" --help >"$W/o.out" 2>"$W/o.err"; rc=$?
[ "$rc" = 1 ] && [ -s "$W/o.out" ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: POSIXLY_CORRECT --help"; }

# --help and --version text + exit status 1
"$OURS" --help >"$W/h.out" 2>"$W/h.err"; rc=$?
[ "$rc" = 1 ] && grep -q '^Usage: ' "$W/h.out" && [ ! -s "$W/h.err" ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: --help"; }

"$OURS" --version >"$W/v.out" 2>"$W/v.err"; rc=$?
[ "$rc" = 1 ] && grep -q 'false (' "$W/v.out" && [ ! -s "$W/v.err" ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: --version"; }

echo "$pass passed, $fail failed"
[ "$fail" = 0 ]

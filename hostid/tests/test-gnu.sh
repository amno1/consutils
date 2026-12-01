#!/bin/sh
OURS=${1:-$(dirname "$0")/../../bin/hostid}
case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac
GNU=/usr/bin/hostid
export LC_ALL=C
W=$(mktemp -d "${TMPDIR:-/tmp}/hostid-test.XXXXXX"); trap 'rm -rf "$W"' EXIT
pass=0; fail=0

check() {
    "$GNU" "$@" >"$W/g.out" 2>"$W/g.err"; echo $? >"$W/g.rc"
    "$OURS" "$@" >"$W/o.out" 2>"$W/o.err"; echo $? >"$W/o.rc"
    sed "s|$GNU|hostid|g" "$W/g.err" >"$W/ge"
    sed "s|$OURS|hostid|g" "$W/o.err" >"$W/oe"
    if cmp -s "$W/g.out" "$W/o.out" && cmp -s "$W/ge" "$W/oe" && cmp -s "$W/g.rc" "$W/o.rc"; then
        pass=$((pass+1))
    else
        fail=$((fail+1)); echo "FAIL: hostid $*"
        diff "$W/g.out" "$W/o.out" | head -3
        diff "$W/ge" "$W/oe" | head -5
        diff "$W/g.rc" "$W/o.rc" | head -3
    fi
}

check
check --
check extra
check -- extra
check -- -x
check -x
check --foo
check --help=1
check --version=1
"$GNU" extra --help >/dev/null 2>&1; grc=$?
"$OURS" extra --help >/dev/null 2>&1; orc=$?
[ "$grc" = "$orc" ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: permuted --help ($grc vs $orc)"; }

POSIXLY_CORRECT=1 "$GNU" extra --help >"$W/g.out" 2>"$W/g.err"; echo $? >"$W/g.rc"
POSIXLY_CORRECT=1 "$OURS" extra --help >"$W/o.out" 2>"$W/o.err"; echo $? >"$W/o.rc"
sed "s|$GNU|hostid|g" "$W/g.err" >"$W/ge"
sed "s|$OURS|hostid|g" "$W/o.err" >"$W/oe"
cmp -s "$W/g.out" "$W/o.out" && cmp -s "$W/ge" "$W/oe" && cmp -s "$W/g.rc" "$W/o.rc" && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: POSIXLY_CORRECT extra --help"; }

for flag in --help --he --version --ve; do
    "$OURS" "$flag" >"$W/out" 2>"$W/err"; rc=$?
    [ "$rc" = 0 ] && [ -s "$W/out" ] && [ ! -s "$W/err" ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: $flag"; }
done
"$OURS" --help | head -1 | grep -q '^Usage: ' && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: help header"; }
"$OURS" --version | grep -q 'hostid (' && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: version text"; }

echo "$pass passed, $fail failed"
[ "$fail" = 0 ]

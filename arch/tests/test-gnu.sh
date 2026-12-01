#!/bin/sh
OURS=${1:-$(dirname "$0")/../../bin/arch}
case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac
export LC_ALL=C
pass=0; fail=0

check_eq() {
    if [ "$1" = "$2" ]; then pass=$((pass+1))
    else fail=$((fail+1)); echo "FAIL ($3): expected '$2', got '$1'"; fi
}

# 1. Default output matches uname -m
out=$("$OURS")
rc=$?
exp=$(/usr/bin/uname -m)
check_eq "$rc" "0" "default rc"
check_eq "$out" "$exp" "default output"

# 2. --help and --version (plus abbreviations)
for flag in --help --he --version --ve; do
    "$OURS" "$flag" >/dev/null 2>&1
    check_eq "$?" "0" "$flag rc"
done
"$OURS" --help | head -1 | grep -q "^Usage: " && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: --help header"; }
"$OURS" --version | grep -q "arch (" && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: --version text"; }

# 3. Error cases (all must exit 1 and match GNU getopt diagnostics)
W=$(mktemp -d "${TMPDIR:-/tmp}/arch-test.XXXXXX"); trap 'rm -rf "$W"' EXIT

run_err() {
    "$OURS" "$@" >"$W/out" 2>"$W/err"; rc=$?
    [ "$rc" = "1" ] && [ ! -s "$W/out" ]
}

for bad in -m -x --foo --help=1 --version=1; do
    if run_err "$bad"; then pass=$((pass+1)); else fail=$((fail+1)); echo "FAIL: $bad"; fi
done

if run_err extra && grep -q "arch: extra operand 'extra'" "$W/err"; then
    pass=$((pass+1))
else
    fail=$((fail+1)); echo "FAIL: extra operand"
fi

if run_err -- extra && grep -q "arch: extra operand 'extra'" "$W/err"; then
    pass=$((pass+1))
else
    fail=$((fail+1)); echo "FAIL: -- extra"
fi

if run_err -- -m && grep -q "arch: extra operand '-m'" "$W/err"; then
    pass=$((pass+1))
else
    fail=$((fail+1)); echo "FAIL: -- -m"
fi

if run_err extra --help && [ "$("$OURS" extra --help 2>/dev/null; echo $?)" = "0" ] 2>/dev/null; then
    :
fi
# Permuted --help succeeds without POSIXLY_CORRECT; fails with POSIXLY_CORRECT=1
"$OURS" extra --help >/dev/null 2>&1
check_eq "$?" "0" "permuted --help"
POSIXLY_CORRECT=1 "$OURS" extra --help >/dev/null 2>&1
check_eq "$?" "1" "POSIXLY_CORRECT extra --help"

echo "$pass passed, $fail failed"
[ "$fail" = 0 ]

#!/bin/sh
OURS=${1:-$(dirname "$0")/../../bin/link}
case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac
GNU=/usr/bin/link
export LC_ALL=C
W=$(mktemp -d "${TMPDIR:-/tmp}/link-test.XXXXXX"); trap 'rm -rf "$W"' EXIT
pass=0; fail=0

check() {
    "$GNU" "$@" >"$W/g.out" 2>"$W/g.err"; echo $? >"$W/g.rc"
    "$OURS" "$@" >"$W/o.out" 2>"$W/o.err"; echo $? >"$W/o.rc"
    sed "s|$GNU|link|g" "$W/g.err" >"$W/ge"
    sed "s|$OURS|link|g" "$W/o.err" >"$W/oe"
    if cmp -s "$W/g.out" "$W/o.out" && cmp -s "$W/ge" "$W/oe" && cmp -s "$W/g.rc" "$W/o.rc"; then
        pass=$((pass+1))
    else
        fail=$((fail+1)); echo "FAIL: link $*"
        diff "$W/g.out" "$W/o.out" | head -3
        diff "$W/ge" "$W/oe" | head -5
        diff "$W/g.rc" "$W/o.rc" | head -3
    fi
}

# 1. CLI and error diagnostics
check
check one
check a b c
check -x
check --foo
check --help=1
check --version=1
check "$W/no_src" "$W/no_dst"
check "$W/has space" "$W/dst'q"
check "" "$W/dst"

# Permuted --help vs POSIXLY_CORRECT
"$GNU" a b --help >/dev/null 2>&1; grc=$?
"$OURS" a b --help >/dev/null 2>&1; orc=$?
[ "$grc" = "$orc" ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: permuted --help ($grc vs $orc)"; }

POSIXLY_CORRECT=1 "$GNU" a b --help >"$W/g.out" 2>"$W/g.err"; echo $? >"$W/g.rc"
POSIXLY_CORRECT=1 "$OURS" a b --help >"$W/o.out" 2>"$W/o.err"; echo $? >"$W/o.rc"
sed "s|$GNU|link|g" "$W/g.err" >"$W/ge"
sed "s|$OURS|link|g" "$W/o.err" >"$W/oe"
cmp -s "$W/g.out" "$W/o.out" && cmp -s "$W/ge" "$W/oe" && cmp -s "$W/g.rc" "$W/o.rc" && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: POSIXLY_CORRECT a b --help"; }

# 2. Functional hardlink creation, inode match, and EEXIST / EISDIR errors
printf 'hello\n' >"$W/src"
"$OURS" "$W/src" "$W/dst" >"$W/out" 2>"$W/err"; rc=$?
if [ "$rc" = 0 ] && [ ! -s "$W/out" ] && [ ! -s "$W/err" ] && [ "$(stat -c %i "$W/src")" = "$(stat -c %i "$W/dst")" ]; then
    pass=$((pass+1))
else
    fail=$((fail+1)); echo "FAIL: create hardlink"
fi

# Existing destination fails identically (EEXIST)
check "$W/src" "$W/dst"

# Linking a directory fails identically (EPERM)
mkdir "$W/dir"
check "$W/dir" "$W/dir_link"

# -- allows dash-prefixed filenames
printf 'dash\n' >"$W/-f"
(cd "$W" && "$OURS" -- "-f" "-g") && [ "$(stat -c %i "$W/-f")" = "$(stat -c %i "$W/-g")" ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: -- -f -g"; }

# --help and --version
for flag in --help --he --version --ve; do
    "$OURS" "$flag" >"$W/out" 2>"$W/err"; rc=$?
    [ "$rc" = 0 ] && [ -s "$W/out" ] && [ ! -s "$W/err" ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: $flag"; }
done
"$OURS" --help | head -1 | grep -q '^Usage: ' && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: help header"; }
"$OURS" --version | grep -q 'link (' && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: version text"; }

echo "$pass passed, $fail failed"
[ "$fail" = 0 ]

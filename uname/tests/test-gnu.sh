#!/bin/sh
# Compare the uname program (argument 1) with the installed GNU uname for a
# list of command lines: stdout, stderr and exit status must agree (the
# program path in getopt-style messages is normalised).
OURS=${1:-$(dirname "$0")/../../bin/uname}
case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac
GNU=$(command -v uname); [ "$GNU" = "$OURS" ] && GNU=/usr/bin/uname
export LC_ALL=C
W=$(mktemp -d "${TMPDIR:-/tmp}/uname-test.XXXXXX"); trap 'rm -rf "$W"' EXIT
pass=0; fail=0
check () {
    "$GNU" "$@" > $W/g.out 2> $W/g.err; echo $? > $W/g.rc
    "$OURS" "$@" > $W/o.out 2> $W/o.err; echo $? > $W/o.rc
    sed "s|$GNU|uname|g" $W/g.err > $W/g.e; sed "s|$OURS|uname|g" $W/o.err > $W/o.e
    if cmp -s $W/g.out $W/o.out && cmp -s $W/g.e $W/o.e && cmp -s $W/g.rc $W/o.rc; then pass=$((pass+1))
    else fail=$((fail+1)); echo "FAIL: uname $*"; diff $W/g.out $W/o.out | head -3; diff $W/g.e $W/o.e | head -3; fi
}
check
for o in -a -A -s -n -r -v -m -p -i -o -sn -nr -rv -vm -mpio -snrvmpio -a\ -A -A\ -a -a\ -s -A\ -s -s\ -a \
         --all --kernel-name --nodename --kernel-release --kernel-version --machine --processor \
         --hardware-platform --operating-system --kernel --node --oper --mach --hard --proc \
         -x -sx --foo --all=1 --kernel-name=x --version-x --h -- -s\ -- extra -s\ extra a\ b -- extra; do
    check $o
done
# --help and --version have their own text (this is not GNU uname): just succeed
"$OURS" --help | head -1 | grep -q '^Usage: ' && "$OURS" --version | grep -q uname && "$OURS" --ve | grep -q uname && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: help/version"; }
# arch mode: the same binary under the name arch
cp "$OURS" $W/arch
if [ "$($W/arch)" = "$(uname -m)" ] && "$W/arch" --help | head -1 | grep -q Usage; then pass=$((pass+1)); else fail=$((fail+1)); echo "FAIL: arch mode"; fi
echo "$pass passed, $fail failed"; [ $fail = 0 ]

#!/bin/sh
# Compare the order of wc's output and messages with the installed GNU wc.
#
#   sh tests/test-gnu.sh ../bin/wc
#
# For the same command line, what goes to one file from standard output and
# standard error together, and the exit status, must be identical.

OURS=${1:-$(dirname "$0")/../../bin/wc}

case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac

GNU=$(command -v wc)
[ "$GNU" = "$OURS" ] && GNU=/usr/bin/wc
WORK=$(mktemp -d "${TMPDIR:-/tmp}/wc-test.XXXXXX") || exit 1
trap 'rm -rf "$WORK"' EXIT
export LC_ALL=C

cd "$WORK" || exit 1
printf 'one line\n' > one
printf 'two\nlines here\n' > two
mkdir dir
printf 'one\0nope\0two\0' > names
printf 'one\0dir\0two\0' > namesdir

pass=0
fail=0

# compare PROGRAM NAME REDIRECT ARGS...   (REDIRECT is closed or one)
compare () {
    prog=$1; out=$2; from=$3; shift 3
    if [ "$from" = closed ]; then
        "$prog" "$@" > "$out" 2>&1 <&-
    else
        "$prog" "$@" > "$out" 2>&1 < one
    fi
    echo $? >> "$out"
    # The program names itself differently in diagnostics.
    sed "s|$prog|wc|g" "$out" > "$out.n"
}

# check REDIRECT ARGS...
check () {
    from=$1; shift
    compare "$GNU" gnu "$from" "$@"
    compare "$OURS" ours "$from" "$@"
    if cmp -s gnu.n ours.n; then
        pass=$((pass + 1))
    else
        fail=$((fail + 1))
        echo "FAIL: wc $* ($from)"
    fi
}

check one one nope two
check one nope one nope
check one one dir two
check one dir
check one one - nope
check one -l one nope two
check one -c one dir two
check one -m -w one nope two
check one -m -w nope one two
check one nope one two
check one nope dir one
check one nope nope
check closed - one two
check one --total=always one nope
check one --total=only one nope two
check one --total=never one dir two
check one --files0-from=names
check one --files0-from=namesdir
check closed one - two
check closed -
check closed

echo "wc: $pass passed, $fail failed"
[ "$fail" = 0 ]

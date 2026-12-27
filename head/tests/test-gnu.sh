#!/bin/sh
# Compare the head program (argument 1) with the installed GNU head.
#
#   sh tests/test-gnu.sh ../bin/head
#
# For the same command line the output, the diagnostics, the exit status and
# what is left of standard input must be identical.

OURS=${1:-$(dirname "$0")/../../bin/head}

case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac

GNU=$(command -v head)
[ "$GNU" = "$OURS" ] && GNU=/usr/bin/head
WORK=$(mktemp -d "${TMPDIR:-/tmp}/head-test.XXXXXX") || exit 1
trap 'rm -rf "$WORK"' EXIT
export LC_ALL=C

cd "$WORK" || exit 1
: > empty
printf '\n' > newline
printf 'one line\n' > one
printf 'no newline at end' > nonl
printf 'a\n\nb\n\n\nc\nd' > blanks
"$GNU" -c 3000 /dev/zero | tr '\0' '\n' > onlynl
printf 'a\0bb\0\0ccc\0d' > nuls
seq 1 40000 > numbers
"$GNU" -c 200000 /dev/zero | tr '\0' x > long
{ cat long; echo; echo short; cat long; printf '\ntail'; } > longlines
"$GNU" -c 300000 /dev/urandom > random
mkdir adir
printf 'name with space\n' > 'a b'

FILES="empty newline one nonl blanks onlynl nuls numbers longlines random"

pass=0
fail=0

# report LABEL: compare the files gnu.* and ours.*
report () {
    sed "s|$GNU|head|g" gnu.err > gnu.err.n
    sed "s|$OURS|head|g" ours.err > ours.err.n
    if cmp -s gnu.out ours.out && cmp -s gnu.err.n ours.err.n &&
       cmp -s gnu.rc ours.rc; then
        pass=$((pass + 1))
    else
        fail=$((fail + 1))
        echo "FAIL: $1"
        if [ $fail -le 8 ]; then
            diff gnu.err.n ours.err.n | "$GNU" -n 6
            cmp gnu.out ours.out
            echo "rc: $(cat gnu.rc) $(cat ours.rc)"
        fi
    fi
}

# args ARGS...: run both with ARGS and nothing on standard input
args () {
    "$GNU" "$@" < /dev/null > gnu.out 2> gnu.err; echo $? > gnu.rc
    "$OURS" "$@" < /dev/null > ours.out 2> ours.err; echo $? > ours.rc
    report "head $*"
}

# file INPUT ARGS...: standard input is a file; also compare what is left of it
file () {
    in=$1; shift
    { "$GNU" "$@" 2> gnu.err; echo $? > gnu.rc; cat; } < "$in" > gnu.out
    { "$OURS" "$@" 2> ours.err; echo $? > ours.rc; cat; } < "$in" > ours.out
    report "head $* < $in"
}

# output INPUT ARGS...: as file, but what is left of standard input may differ
output () {
    in=$1; shift
    "$GNU" "$@" < "$in" > gnu.out 2> gnu.err; echo $? > gnu.rc
    "$OURS" "$@" < "$in" > ours.out 2> ours.err; echo $? > ours.rc
    report "head $* < $in"
}

# piped INPUT ARGS...: standard input is a pipe
piped () {
    in=$1; shift
    cat "$in" | { "$GNU" "$@" 2> gnu.err; echo $? > gnu.rc; } > gnu.out
    cat "$in" | { "$OURS" "$@" 2> ours.err; echo $? > ours.rc; } > ours.out
    report "cat $in | head $*"
}

# slow INPUT ARGS...: the input comes through a pipe in two parts
slow () {
    in=$1; shift
    { cat "$in"; sleep 0.1; cat "$in"; } |
        { "$GNU" "$@" 2> gnu.err; echo $? > gnu.rc; } > gnu.out
    { cat "$in"; sleep 0.1; cat "$in"; } |
        { "$OURS" "$@" 2> ours.err; echo $? > ours.rc; } > ours.out
    report "slow $in | head $*"
}

echo "$pass passed, $fail failed"
[ $fail -eq 0 ]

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

# When head -n -N has nothing to print, GNU head leaves a file partly read.
for f in $FILES; do
    for n in 0 1 2 5 10 1000 -0 -1 -2 -5 -1000 -100000; do
        case $n in -[1-9]*) output "$f" -n "$n" ;; *) file "$f" -n "$n" ;; esac
        piped "$f" -n "$n"
        file "$f" ---presume-input-pipe -n "$n"
    done
    for c in 0 1 5 4096 65537 1000000 -0 -1 -5 -4096 -65537 -1000000; do
        file "$f" -c "$c"
        piped "$f" -c "$c"
        file "$f" ---presume-input-pipe -c "$c"
    done
    for n in 1 3 -1 -3; do
        output "$f" -z -n "$n"
        piped "$f" -z -n "$n"
    done
done

# What is left of a file when there is something to print.
for n in -1 -5 -5000; do
    file numbers -n "$n"
done

for n in 1 5000 -1 -5000 -90000; do
    slow numbers -n "$n"
    slow numbers -c "$n"
done

# The first part of a pipe must be all that is taken from it.
printf 'abcdefgh' | { "$GNU" -c 3 > /dev/null; cat; } > gnu.out
printf 'abcdefgh' | { "$OURS" -c 3 > /dev/null; cat; } > ours.out
: > gnu.err; : > ours.err; echo 0 > gnu.rc; echo 0 > ours.rc
report "head -c 3 leaves the rest of a pipe"

for size in 1b 1kB 1K 1KiB 1k 1MB 1M 1m K b +3 ' 4' 0x10 010 1bB 1B 1Q \
            99999999999999999999 -99999999999999999999 -1K -K '' x 1x -x --1; do
    args -c "$size" numbers
    args -n "$size" numbers
done

for old in -1 -5 -3c -2k -1b -1m -4l -5q -5v -3z -2cq -1kl -0 -1x -10f; do
    args $old numbers
    args $old numbers one
done

args one
args one nonl empty
args -q one nonl
args --quiet --silent one nonl
args -v one
args -v empty empty
args one nope nonl
args nope one
args adir one
args -n 1 adir
args -c -1 adir
args -v 'a b' one
args --lines=2 numbers
args --bytes=7 numbers
args --lin=2 --verb numbers
args --zero-terminated -n 1 nuls
args numbers -n 2
args -n 1 -n 3 numbers
args -c 2 -n 2 numbers
args -n -2 -n 2 numbers
args -- -n
args -n
args -c
args --lines
args -Z one
args --nothing one
args -n 1 -5 one
args -n 2 /proc/version
args -c -3 /proc/version
args -n -1 /proc/version

piped numbers -
piped numbers -v
piped numbers -n 2 - one -
piped numbers -c 3 one -
file numbers -v
file numbers -n 2 - -

# A short output fails when GNU head flushes it, with other words.
"$GNU" -n 100000 numbers > /dev/full 2> gnu.err; echo $? > gnu.rc
"$OURS" -n 100000 numbers > /dev/full 2> ours.err; echo $? > ours.rc
: > gnu.out; : > ours.out
report "head -n 100000 numbers > /dev/full"

"$GNU" -c -1 numbers > /dev/full 2> gnu.err; echo $? > gnu.rc
"$OURS" -c -1 numbers > /dev/full 2> ours.err; echo $? > ours.rc
report "head -c -1 numbers > /dev/full"

"$GNU" numbers <&- > gnu.out 2> gnu.err; echo $? > gnu.rc
"$OURS" numbers <&- > ours.out 2> ours.err; echo $? > ours.rc
report "head numbers with standard input closed"

# The count must hold whichever way the copy is made: by splicing through a pipe
# when appending, into a pipe, and with sendfile into /dev/null.  What is left
# of the input shows how much was taken.
"$GNU" -c 5000000 /dev/urandom > big
: > gnu.err; : > ours.err; echo 0 > gnu.rc; echo 0 > ours.rc
for c in 0 1 40000 1048576 3000001 6000000; do
    : > gnu.out; : > ours.out
    { "$GNU" -c $c >> gnu.out; cat >> gnu.out; } < big
    { "$OURS" -c $c >> ours.out; cat >> ours.out; } < big
    report "head -c $c >> out"
    { "$GNU" -c $c | cat; cat; } < big > gnu.out
    { "$OURS" -c $c | cat; cat; } < big > ours.out
    report "head -c $c | cat"
    { "$GNU" -c $c > /dev/null; cat; } < big > gnu.out
    { "$OURS" -c $c > /dev/null; cat; } < big > ours.out
    report "head -c $c > /dev/null"
    cat big | { "$GNU" -c $c | cat; cat; } > gnu.out
    cat big | { "$OURS" -c $c | cat; cat; } > ours.out
    report "cat big | head -c $c | cat"
done

echo "$pass passed, $fail failed"
[ $fail -eq 0 ]

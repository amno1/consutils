#!/bin/sh
# Compare the tty program (argument 1) with the installed GNU tty: output,
# diagnostics and exit status must agree.  Needs script(1) for the cases
# with a real terminal.
OURS=${1:-$(dirname "$0")/../../bin/tty}
case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac
GNU=$(command -v tty)
[ "$GNU" = "$OURS" ] && GNU=/usr/bin/tty
WORK=$(mktemp -d "${TMPDIR:-/tmp}/tty-test.XXXXXX") || exit 1
trap 'rm -rf "$WORK"' EXIT
export LC_ALL=C
pass=0; fail=0

norm () { sed "s|$GNU|tty|g; s|$OURS|tty|g" "$1"; }

# check LABEL STDIN ARGS...   (STDIN: null, pipe, file, closed)
check () {
    label=$1; kind=$2; shift 2
    for who in gnu ours; do
        prog=$GNU; [ $who = ours ] && prog=$OURS
        case $kind in
            null)   "$prog" "$@" < /dev/null > $WORK/$who.out 2> $WORK/$who.err ;;
            pipe)   echo x | "$prog" "$@" > $WORK/$who.out 2> $WORK/$who.err ;;
            file)   "$prog" "$@" < $WORK/f > $WORK/$who.out 2> $WORK/$who.err ;;
            closed) "$prog" "$@" <&- > $WORK/$who.out 2> $WORK/$who.err ;;
            full)   "$prog" "$@" < /dev/null > /dev/full 2> $WORK/$who.err ;;
        esac
        echo $? > $WORK/$who.rc
        [ -f $WORK/$who.out ] || : > $WORK/$who.out
        norm $WORK/$who.err > $WORK/$who.err.n
    done
    if cmp -s $WORK/gnu.out $WORK/ours.out && cmp -s $WORK/gnu.err.n $WORK/ours.err.n && cmp -s $WORK/gnu.rc $WORK/ours.rc; then
        pass=$((pass + 1))
    else
        fail=$((fail + 1)); echo "FAIL: $label [$kind] tty $*  (rc gnu=$(cat $WORK/gnu.rc) ours=$(cat $WORK/ours.rc))"
        diff $WORK/gnu.err.n $WORK/ours.err.n | head -4; diff $WORK/gnu.out $WORK/ours.out | head -4
    fi
}

# the same, on a pseudo-terminal
check_tty () {
    label=$1; shift
    for who in gnu ours; do
        prog=$GNU; [ $who = ours ] && prog=$OURS
        script -qec "$prog $*; echo rc=\$?" /dev/null 2>&1 | tr -d '\r' | sed "s|$GNU|tty|g; s|$OURS|tty|g" > $WORK/$who.t
    done
    if cmp -s $WORK/gnu.t $WORK/ours.t; then pass=$((pass + 1)); else
        fail=$((fail + 1)); echo "FAIL (pty): $label: tty $*"; diff $WORK/gnu.t $WORK/ours.t | head -4; fi
}

echo x > $WORK/f
for kind in null pipe file closed; do
    check "plain" $kind
    check "-s" $kind -s
    check "--silent" $kind --silent
    check "--quiet" $kind --quiet
    check "--qu" $kind --qu
    check "-ss" $kind -ss
done
check "bad option" null -x
check "bad option cluster" null -sx
check "bad long option" null --foo
check "operand" null a
check "operand with -s" null -s a
check "operands" null a b
check "operand after --" null -- a
check "-- alone" null --
check "--silent=1" null --silent=1
check "ambiguous?" null --s
check "write error" full
check "write error -s" full -s
if "$OURS" --help | head -1 | grep -q '^Usage: ' && "$OURS" --version | head -1 | grep -q '^tty '; then
    pass=$((pass + 1)); else fail=$((fail + 1)); echo "FAIL: --help/--version"; fi

echo "== on a terminal"
check_tty "plain"
check_tty "-s"
check_tty "--quiet"
check_tty "operand" a
check_tty "bad option" -x

echo
echo "$pass passed, $fail failed"
[ $fail = 0 ]

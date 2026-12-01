#!/bin/sh
# Compare the logname program (argument 1) with the installed GNU logname:
# stdout, stderr and exit status for a list of command lines, with stdin
# from a terminal, from /dev/null and in a new session without a terminal
# (where getlogin has no answer).  The program path in getopt-style messages
# is normalised.
OURS=${1:-$(dirname "$0")/../../bin/logname}
case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac
GNU=$(command -v logname); [ "$GNU" = "$OURS" ] && GNU=/usr/bin/logname
export LC_ALL=C
W=$(mktemp -d "${TMPDIR:-/tmp}/logname-test.XXXXXX"); trap 'rm -rf "$W"' EXIT
pass=0; fail=0
# The footer of --help differs: both lose it.
norm () { sed "s|$GNU|logname|g; s|$OURS|logname|g; /^Report bugs /,\$d" "$1"; }
check () {   # check MODE ARGS...
    mode=$1; shift
    for who in g o; do
        prog=$GNU; [ $who = o ] && prog=$OURS
        case $mode in
            plain)  "$prog" "$@" < /dev/null > $W/$who.out 2> $W/$who.err; echo $? > $W/$who.rc ;;
            nosess) setsid -w "$prog" "$@" < /dev/null > $W/$who.out 2> $W/$who.err; echo $? > $W/$who.rc ;;
            closed) "$prog" "$@" >&- 2> $W/$who.err; echo $? > $W/$who.rc; : > $W/$who.out ;;
            full)   "$prog" "$@" > /dev/full 2> $W/$who.err; echo $? > $W/$who.rc; : > $W/$who.out ;;
            pty)    script -qec "$prog $*; echo rc=\$?" /dev/null 2>&1 | tr -d '\r' | sed "s|$GNU|logname|g; s|$OURS|logname|g; /^Report bugs /,/^or available/d" > $W/$who.out; : > $W/$who.err; echo 0 > $W/$who.rc ;;
        esac
        norm $W/$who.err > $W/$who.e; norm $W/$who.out > $W/$who.o2; mv $W/$who.o2 $W/$who.out
    done
    if cmp -s $W/g.out $W/o.out && cmp -s $W/g.e $W/o.e && cmp -s $W/g.rc $W/o.rc; then pass=$((pass+1))
    else fail=$((fail+1)); echo "FAIL: [$mode] logname $*"; diff $W/g.out $W/o.out | head -3; diff $W/g.e $W/o.e | head -3; fi
}
for mode in plain nosess pty; do
    check $mode
    for a in a "a b" -- "-- a" -x -xy --foo --help-x --version-x --h --he "--help=1" "--version=1" "- " -; do
        # --help and --version texts differ on purpose; only compare the failures
        check $mode $a
    done
done 2>/dev/null
check closed; check full
"$OURS" --help | head -1 | grep -q '^Usage: ' && "$OURS" --version | head -1 | grep -q '^logname ' && "$OURS" --he | head -1 | grep -q Usage && "$OURS" --ver | head -1 | grep -q '^logname ' \
    && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: help/version"; }
echo "$pass passed, $fail failed"; [ $fail = 0 ]

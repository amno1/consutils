#!/bin/sh
# Compare the cat program (argument 1) with the installed GNU cat.
#
#   sh tests/test-gnu.sh ../bin/cat [quick]
#
# Output, stderr and exit status must be identical for the same
# command line.

OURS=${1:-$(dirname "$0")/../../bin/cat}
MODE=${2:-full}
case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac
HERE=$(cd "$(dirname "$0")" && pwd)
LISP=${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}
[ -x "$LISP" ] || LISP=$(command -v sbcl || echo sbcl)
WORK=$(mktemp -d "${TMPDIR:-/tmp}/cat-test.XXXXXX") || exit 1
trap 'rm -rf "$WORK"' EXIT
export LC_ALL=C

mkdir "$WORK/in" "$WORK/out" || exit 1
"$LISP" --noinform --no-userinit --non-interactive --load "$HERE/make-inputs.cl" -- "$WORK/in" || exit 1
cd "$WORK/in" || exit 1

pass=0
fail=0
EXT=

# check LABEL ARGS...: run both with the arguments, stdin from $STDIN
check () {
    label=$1; shift
    gnu_out=$WORK/out/gnu; our_out=$WORK/out/ours
    "$GNU" "$@" < "${STDIN:-/dev/null}" > "$gnu_out" 2> "$gnu_out.err"; gnu_rc=$?
    # EXT holds options only our program knows (--threads= and friends)
    "$OURS" "$@" $EXT < "${STDIN:-/dev/null}" > "$our_out" 2> "$our_out.err"; our_rc=$?
    # getopt-style messages carry argv[0] as typed; make the two comparable
    sed "s|$GNU|cat|g" "$gnu_out.err" > "$gnu_out.err2"; mv "$gnu_out.err2" "$gnu_out.err"
    sed "s|$OURS|cat|g" "$our_out.err" > "$our_out.err2"; mv "$our_out.err2" "$our_out.err"
    if [ $gnu_rc = $our_rc ] && cmp -s "$gnu_out" "$our_out" && cmp -s "$gnu_out.err" "$our_out.err"; then
        pass=$((pass + 1))
    else
        fail=$((fail + 1))
        echo "FAIL: $label: cat $*   (rc gnu=$gnu_rc ours=$our_rc)"
        [ $fail -le 10 ] && {
            cmp "$gnu_out" "$our_out" 2>&1 | head -2
            diff "$gnu_out.err" "$our_out.err" | head -4
        }
    fi
}

# the same through a pipe on stdin, and through a pipe on stdout
check_pipes () {
    label=$1; file=$2; shift 2
    "$GNU" "$@" < "$file" 2>/dev/null | cat > "$WORK/out/gnu"
    cat "$file" | "$OURS" "$@" 2>/dev/null | cat > "$WORK/out/ours"
    if cmp -s "$WORK/out/gnu" "$WORK/out/ours"; then pass=$((pass + 1)); else
        fail=$((fail + 1)); echo "FAIL (pipe): $label ($file): cat $*"; fi
}

GNU=$(command -v cat)
[ "$GNU" = "$OURS" ] && GNU=/usr/bin/cat

echo "== every combination of -n -b -s -E -v -T on each input"
# $1 is always the file, options go after it (cat permutes arguments)
for f in *; do
    if [ "$MODE" = quick ]; then
        case $f in rand0*|rand1*|big|million) ;; *) ;; esac
        [ "$f" = big ] && continue
        [ "$f" = million ] && continue
    fi
    for bits in $(seq 0 63); do
        opts=
        [ $((bits & 1)) != 0 ] && opts="$opts -n"
        [ $((bits & 2)) != 0 ] && opts="$opts -b"
        [ $((bits & 4)) != 0 ] && opts="$opts -s"
        [ $((bits & 8)) != 0 ] && opts="$opts -E"
        [ $((bits & 16)) != 0 ] && opts="$opts -v"
        [ $((bits & 32)) != 0 ] && opts="$opts -T"
        [ "$f" = big ] && [ $bits != 63 ] && [ $bits != 9 ] && [ $bits != 4 ] && [ $bits != 5 ] && continue
        [ "$f" = million ] && [ $bits != 1 ] && [ $bits != 63 ] && continue
        check "file" $f $opts
    done
done

echo "== kernels and threads, tiny chunks (state across chunk boundaries)"
# A build or a CPU may lack a kernel, and cat then refuses to use it.  Only
# that refusal skips a kernel, so any other error still fails below.
impls=generic
skipped=
for impl in avx2 avx512; do
    if "$OURS" --implementation=$impl /dev/null 2>&1 |
            grep -q 'kernel is not available here'; then
        skipped="$skipped $impl"
    else
        impls="$impls $impl"
    fi
done
for f in rand0* rand1* mixed blank-runs crlf2 crcrlf dos exact128 ctrl-nl nl3x; do
    for opts in "-n" "-b" "-s" "-ns" "-bs" "-E" "-sE" "-A" "-nA" "-bsA" "-nsET" "-vT" "-e" "-t"; do
        for impl in $impls; do
            EXT="--implementation=$impl" check "impl" $f $opts
        done
        for chunk in 1 2 3 7 64 100; do
            EXT="--threads=3 --chunk-size=$chunk" check "chunk$chunk" $f $opts
        done
    done
done

echo "== big file, parallel with default chunks"
EXT="--threads=4" check "big -n" big -n
EXT="--threads=4" check "big -A" big -A
EXT="--threads=8 --chunk-size=100000" check "big -bsA" big -bsA
check "big -ns" big -ns
check "big plain" big
EXT="--threads=2 --chunk-size=65536" check "million -n" million -n

echo "== several files: state carries over from one to the next"
for opts in "" "-n" "-b" "-s" "-ns" "-bs" "-E" "-A" "-nsE"; do
    check "multi" a a-nl $opts
    check "multi" a-nl nl3 nl3 a-nl $opts
    check "multi" nl3 nl3x nl $opts
    check "multi" a-cr crlf2 a-crlf $opts
    check "multi" cr cr crlf2 $opts
    check "multi" mixed empty mixed $opts
    check "multi" blank-runs blank-runs $opts
    EXT="--threads=3 --chunk-size=5" check "multi-parallel" blank-runs mixed a-cr crlf2 nl3 blank-runs $opts
done

echo "== standard input"
STDIN=mixed;       check "stdin" ; check "stdin -n" -n; check "stdin -" - ; check "stdin - -" - -
check "stdin file -" a - mixed -E
STDIN=blank-runs;  check "stdin -s" -s ; check "stdin -bs" -bs - blank-runs
STDIN=ctrl;        check "stdin -A" -A; check "stdin -A big" -A - ctrl
STDIN=
for f in empty a mixed ctrl rand03 rand07 big; do
    for opts in "" "-n" "-A" "-bs" "-sE"; do
        check_pipes "pipes" $f $opts
    done
done

echo "== plain copying"
for f in *; do check "plain" $f; done
check "plain multi" a mixed big empty ctrl
STDIN=big;  check "plain stdin" ; check "plain stdin -" -
STDIN=

echo "== options and diagnostics"
check "bad option" -x
check "bad option cluster" -nx a
check "bad long option" --foo
check "ambiguous" --n a
check "ambiguous s" --s a
check "abbreviation" --number-n a-nl
check "abbreviation" --number a-nl
check "abbreviation" --squeeze a-nl
check "abbreviation" --show-n ctrl
check "long all" --show-all --number-nonblank --squeeze-blank mixed
check "no arg allowed" --number=3 a
check "-u" -u a
check "-u -n" -un a-nl
check "-- " -- a-nl
check "-- -n" -- -n
check "dash" - 
check "permuted" a-nl -n mixed -E
# the texts differ (on purpose); check that they exist and succeed
"$OURS" --help | head -1 | grep -q '^Usage: ' && "$OURS" --version | head -1 | grep -q '^cat ' \
    && pass=$((pass + 1)) || { fail=$((fail + 1)); echo "FAIL: --help/--version"; }
check "no such file" /nonexistent
check "no such file among others" a /nonexistent a-nl
check "no such file, formatted" -n a /nonexistent a-nl
check "directory" .
check "directory among others" a . a-nl
check "directory, formatted" -n a . a-nl
check "odd names" "a b" ./-n
printf 'x\n' > "a b"; printf 'y\n' > ./-n
check "odd names" "a b"
check "odd names" ./-n
for name in "it's" 'new
line' "tab	tab" '"dq"' 'a$b' "it's \"q\"" '~x' '#a' 'a#' 'a=b' 'a:b' '' "a'	b" '	' '	a' 'a	' '	x	y' 'a\	b' '{a}' 'a*b' 'a;b'; do
    check "quote" "./$name"
    check "quote" "$name"
done
check "unreadable" /root/nope

echo "== input is output"
printf 'hi\n' > self
for flags in "" "-n"; do
    "$GNU" $flags self >> self 2> "$WORK/out/gnu.err"; g=$?
    printf 'hi\n' > self
    "$OURS" $flags self >> self 2> "$WORK/out/ours.err"; o=$?
    if [ $g = $o ] && cmp -s "$WORK/out/gnu.err" "$WORK/out/ours.err"; then pass=$((pass+1)); else fail=$((fail+1)); echo "FAIL: input is output ($flags): $g/$o"; fi
    printf 'hi\n' > self
done
printf 'hi\n' > self; "$OURS" self self > self 2>/dev/null; o=$?
printf 'hi\n' > self; "$GNU" self self > self 2>/dev/null; g=$?
[ $g = $o ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: cat self self > self"; }

# Read-write self-redirection (1<>) must be caught even without O_APPEND.
printf 'hi\n' > self
"$OURS" -n self 1<> self 2> "$WORK/out/rw.err"; o=$?
if [ "$o" = 1 ] && grep -q 'input file is output file' "$WORK/out/rw.err" && [ "$(cat self)" = "hi" ]; then
    pass=$((pass+1))
else
    fail=$((fail+1)); echo "FAIL: 1<> self-redirection (rc=$o)"
fi
: > empty_rw
"$OURS" -n empty_rw 1<> empty_rw 2>/dev/null; o=$?
[ "$o" = 0 ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: 1<> empty file (rc=$o)"; }

# CLI option edge cases and empty CAT_NO_SIMD
"$OURS" --threads="  2  " a-nl > "$WORK/out/ws" 2>/dev/null && cmp -s "$WORK/out/ws" a-nl \
    && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: --threads whitespace"; }
for bad in "" "  " "2x" "0" "-1"; do
    "$OURS" --threads="$bad" a-nl >/dev/null 2>&1; o=$?
    [ "$o" = 1 ] && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: --threads=$bad (rc=$o)"; }
done
CAT_NO_SIMD="" "$OURS" -n a-nl > "$WORK/out/ns" 2>/dev/null \
    && pass=$((pass+1)) || { fail=$((fail+1)); echo "FAIL: CAT_NO_SIMD=\"\""; }

echo
[ -n "$skipped" ] && echo "skipped kernels that are not available:$skipped"
echo "$pass passed, $fail failed"
[ $fail = 0 ]

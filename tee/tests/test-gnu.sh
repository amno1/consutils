#!/bin/sh
# Compare the tee program (argument 1) with the installed GNU tee.
#
#   sh tests/test-gnu.sh ../bin/tee
#
# For the same command line the standard output, the files written, the
# diagnostics and the exit status must be identical.

OURS=${1:-$(dirname "$0")/../../bin/tee}

case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac

GNU=$(command -v tee)
[ "$GNU" = "$OURS" ] && GNU=/usr/bin/tee
WORK=$(mktemp -d "${TMPDIR:-/tmp}/tee-test.XXXXXX") || exit 1
trap 'rm -rf "$WORK"' EXIT
export LC_ALL=C

mkdir "$WORK/in" "$WORK/gnu" "$WORK/ours" || exit 1
printf 'hello\nworld\n' > "$WORK/in/small"
printf 'no newline at end' > "$WORK/in/nonl"
: > "$WORK/in/empty"
head -c 3000000 /dev/urandom > "$WORK/in/random3m"
yes 'a line of text for the tee test' | head -c 40000000 > "$WORK/in/text40m"

pass=0
fail=0

# run PROG DIR INPUT-MODE INPUT ARGS...   (stdout to DIR/stdout, stderr to DIR/stderr)
run1 () {
    prog=$1; dir=$2; mode=$3; infile=$4; shift 4
    ( cd "$dir" || exit 99
      case $mode in
          pipe) cat "$infile" | "$prog" "$@" > stdout 2> stderr ;;
          file) "$prog" "$@" < "$infile" > stdout 2> stderr ;;
          slow) ( cat "$infile"; sleep 0.2; cat "$infile" ) | "$prog" "$@" > stdout 2> stderr ;;
      esac
      echo $? > rc )
}

# check LABEL MODE INPUT ARGS...  ($EXT: options for our program only)
check () {
    label=$1; mode=$2; inpath=$WORK/in/$3; inname=$3; shift 3
    rm -rf "$WORK/gnu" "$WORK/ours"; mkdir "$WORK/gnu" "$WORK/ours"
    for d in gnu ours; do ( cd "$WORK/$d" && printf 'old contents\n' > existing && printf 'x\n' > ro && chmod 444 ro && mkdir adir ); done
    run1 "$GNU" "$WORK/gnu" "$mode" "$inpath" "$@"
    run1 "$OURS" "$WORK/ours" "$mode" "$inpath" "$@" $EXT
    sed "s|$GNU|tee|g" "$WORK/gnu/stderr" > "$WORK/gnu/stderr.n"; mv "$WORK/gnu/stderr.n" "$WORK/gnu/stderr"
    sed "s|$OURS|tee|g" "$WORK/ours/stderr" > "$WORK/ours/stderr.n"; mv "$WORK/ours/stderr.n" "$WORK/ours/stderr"
    if diff -r "$WORK/gnu" "$WORK/ours" > "$WORK/diff.txt" 2>&1; then
        pass=$((pass + 1))
    else
        fail=$((fail + 1))
        echo "FAIL: $label: tee $* [$mode $inname $EXT]"
        [ $fail -le 8 ] && head -6 "$WORK/diff.txt"
    fi
}

for method in auto splice read-write; do
    EXT="--method=$method"
    [ $method = auto ] && EXT=
    echo "== method $method"
    for mode in pipe file slow; do
        for input in small nonl empty random3m; do
            check "no files" $mode $input
            check "one file" $mode $input a
            check "two files" $mode $input a b
            check "append" $mode $input -a existing a
            check "overwrite" $mode $input existing
            check "same file twice" $mode $input a a
            check "dash is a file" $mode $input -
            check "options after" $mode $input a -a
        done
    done
    check "big" pipe text40m a b c
    check "big file stdin" file text40m a
    check "big append" pipe text40m -a existing a
    echo "-- errors"
    for mode in pipe file; do
        check "unwritable" $mode small ro a
        check "directory" $mode small adir a
        check "missing dir" $mode small nodir/x a
        check "unwritable, exit" $mode small --output-error=exit ro a
        check "unwritable, exit-nopipe" $mode small --output-error=exit-nopipe ro a
        check "unwritable, warn" $mode small --output-error=warn ro a
        check "unwritable, -p" $mode small -p ro a
        check "dev full" $mode small /dev/full a
        check "dev full -p" $mode small -p /dev/full a
        check "dev full exit" $mode small --output-error=exit /dev/full a
        check "dev full big" $mode random3m /dev/full a
        check "dev null" $mode small /dev/null a
    done
done
EXT=

echo "== options"
check "-i" pipe small -i a
check "-ai" pipe small -ai a
check "-a -i -p" pipe small -a -i -p a
check "--append" pipe small --append a
check "--ignore-interrupts" pipe small --ignore-interrupts a
check "--ap" pipe small --ap a
check "--output-error" pipe small --output-error a
check "--output-error=warn" pipe small --output-error=warn a
check "--output-error=warn-nopipe" pipe small --output-error=warn-nopipe a
check "--output-error=exit-n" pipe small --output-error=exit-n a
check "--output-error=exit" pipe small --output-error=exit a
check "--output-error=e (ambiguous)" pipe small --output-error=e a
check "--output-error=w (ambiguous)" pipe small --output-error=w a
check "--output-error=foo" pipe small --output-error=foo a
check "--output-error warn (a file)" pipe small --output-error warn
check "bad option" pipe small -x
check "bad long option" pipe small --foo
check "no argument allowed" pipe small --append=3
check "ambiguous option" pipe small --i
check "--" pipe small -- -a
check "-- file" pipe small -- -n
check "quoting" pipe small "it's"
check "quoting" pipe small "a b/c"
check "quoting" pipe small 'tab	x/y'
"$OURS" --help | head -1 | grep -q '^Usage: ' && "$OURS" --version | head -1 | grep -q '^tee ' \
    && pass=$((pass + 1)) || { fail=$((fail + 1)); echo "FAIL: --help/--version"; }

echo "== broken pipes (the reader of standard output goes away after one line)"
for opts in "" "-p" "--output-error=warn" "--output-error=warn-nopipe" "--output-error=exit" "--output-error=exit-nopipe"; do
    for method in auto splice read-write; do
        ext=; [ $method != auto ] && ext="--method=$method"
        for prog in "$GNU" "$OURS"; do
            e=; [ "$prog" = "$OURS" ] && e=$ext
            res=$(cd "$WORK/gnu" && rm -f f && bash -c '
                head -c 20000000 /dev/zero | tr "\0" "x" | "$0" "$@" 2> err | head -1 > /dev/null
                echo "rc=${PIPESTATUS[1]}"; sed "s|$0|tee|g" err; echo "file-nonempty=$(test -s f && echo yes || echo no)"' \
                "$prog" $opts $e f)
            [ "$prog" = "$GNU" ] && gnu_res=$res
        done
        our_res=$res
        if [ "$gnu_res" = "$our_res" ]; then pass=$((pass + 1)); else
            fail=$((fail + 1)); echo "FAIL: broken pipe [$opts $ext]"; echo "gnu: $gnu_res"; echo "ours: $our_res"; fi
    done
done

echo
echo "$pass passed, $fail failed"
[ $fail = 0 ]

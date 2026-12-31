#!/bin/sh
# Compare the cut program (argument 1) with the installed GNU cut.
#
#   sh tests/test-gnu.sh ../bin/cut
#
# For the same command line and input the standard output, the diagnostics
# and the exit status must be identical.

OURS=${1:-$(dirname "$0")/../../bin/cut}

case $OURS in /*) ;; *) OURS=$PWD/$OURS ;; esac

GNU=$(command -v cut)
[ "$GNU" = "$OURS" ] && GNU=/usr/bin/cut
WORK=$(mktemp -d "${TMPDIR:-/tmp}/cut-test.XXXXXX") || exit 1
trap 'rm -rf "$WORK"' EXIT
export LC_ALL=C

mkdir "$WORK/in" "$WORK/gnu" "$WORK/ours" || exit 1
printf 'abcdefghij\nklmnopqrst\n\nxyz\n' > "$WORK/in/lines"
printf 'a:b:c:d\n:x:\nnodelim\n\n::\na:\n:b\n' > "$WORK/in/colon"
printf 'a\tb\tc\n1\t2\t3\nx\n' > "$WORK/in/tabs"
printf 'no newline:at end' > "$WORK/in/nonl"
printf 'a\0b\0c:d\0' > "$WORK/in/zero"
printf 'one\0two:2\0' > "$WORK/in/zero2"
printf '  a  b \t c  \nx\n\n   \n one two\tthree\n a\nb  \n' > "$WORK/in/ws"
printf 'a b\0 c  d \0e\0' > "$WORK/in/wsz"
: > "$WORK/in/empty"
head -c 2000000 /dev/urandom > "$WORK/in/random"
yes 'field1,field2,field3,field4 and then a longer text' \
    | head -c 3000000 > "$WORK/in/csv"
head -c 700000 /dev/zero | tr '\0' 'x' > "$WORK/in/longline"
printf '\nshort\n' >> "$WORK/in/longline"
{
    printf 'a,b,'
    yes 'cccc,dddd,eeee,ffff' | head -c 600000 | tr '\n' ','
    printf '\nfirst,'
    head -c 300000 /dev/zero | tr '\0' 'y'
    printf ',last'
} > "$WORK/in/longdelim"
head -c 600000 /dev/zero | tr '\0' 'z' > "$WORK/in/longnodelim"

pass=0
fail=0

# check NAME INPUT ARGS...   (INPUT is a file name under in/, - for none or
#                             closed for a closed standard input)
check () {
    name=$1; infile=$2; shift 2
    for who in gnu ours; do
        if [ $who = gnu ]; then prog=$GNU; else prog=$OURS; fi
        ( cd "$WORK/$who" || exit 99
          if [ "$infile" = - ]; then
              "$prog" "$@" > stdout 2> stderr < /dev/null
          elif [ "$infile" = closed ]; then
              "$prog" "$@" > stdout 2> stderr <&-
          else
              "$prog" "$@" < "$WORK/in/$infile" > stdout 2> stderr
          fi
          echo $? > rc
          # The program names itself differently in diagnostics.
          sed "s|$prog|cut|g" stderr > stderr.n )
    done
    if cmp -s "$WORK/gnu/stdout" "$WORK/ours/stdout" \
       && cmp -s "$WORK/gnu/stderr.n" "$WORK/ours/stderr.n" \
       && cmp -s "$WORK/gnu/rc" "$WORK/ours/rc"; then
        pass=$((pass + 1))
    else
        fail=$((fail + 1))
        echo "FAIL: $name: cut $*"
    fi
}

# check_merged NAME ARGS...   compare what goes to one file, output and
# messages in their order.  Standard input is closed.
check_merged () {
    name=$1; shift
    for who in gnu ours; do
        if [ $who = gnu ]; then prog=$GNU; else prog=$OURS; fi
        "$prog" "$@" > "$WORK/$who/all" 2>&1 <&-
        echo $? >> "$WORK/$who/all"
        sed "s|$prog|cut|g" "$WORK/$who/all" > "$WORK/$who/all.n"
    done
    if cmp -s "$WORK/gnu/all.n" "$WORK/ours/all.n"; then
        pass=$((pass + 1))
    else
        fail=$((fail + 1))
        echo "FAIL: $name: cut $*"
    fi
}

for f in lines colon tabs nonl zero empty random csv longline; do
    for list in 1 3 1-3 2- -4 1,3 1,1 2-4,3-6 5-7,1-2 1-,3 3-,1 2,4,6 \
                1-2,4-5,9 9-20 20 1-100 100- 1,3,5-; do
        check "b $f" $f -b $list
        check "c $f" $f -c $list
        check "b complement $f" $f -b $list --complement
        check "b delim $f" $f -b $list --output-delimiter=X
        check "b delim complement $f" $f -b $list --output-delimiter=XY \
              --complement
        check "f $f" $f -f $list
        check "f colon $f" $f -d: -f $list
        check "f suppress $f" $f -d: -s -f $list
        # GNU 9.12 writes an empty line, instead of the line, for a line
        # without a delimiter if another line of the input has one and
        # the complement leaves no field.  This port keeps the line.
        [ "$list" = 1-,3 ] ||
            check "f complement $f" $f -d: -f $list --complement
        check "f out $f" $f -d: -f $list --output-delimiter=--
        check "f out suppress $f" $f -d: -s -f $list -O '|'
        check "z $f" $f -z -d: -f $list
        check "z bytes $f" $f -z -b $list
    done
done

for f in ws wsz lines csv random; do
    for list in 1 2 3 5 1,3 2- -2 1-3,5 4-5,1 9 1-; do
        for w in -w --whitespace-delimited=trimmed --whitespace-delimited=tri \
                 --whitespace-delimited; do
            check "w $f" $f $w -f $list
            check "w suppress $f" $f $w -s -f $list
            # The complement of 1- is the case of the GNU quirk above.
            [ "$list" = 1- ] ||
                check "w complement $f" $f $w -f $list --complement
            check "w out $f" $f $w -f $list -O,
            check "w z $f" $f $w -z -f $list
        done
        check "F $f" $f -F $list
        check "F suppress $f" $f -s -F $list
        check "F out $f" $f -F $list -O:
        check "F out first $f" $f -O: -F $list
        check "F delim $f" $f -d: -F $list
        check "F trimmed $f" $f -F $list --whitespace-delimited=trimmed
        check "F w $f" $f -wF $list
    done
done

check "w and d" ws -w -d: -f1
check "d and w" ws -d: -w -f1
check "w and d trimmed" ws --whitespace-delimited=trimmed -d: -f1
check "w with bytes" ws -w -b1
check "w without list" ws -w
check "w bad argument" ws -w --whitespace-delimited=x -f1
check "w equals short" ws -w=trimmed -f1
check "F and f" ws -F1 -f1
check "F and b" ws -F1 -b1
check "F and F" ws -F1 -F2
check "F without argument" ws -F
check "w F combined" ws -wF1
check "nul delimiter" zero -d '' -f 1,2
check "empty delimiter" lines -d '' -f 1
check "blank list" lines -b '1 3'
check "separators" colon -d: -f '1 3'
check "tab delimiter" tabs -f2
check "space delimiter" lines -d ' ' -f1
check "digit delimiter" colon -d 1 -f1
check "dash delimiter" colon -d - -f1
check "two files" - /dev/null
check "-n ignored" lines -n -b1-3
check "long option bytes" lines --bytes=2-3
check "long option chars" lines --characters=2-3
check "long option fields" colon --delimiter=: --fields=2
check "long only-delimited" colon -d: --only-delimited -f1
check "long zero" zero --zero-terminated -d: -f2
check "attached" colon -d: -f2 -s
check "attached args" colon -d: -f2
check "combined short" colon -sd: -f2
check "stdin dash" lines -b1 -
check "two stdin" lines -b1 - -
check "operand file" - -b1-2 "$WORK/in/lines"
check "files" - -b1-2 "$WORK/in/lines" "$WORK/in/nonl" "$WORK/in/empty"
check "missing file" - -b1 "$WORK/in/none"
check "missing and present" - -b1 "$WORK/in/none" "$WORK/in/lines"
check "directory" - -b1 /
check "abbreviated long" lines --byt=1
check "ambiguous long" lines --c=1
check "unknown long" lines --nosuch
check "unknown short" lines -y
check "missing argument" lines -b
check "no list" lines
check "no list file" lines "$WORK/in/lines"
check "two lists" lines -b1 -f1
check "two byte lists" lines -b1 -c2
check "delimiter with bytes" lines -d: -b1
check "suppress with bytes" lines -s -b1
check "long delimiter" colon -d:: -f1
check "zero position" lines -b0
check "zero field" colon -f0
check "zero range" lines -b0-2
check "empty list" lines -b ''
check "comma list" lines -b ,
check "dash list" lines -b -
check "decreasing" lines -b3-1
check "decreasing field" colon -f3-1
check "bad position" lines -ba
check "bad field" colon -fa
check "bad range" lines -b1-a
check "bad suffix" lines -b1a
check "double dash" lines -b1-2-3
check "double dash fields" colon -f1-2-3
check "dashes" lines -b--2
check "plus" lines -b+1
check "empty item" colon -f1,,2
check "huge" lines -b18446744073709551616
check "huge field" colon -f18446744073709551616
check "huge range" lines -b1-18446744073709551616
check "largest" lines -b18446744073709551615
check "largest range" lines -b2-18446744073709551615
check "huge fields range" colon -d: -f1-18446744073709551615
# The texts of --help and --version are this port's own; only the status is
# the same.
for opt in --help --version; do
    "$OURS" $opt > "$WORK/ours/out" 2>&1; ours_rc=$?
    "$GNU" $opt > "$WORK/gnu/out" 2>&1; gnu_rc=$?
    if [ $ours_rc = $gnu_rc ] && [ -s "$WORK/ours/out" ]; then
        pass=$((pass + 1))
    else
        fail=$((fail + 1)); echo "FAIL: cut $opt"
    fi
done
check "double dash end" - -b1 -- "$WORK/in/lines"
check "dash operand" lines -b1 -- -
check "empty out delim fields" colon -d: -f1,3 -O ''
check "empty out delim bytes" lines -b1,3 -O ''
check "matching out delim merge" colon -d: -f1,2,3- -O :
# GNU C-escapes the newline as '\n3' in its diagnostic; ours prints it raw.
"$OURS" -b "$(printf '1\n3')" < "$WORK/in/lines" > "$WORK/ours/out" 2> "$WORK/ours/err"
ours_rc=$?
"$GNU" -b "$(printf '1\n3')" < "$WORK/in/lines" > "$WORK/gnu/out" 2> "$WORK/gnu/err"
gnu_rc=$?
if [ $ours_rc = $gnu_rc ] && [ ! -s "$WORK/ours/out" ] && [ -s "$WORK/ours/err" ]; then
    pass=$((pass + 1))
else
    fail=$((fail + 1)); echo "FAIL: newline in list"
fi
check "decreasing large range" lines -b 18446744073709551614-18446744073709551613
check "decreasing large field range" colon -f 18446744073709551614-18446744073709551613
check "multibyte delim rejected" colon -d '—' -f1
check "latin1 utf8 delim rejected" colon -d 'é' -f1

# Large -O under Linux MAX_ARG_STRLEN (128 KiB) that forces outbuf growth
bigO=$(head -c 65536 /dev/zero | tr '\0' '-')
check "large out delim fields" colon -d: -f1,3 -O "$bigO"
check "large out delim bytes" lines -b1,3 -O "$bigO"

# > 256 KiB (+input-size+) delimited, mid-field, and undelimited lines (with no-NL EOF)
check "longdelim f1" longdelim -d, -f1
check "longdelim f2-" longdelim -d, -f2-
check "longdelim f1,3" longdelim -d, -f1,3
check "longdelim f2- custom O" longdelim -d, -f2- -O '|'
check "longdelim f1 suppress" longdelim -d, -s -f1
check "longnodelim f1" longnodelim -d, -f1
check "longnodelim suppress" longnodelim -d, -s -f1
check "longnodelim bytes" longnodelim -b1-20

# Write-error early exit on /dev/full (plain and scanned paths)
if [ -w /dev/full ]; then
    for mode in "-b1-5" "-d, -f1,3"; do
        # shellcheck disable=SC2086
        "$OURS" $mode < "$WORK/in/csv" > /dev/full 2> "$WORK/ours/err"; ours_rc=$?
        "$GNU" $mode < "$WORK/in/csv" > /dev/full 2> "$WORK/gnu/err"; gnu_rc=$?
        if [ "$ours_rc" = "$gnu_rc" ] && [ "$ours_rc" != 0 ] && [ -s "$WORK/ours/err" ]; then
            pass=$((pass + 1))
        else
            fail=$((fail + 1)); echo "FAIL: write error /dev/full: cut $mode"
        fi
    done
fi

# Short pipe reads exercising reader-probe and cross-read line carries
check_pipe () {
    name=$1; infile=$2; bs=$3; shift 3
    for who in gnu ours; do
        if [ $who = gnu ]; then prog=$GNU; else prog=$OURS; fi
        ( cd "$WORK/$who" || exit 99
          dd if="$WORK/in/$infile" bs="$bs" 2>/dev/null | "$prog" "$@" > stdout 2> stderr
          echo $? > rc
          sed "s|$prog|cut|g" stderr > stderr.n )
    done
    if cmp -s "$WORK/gnu/stdout" "$WORK/ours/stdout" \
       && cmp -s "$WORK/gnu/stderr.n" "$WORK/ours/stderr.n" \
       && cmp -s "$WORK/gnu/rc" "$WORK/ours/rc"; then
        pass=$((pass + 1))
    else
        fail=$((fail + 1))
        echo "FAIL: $name: cut $*"
    fi
}

check_pipe "pipe colon f2,3" colon 7 -d: -f2,3
check_pipe "pipe csv f2,4" csv 53 -d, -f2,4
check_pipe "pipe longdelim f1" longdelim 37 -d, -f1
check_pipe "pipe longdelim f2-" longdelim 37 -d, -f2-
check_pipe "pipe longline bytes" longline 63 -b1-20
check_pipe "pipe ws f2" ws 5 -w -f2

# UTF-8 locale parity tests against GNU cut
if LC_ALL=C.UTF-8 true 2>/dev/null; then
    export LC_ALL=C.UTF-8
    printf 'åäö\naé😀z\na😀z\naa😀z\nASCII only line\n\xffa\xc3\x28b\n' > "$WORK/in/utf8"
    printf 'a—b—c—d\nå—ä—ö\nnodelim\n—x—\n\n' > "$WORK/in/utf8delim"
    printf '  a\xe3\x80\x80b\xe2\x80\x83c\xc2\xa0d  \n\xe3\x80\x80\xe3\x80\x80x\xe3\x80\x80\nplain\n' > "$WORK/in/utf8ws"
    # Mixed ASCII + UTF-8 > 256 KiB to exercise SIMD fast-path + fallback + parallel
    {
        yes '0123456789abcdef0123456789abcdef' | head -c 200000
        printf 'åäöé😀—line\n'
        yes 'åäö,éèê,😀🎉,plain' | head -c 200000
    } > "$WORK/in/utf8big"

    for list in 1 2 3 1-2 2-3 2- -2 1,2 1,3 1-2,3-4 2,5- \
                1,2,3-4 1-2,5-6 1-2,4-5,6 1-2,3-5,6 1,3,5 1,4,5 1,5-6; do
        check "utf8 -c $list" utf8 -c "$list"
        check "utf8 -c $list -O:" utf8 -c "$list" -O:
        check "utf8 -c $list comp" utf8 -c "$list" --complement
        check "utf8 -b -n $list" utf8 -b "$list" -n
        check "utf8 -b -n $list -O:" utf8 -b "$list" -n -O:
        check "utf8 -b -n $list comp" utf8 -b "$list" -n --complement
    done
    check "utf8big -c" utf8big -c 1-5,10-20 -O:
    check "utf8big -b -n" utf8big -b 1-5,10-20 -n -O:

    for list in 1 2 2- 1,3 2,4-; do
        check "utf8 -d emdash $list" utf8delim -d '—' -f "$list"
        check "utf8 -d emdash -s $list" utf8delim -d '—' -s -f "$list"
        check "utf8 -d emdash -O $list" utf8delim -d '—' -f "$list" -O '·'
    done
    check "utf8 -d two chars rejected" utf8delim -d '——' -f1
    check "utf8 -d raw invalid byte" utf8 -d "$(printf '\x80')" -f1

    for w in -w --whitespace-delimited=trimmed; do
        for list in 1 2 3 1,3 2-; do
            check "utf8 $w $list" utf8ws $w -f "$list"
            check "utf8 $w -s $list" utf8ws $w -s -f "$list"
        done
    done
    check "utf8 -F" utf8ws -F 1,2
fi

file=$WORK/in/lines
check "closed, no file" closed -c1-
check "closed, -" closed -c1- -
check "closed, - twice" closed -c1- - -
check "closed, - file" closed -c1- - "$file"
check "closed, file - file" closed -c1- "$file" - "$file"
check "closed, file only" closed -c1- "$file"

check_merged "order, missing file" -c1- "$file" nope "$file"
check_merged "order, two missing" -c1- nope "$file" nope
check_merged "order, directory" -c1- "$file" "$WORK/in" "$file"
check_merged "order, closed input" -c1- "$file" - "$file"

echo "cut: $pass passed, $fail failed"
[ "$fail" = 0 ]

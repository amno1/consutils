#!/bin/bash
# Best-of-N wall time of GNU cat and this cat on one file.
#   tools/bench.sh FILE [RUNS]
# Output goes to /dev/null ("null"), to a pipe read by wc -c ("pipe") and to
# a regular file ("file").  Warm the page cache first by running it twice.

export LC_ALL=C LC_NUMERIC=C

F=${1:?file}; N=${2:-5}

HERE=$(cd "$(dirname "$0")" && pwd)
OURS=${OURS:-$([ -x "$HERE/../../bin/cat" ] && echo "$HERE/../../bin/cat" || echo "$HERE/../cat")}

GNU=/usr/bin/cat

best () {  # best DEST cmd...
    dest=$1; shift; b=999999
    for _ in $(seq $N); do
        s=$(date +%s%N)
        case $dest in
            null) "$@" > /dev/null ;;
            pipe) "$@" | wc -c > /dev/null ;;
            file) "$@" > "${TMPDIR:-/tmp}/bench.out" ;;
        esac
        e=$(date +%s%N); t=$(( (e - s) / 1000000 )); [ $t -lt $b ] && b=$t
    done
    echo $b
}

size=$(stat -c %s "$F"); mb=$((size / 1048576))

row () {  # row LABEL ARGS...  (ours only gets $EXT)
    label=$1; shift
    printf '%-24s' "$label"
    for dest in null pipe file; do
        g=$(best $dest $GNU "$@" "$F"); o=$(best $dest $OURS "$@" $EXT "$F")
        printf ' | %s %5d ms  ours %5d ms (%4.2fx)' $dest $g $o $(awk "BEGIN{print $g / $o}")
    done
    echo
}

echo "file $F, $mb MiB, best of $N"

row "plain"
row "-n" -n
row "-A" -A
row "-s" -s
row "-E" -E
row "-T" -T
row "-v" -v
rm -f "${TMPDIR:-/tmp}/bench.out"

#!/bin/bash
# Final benchmark report with hyperfine: GNU cat against this cat.
#   tools/bench-hyperfine.sh FILE [RUNS] > report.md
# Per mode: output to /dev/null, to a pipe read by wc -c, to a regular
# file.  Needs hyperfine and SBCL; GNU cat is /usr/bin/cat.

export LC_ALL=C

F=${1:?file}; RUNS=${2:-7}

HERE=$(cd "$(dirname "$0")" && pwd)
OURS=${OURS:-$([ -x "$HERE/../../bin/cat" ] && echo "$HERE/../../bin/cat" || echo "$HERE/../cat")}
LISP=${LISP:-$HOME/repos/sbcl-512/run-sbcl.sh}
[ -x "$LISP" ] || LISP=$(command -v sbcl || echo sbcl)
GNU=/usr/bin/cat
TMP=$(mktemp -d "${TMPDIR:-/tmp}/cat-bench.XXXXXX"); trap 'rm -rf "$TMP"' EXIT
size=$(stat -c %s "$F")

cat "$F" > /dev/null    # warm the page cache

echo "# cat against GNU cat"
echo
echo "File \`$(basename "$F")\` ($((size / 1048576)) MiB), page cache warm, $RUNS runs after 2 warm-ups per command,"
echo "wall time measured by hyperfine $(hyperfine --version | cut -d' ' -f2) (shell start-up subtracted)."
echo "GNU: $($GNU --version | head -1).  Ours: $($OURS --version | head -1), default settings."
echo "Machine: $(grep -m1 'model name' /proc/cpuinfo | cut -d: -f2 | sed 's/^ //'), $(nproc) threads."

for dest in null pipe file; do
    case $dest in
        null) redir='> /dev/null';         title='to /dev/null' ;;
        pipe) redir='| wc -c > /dev/null'; title='to a pipe (wc -c)' ;;
        file) redir="> $TMP/out";          title='to a regular file' ;;
    esac
    args=()
    for opts in "" -n -A -s -E -T -v; do
        label=${opts:-plain}
        args+=(-n "gnu $label" "$GNU $opts $F $redir" -n "ours $label" "$OURS $opts $F $redir")
    done
    hyperfine --shell=bash -w 2 -r "$RUNS" --export-json "$TMP/$dest.json" "${args[@]}" > /dev/null 2>&1
    "$LISP" --noinform --no-userinit --non-interactive --load "$HERE/bench-hyperfine-report.cl" -- table "$TMP/$dest.json" "$title"
done

# The kernels against each other: one thread, to /dev/null.
args=()
for opts in -n -A -v; do
    for impl in generic avx2 avx512; do
        args+=(-n "$impl $opts" "$OURS $opts --implementation=$impl --threads=1 $F > /dev/null")
    done
    args+=(-n "gnu $opts" "$GNU $opts $F > /dev/null")
done
hyperfine --shell=bash -w 2 -r "$RUNS" --export-json "$TMP/kernels.json" "${args[@]}" > /dev/null 2>&1

echo
echo "## kernels, one thread, to /dev/null"
echo

"$LISP" --noinform --no-userinit --non-interactive --load "$HERE/bench-hyperfine-report.cl" -- kernels "$TMP/kernels.json"

echo
echo "\"ours / GNU\" above 1 means this cat is faster.  Kernel table: speed-up over GNU in parentheses."

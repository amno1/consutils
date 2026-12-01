#!/bin/bash
# tests/test-gnu-cli.sh -- the command line of basenc, base64 and base32 against GNU's.
#
#   BIN=/dir/with/our/binaries tests/test-gnu-cli.sh
#
# Runs the same command lines through GNU coreutils' programs (found on the
# PATH, or in GNU_BIN) and ours (in BIN, default consutils' bin
# directory), in the C locale, and compares standard output, standard error and the
# exit status.  --version is not compared, it names a different program.
BIN=${BIN:-$(cd "$(dirname "$0")/../../bin" && pwd)}
GNU_BIN=${GNU_BIN:-}
export LC_ALL=C
dir=$(mktemp -d); trap 'rm -rf "$dir"' EXIT
cd "$dir"
printf 'hello world\n' > hello.txt
mkdir adir
printf 'aGVsbG8gd29ybGQK\n' > hello.b64
: > empty
pass=0; fail=0
# --help ends with the bug report address and links, which differ: both lose them.
nofooter() { sed '/^Report bugs /,$d' | sed '${/^$/d}'; }
gnu() { local p=$1; shift; "${GNU_BIN:+$GNU_BIN/}$p" "$@" | nofooter; return "${PIPESTATUS[0]}"; }
check() {   # check PROGRAM STDIN-FILE ARGS...
  local prog=$1 in=$2; shift 2
  gnu "$prog" "$@" < "$in" > g.out 2> g.err; local gr=$?
  # Both are started by their bare name, which the diagnostics repeat.
  (exec -a "$prog" "$BIN/$prog" "$@") < "$in" 2> l.err | nofooter > l.out
  local lr=${PIPESTATUS[0]}
  if cmp -s g.out l.out && cmp -s g.err l.err && [ $gr = $lr ]; then pass=$((pass+1))
  else fail=$((fail+1)); echo "DIFF: $prog $* < $in  (rc gnu=$gr ours=$lr)"
       diff <(cat g.err; head -c 200 g.out | od -c | head -3) <(cat l.err; head -c 200 l.out | od -c | head -3) | head -6 | sed 's/^/    /'
  fi
}
for prog in basenc base64 base32; do
  enc=""; [ $prog = basenc ] && enc="--base64"
  for args in \
    "$enc" "$enc -d" "$enc -di" "$enc -i" "$enc -w0" "$enc -w 0" "$enc -w 5" "$enc -w5" "$enc --wrap=5" "$enc --wrap 5" \
    "$enc --wr=5" "$enc --wr 5" "$enc --dec" "$enc --decode" "$enc --ign -d" "$enc --ignore-garbage -d" \
    "$enc -w -1" "$enc -w abc" "$enc -w 1.5" "$enc -w ''" "$enc -w '+5'" "$enc -w ' 5'" "$enc -w '5 '" "$enc -w -0" \
    "$enc -w 99999999999999999999" "$enc -w 9223372036854775807" "$enc -w 9223372036854775808" "$enc -w -99999999999999999999" \
    "$enc -w 0x5" "$enc -w 5k" "$enc -w" "$enc --wrap" "$enc --wrap=" "$enc --decode=1" "$enc --d=1" "$enc --help=1" \
    "$enc -x" "$enc -dx" "$enc --bogus" "$enc --bogus=1" "$enc --b" "$enc --base6" "$enc --ba=1" "$enc --z" \
    "$enc --help" "$enc --he" "$enc --hel" "$enc -d --help" "$enc --help --bogus" "$enc --bogus --help" "$enc -w abc --help" \
    "$enc hello.txt" "$enc - " "$enc -- hello.txt" "$enc hello.txt -w 4" "$enc -w 4 hello.txt" "$enc hello.txt hello.txt" \
    "$enc nofile" "$enc adir" "$enc 'file with space'" "$enc \"it's\"" "$enc -d hello.b64" "$enc -d hello.txt" "$enc -d adir" \
    "$enc -d nofile" "$enc -d empty" "$enc empty" "$enc -- -d" "$enc -d -- hello.b64" "$enc -- -w"; do
    for stdin in hello.txt hello.b64 empty; do
      eval "check $prog $stdin $args"
    done
  done
done
# encodings of basenc
for e in base64 base64url base32 base32hex base16 base2msbf base2lsbf z85 base58; do
  for args in "--$e" "--$e -d" "--$e -w 7" "--$e -w0" "--$e -di" "--$e --base64" "--base64 --$e"; do
    for stdin in hello.txt hello.b64 empty; do eval "check basenc $stdin $args"; done
  done
done
for args in "" "-d" "-w 5" "hello.txt" "--base64 --base32 -d" "--b" "--base" "--base2" "--base2m --base2l" "--base5" "--base58 -d"; do
  for stdin in hello.txt hello.b64; do eval "check basenc $stdin $args"; done
done
# Odd file names in the messages.
for name in 'a b' "it's" 'a"b' "it's \"x\"" 'a$b' 'a;b' 'é' $'a\nb' $'a\tb' '~x' '#x' 'x=y' 'a,b' '' ; do
  check basenc hello.txt --base64 -- "nodir/$name"
  check basenc hello.txt --base64 -- "$name"
done
# version: only that it succeeds and mentions the program
for prog in basenc base64 base32; do
  out=$("$BIN/$prog" --version); rc=$?
  [ $rc = 0 ] && [[ $out == "$prog "* ]] && pass=$((pass+1)) || { fail=$((fail+1)); echo "DIFF: $prog --version: rc=$rc '$out'"; }
done
echo "$pass checks passed, $fail failed"
[ $fail = 0 ]

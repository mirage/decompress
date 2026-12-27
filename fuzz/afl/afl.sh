#!/bin/sh
# afl.sh TARGET SECONDS [KEPT]: AFL on afl_TARGET, built with a compiler that
# instruments for AFL, from the root of the repository. It starts from
# corpus/TARGET and from the inputs in the directory KEPT, if any, which are
# those that earlier runs found; at the end, KEPT has the inputs that reach
# something of their own, for the next run. AFL's directory is out/.
# Fails if an input crashes or hangs.
set -eu
target=$1 seconds=$2 kept=${3:-}
exe=_build/default/fuzz/afl/afl_$target.exe
export AFL_NO_UI=1 AFL_SKIP_CPUFREQ=1 AFL_I_DONT_CARE_ABOUT_MISSING_CRASHES=1

fail() {
  echo "::error::$1"
  exit 1
}

rm -rf in out
mkdir in
cp fuzz/afl/corpus/"$target"/* in/

if [ -n "$kept" ] && [ -d "$kept" ]; then
  echo "$(ls "$kept" | wc -l) inputs kept from earlier runs"
  # AFL would leave out those that crash, without failing.
  timeout 900 "$exe" "$kept" ||
    fail "an input that an earlier run kept now makes afl_$target fail"
  for f in "$kept"/*; do
    [ -e "$f" ] && cp "$f" "in/kept-$(basename "$f")"
  done
fi

afl-fuzz -V "$seconds" -i in -o out -m none -t 2000 -- "$exe"
grep -E "execs_done|corpus_count|stability|saved_crashes|saved_hangs" \
  out/default/fuzzer_stats

if [ -n "$kept" ]; then
  # The smallest first, those that reach something that the ones before do
  # not (afl-cmin fails on these programs). The names lose AFL's colons, and do
  # not grow from one run to the next.
  mkdir out/maps out/kept
  find out/default/queue -name 'id*' -printf '%f\n' |
    xargs -P "$(nproc)" -I '{}' sh -c \
      'afl-showmap -q -m none -t 5000 -o "out/maps/$1" -- "$2" \
         < "out/default/queue/$1" > /dev/null 2>&1 || true' sh '{}' "$exe"
  find out/default/queue -name 'id*' -printf '%s %f\n' | sort -n |
    cut -d ' ' -f 2 |
    awk '{ map = "out/maps/" $0; new = 0
           while ((getline line < map) > 0)
             if (!(line in seen)) { seen[line]; new = 1 }
           close(map)
           if (new) print }' |
    while read -r name; do
      f=out/default/queue/$name
      cp "$f" "out/kept/$(sha256sum < "$f" | cut -c1-16)"
    done
  n=$(ls out/kept | wc -l)
  if [ "$n" -gt 0 ]; then
    rm -rf "$kept"
    mv out/kept "$kept"
    echo "$n inputs kept for the next run, of $(ls out/default/queue | wc -l)"
  else
    echo "::warning::no input selected: those kept are from before"
  fi
fi

if ls out/default/crashes/id* > /dev/null 2>&1; then
  fail "AFL found crashes in afl_$target"
fi
# The same input should run the same code each time. If it seldom does, one
# input changes what the next ones do, or they are not read as they should be:
# finding nothing then means nothing.
awk '/^stability/ { sub("%", "", $3); ok = $3 + 0 >= 80 } END { exit !ok }' \
  out/default/fuzzer_stats ||
  fail "afl_$target does not run the same way twice"
# An input can be slow for AFL because the machine is busy: only those that are
# still slow alone count.
for f in out/default/hangs/id*; do
  [ -e "$f" ] || continue
  timeout 30 "$exe" "$f" || fail "AFL found an input that hangs afl_$target"
done

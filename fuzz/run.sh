#!/usr/bin/env bash
#
# Fuzz one target for a fixed time, keeping its corpus.
#
#   fuzz/run.sh TARGET SECONDS
#
# Inputs start from fuzz/corpus/TARGET, if there is one, and from the
# repository's own files (fuzz/seeds.py). New inputs that reach new code are
# added to fuzz/corpus/TARGET. An input that crashes the target, or takes too
# long or too much memory, is written to fuzz/artifacts/TARGET and the script
# fails. For fuzz_evaluator only a crash counts, as a program may rightly run for
# ever or use all the memory it is allowed.
#
# Needs cargo-fuzz and a nightly toolchain, `nightly` unless FUZZ_TOOLCHAIN
# names another. The weekly run is .github/workflows/fuzz.yaml.
set -euo pipefail

if [ $# -ne 2 ]; then
  echo "usage: fuzz/run.sh TARGET SECONDS" >&2
  exit 2
fi
target=$1
seconds=$2
# libFuzzer takes 0 to mean no limit.
if ! [[ $seconds =~ ^[1-9][0-9]*$ ]]; then
  echo "SECONDS must be a whole number above 0, not '$seconds'." >&2
  exit 2
fi
# With no number, libFuzzer would leave fork mode, and with it the flags below.
workers=$(nproc 2>/dev/null || getconf _NPROCESSORS_ONLN) || workers=
if ! [[ $workers =~ ^[1-9][0-9]*$ ]]; then
  echo "Cannot tell how many processors there are." >&2
  exit 2
fi
cd "$(dirname "$0")/.."

corpus=fuzz/corpus/$target
artifacts=fuzz/artifacts/$target
mkdir -p "$corpus" "$artifacts"

# Fuzz the crates that eu is built from. Cargo adds the fuzzer's own.
cp Cargo.lock fuzz/Cargo.lock

python3 fuzz/seeds.py "$target" "$corpus"

toolchain=${FUZZ_TOOLCHAIN:-nightly}
triple=$(rustc +"$toolchain" -vV | sed -n 's/^host: //p')
cargo +"$toolchain" fuzz build --target-dir fuzz/target "$target"
fuzzer=fuzz/target/$triple/release/$target
export ASAN_OPTIONS=detect_odr_violation=0

# With -fork, libFuzzer ignores timeouts and lack of memory unless told not to.
ignore=0
findings=(-name 'crash-*' -o -name 'leak-*' -o -name 'timeout-*' -o -name 'oom-*')
if [ "$target" = fuzz_evaluator ]; then
  ignore=1
  findings=(-name 'crash-*' -o -name 'leak-*')
fi

# eu's limits on nesting are sized for the 256 MiB stack that it gives its
# threads (src/common/depth.rs). The fuzzer runs a target on the main thread,
# and AddressSanitizer makes each frame larger.
ulimit -s 1048576 2>/dev/null || ulimit -s "$(ulimit -H -s)"

# Not `cargo fuzz run`, which builds again after a crash, to print the input.
work=$(mktemp -d)
started=$work/started
touch "$started"
# Runs too if the script is stopped, so that only findings are ever reported.
tidy() {
  find "$artifacts" -type f -newer "$started" ! \( "${findings[@]}" \) -delete
  rm -rf "$work" "$corpus.minimised"
}
trap tidy EXIT
status=0
"$fuzzer" -fork="$workers" \
  -artifact_prefix="$artifacts/" -max_total_time="$seconds" -max_len=4096 \
  -timeout=30 -rss_limit_mb=2560 \
  -ignore_timeouts="$ignore" -ignore_ooms="$ignore" "$corpus" || status=$?

# The exit status alone does not say whether there was a finding. It is 0 after
# a crash on an input that was already in the corpus, and 70 or 71 if the last
# worker to stop met a timeout or ran out of memory, even one to be ignored.
fail_on_findings() {
  local found
  found=$(find "$artifacts" -type f -newer "$started" \( "${findings[@]}" \))
  if [ -n "$found" ]; then
    printf 'Inputs that %s failed on:\n%s\n' "$target" "$found" >&2
    exit 1
  fi
}
fail_on_findings
case $ignore$status in
  00 | 10 | 170 | 171) ;;
  *)
    echo "$target stopped with status $status and left no input." >&2
    exit "$status"
    ;;
esac

# Keep only the inputs that add coverage. The next run replays them all before
# it fuzzes, and that counts towards its time. After a finding, which this can
# make too, the corpus is left as it is, so that the next run meets the same
# input. It gets ten minutes at most, where there is a `timeout`.
limit=()
if command -v timeout >/dev/null; then
  limit=(timeout -s KILL 600)
fi
minimised=$corpus.minimised
rm -rf "$minimised"
mkdir "$minimised"
status=0
${limit[@]+"${limit[@]}"} "$fuzzer" -merge=1 -artifact_prefix="$artifacts/" -max_len=4096 \
  -timeout=30 -rss_limit_mb=2560 "$minimised" "$corpus" >"$work/log" 2>&1 ||
  status=$?
fail_on_findings
if [ "$status" -eq 0 ] && [ -n "$(ls -A "$minimised")" ]; then
  before=$(find "$corpus" -type f | wc -l)
  mv "$corpus" "$work/corpus"
  mv "$minimised" "$corpus"
  echo "$target: kept $(find "$corpus" -type f | wc -l) of $before inputs."
else
  tail -n 20 "$work/log" >&2
  echo "$target: could not minimise the corpus; kept it all." >&2
fi
echo "$target: no findings."

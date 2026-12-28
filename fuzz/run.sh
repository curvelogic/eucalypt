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
cd "$(dirname "$0")/.."

corpus=fuzz/corpus/$target
artifacts=fuzz/artifacts/$target
mkdir -p "$corpus" "$artifacts"

# Fuzz the crates that eu is built from. Cargo adds the fuzzer's own.
cp Cargo.lock fuzz/Cargo.lock

python3 fuzz/seeds.py "$target" "$corpus"

toolchain=${FUZZ_TOOLCHAIN:-nightly}
triple=$(rustc +"$toolchain" -vV | sed -n 's/^host: //p')
cargo +"$toolchain" fuzz build "$target"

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
started=$(mktemp)
trap 'rm -f "$started"' EXIT
status=0
ASAN_OPTIONS=detect_odr_violation=0 \
  "fuzz/target/$triple/release/$target" -fork="$(nproc)" \
  -artifact_prefix="$artifacts/" -max_total_time="$seconds" -max_len=4096 \
  -timeout=30 -rss_limit_mb=2560 \
  -ignore_timeouts="$ignore" -ignore_ooms="$ignore" "$corpus" || status=$?

# The exit status alone does not say whether there was a finding. It is 0 after
# a crash on an input that was already in the corpus, and 70 or 71 if the last
# worker to stop met a timeout or ran out of memory, even one to be ignored.
found=$(find "$artifacts" -type f -newer "$started" \( "${findings[@]}" \))
find "$artifacts" -type f -newer "$started" ! \( "${findings[@]}" \) -delete
if [ -n "$found" ]; then
  printf 'Inputs that %s failed on:\n%s\n' "$target" "$found" >&2
  exit 1
fi
case $ignore$status in
  00 | 10 | 170 | 171) echo "$target: no findings." ;;
  *)
    echo "$target stopped with status $status and left no input." >&2
    exit "$status"
    ;;
esac

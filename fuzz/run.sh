#!/usr/bin/env bash
#
# Fuzz one target for a fixed time, keeping its corpus.
#
#   fuzz/run.sh TARGET SECONDS
#
# Inputs start from fuzz/corpus/TARGET, if there is one, and from the
# repository's own files (fuzz/seeds.py). New inputs that reach new code are
# added to fuzz/corpus/TARGET. An input that crashes the target is written to
# fuzz/artifacts/TARGET and the script fails.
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

limits=(-max_total_time="$seconds" -max_len=4096 -timeout=30 -rss_limit_mb=2560)
if [ "$target" = fuzz_evaluator ]; then
  # A program may rightly run for ever, or use all the memory it is allowed,
  # so only a crash is a finding here.
  limits+=(-ignore_timeouts=1 -ignore_ooms=1)
  trap 'rm -f "$artifacts"/timeout-* "$artifacts"/oom-*' EXIT
fi

toolchain=${FUZZ_TOOLCHAIN:-nightly}
triple=$(rustc +"$toolchain" -vV | sed -n 's/^host: //p')
cargo +"$toolchain" fuzz build "$target"

# Not `cargo fuzz run`, which builds again after a crash, to print the input.
ASAN_OPTIONS=detect_odr_violation=0 \
  "fuzz/target/$triple/release/$target" -fork="$(nproc)" \
  -artifact_prefix="$artifacts/" "${limits[@]}" "$corpus"

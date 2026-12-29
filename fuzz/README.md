# Fuzz targets

Four [cargo-fuzz](https://rust-fuzz.github.io/book/cargo-fuzz.html) targets.
Each takes arbitrary bytes and must never panic.

| Target | What it runs |
|---|---|
| `fuzz_type_dsl` | the parser for type annotations |
| `fuzz_parser` | the eucalypt parser |
| `fuzz_loader` | the YAML, JSON, TOML, CSV, XML, JSONL and text importers |
| `fuzz_evaluator` | parsing to rendering, with no prelude |

`.github/workflows/fuzz.yaml` runs them every Sunday, for 20 minutes each, and
keeps the inputs that reached new code for the next run. A crash fails the run,
and its summary gives the input and how to reproduce it. So does an input that
takes 30 seconds or 2.5 GB, except in `fuzz_evaluator`, where a program may
rightly run for ever.

After a run with no findings, only the inputs that add coverage are kept, as the
next run replays them all before it fuzzes.

To run one yourself, with a nightly toolchain and `cargo install cargo-fuzz`:

```sh
fuzz/run.sh fuzz_parser 60
```

`fuzz/seeds.py` takes the starting inputs from the repository's own programs and
data files. `fuzz/programs/` holds a few that need no prelude, for the
evaluator. When a crash is fixed, add its input to the tests of the code at
fault: nothing here is replayed by `cargo test`.

# The prelude blob and the source-prelude fallback

Every `eu` invocation loads the standard library (`lib/prelude.eu`) before
running user code. There are two ways this happens:

1. **Blob path (default, and what release binaries embed).** A
   pre-compiled `lib/prelude.blob` — built by `cargo xtask
   prelude-compile` — is embedded into the binary at compile time
   (`src/driver/resources.rs`, gated on `cfg(prelude_blob_ok)`, set by
   `build.rs` when the blob is present and its embedded source hash
   matches the inputs it was built from: `lib/prelude.eu`, the intrinsic
   catalogue, the demand analysis and bytecode encoder, the STG sources
   with their intrinsic wrappers, and the parser and core front end). At
   runtime the prelude's operators, type summary, and compiled STG globals
   are loaded straight from the blob; the prelude source is never parsed,
   cooked, or merged.
2. **Source-prelude fallback.** Used when no blob is embedded (a plain
   checkout with `lib/prelude.blob` absent — it is git-ignored — or a
   stale blob whose hash doesn't match), or when explicitly requested via
   `--source-prelude` / `EU_SOURCE_PRELUDE=1`. `lib/prelude.eu` is loaded,
   translated, and merged into the user's core expression like any other
   input, then compiled from scratch on every invocation.

## Where the blob is built

`build_prelude_blob` in `src/driver/prelude_blob.rs` builds the blob, in the
main crate beside the driver code that compiles the prelude from source. Its
module comment lists the steps. It reads its inputs from the workspace it is
given and returns a `PreludeBlob`; it writes nothing. `cargo xtask
prelude-compile` calls it and writes `lib/prelude.blob`, and must do nothing
else that shapes the blob: the freshness hash covers
`src/driver/prelude_blob.rs`, not xtask.

The same inputs give the same bytes, wherever the workspace is. In a build
with a blob, `tests/wire_format_enforcement_test.rs` builds it again and
compares it with the embedded one byte for byte.

To check that a change leaves the blob's contents alone, build it before and
after from the same `lib/prelude.eu` and compare all but the first 32 bytes,
which hold the freshness hash (`cmp -i 32 before.blob after.blob`).

## The two paths are correctness-equivalent but not performance-equivalent

Both paths produce identical results for identical eucalypt programs — the
fallback exists precisely so a plain checkout without a generated blob
still works correctly. But they are **not tick-equivalent** on
arithmetic-dense, strictly-recursive code. On a naive Fibonacci
(`fib(n): if(n <= 1, 1, fib(n - 1) + fib(n - 2))`, `fib(30)`):

| Configuration | VM ticks |
|---|---|
| Blob embedded | 88,853,885 |
| `--source-prelude` fallback | 98,277,770 (+10.6%) |

### Why

Root-caused in bead `eu-2sa6.5` (2026-07-13). It is **not** a gap in
fused-primop codegen — `emit_fixtures_and_globals`
(`src/eval/bytecode/encode.rs`) emits byte-identical fused `Op::FusedPrimop`
encodings for the intrinsic global forms on both paths. The actual cause is
that demand analysis infers different strictness for user-defined
recursive functions on the two paths:

- **Blob path**: the prelude is never merged into user code, so
  references like `<=`, `+`, `-` remain `Var::Free` in the user's core
  expression. `Loader::inject_prelude_inlinable_bindings`
  (`src/driver/source.rs`) injects the blob's pre-computed
  `inlinable_bindings` set — a small, already-resolved subset of prelude
  combinators and intrinsic aliases — as a flat `Let` immediately before
  the general inline pass, matched by free-variable name. This exposes the
  strict, `Case`-on-first-argument shape of the arithmetic/comparison
  intrinsics to demand analysis, which can then infer that (e.g.) a naive
  `fib`'s recursive argument is used strictly — no thunk is allocated for
  `n - 1` before the recursive call.
- **Source-prelude path**: the prelude *is* merged into user code
  (`merge_units`), so by the time `cook()` runs every prelude reference
  has already been resolved to `Var::Bound` inside one large merged
  `letrec` — confirmed directly via `eu dump cooked --debug-format`, which
  shows zero `Var::Free` nodes and thousands of `Var::Bound` ones on this
  path. There is no free-variable name left for a
  `inject_prelude_inlinable_bindings`-style injection to intercept, and the
  general inline pass (`tag_combinators` + `reduce::inline_pass`) does not
  perform the same fold — a sweep of 2 through 12 inline iterations left
  ticks unchanged at 98,277,770, ruling out "just iterate further" as a
  fix. `fib`'s recursive argument is inferred `Lazy`, so each call
  allocates and later forces a thunk.

Unifying the two paths — making the source-prelude fallback build the same
in-memory global-slot / `Ref::G` structure the blob embeds, rather than
merging prelude source directly — is a real fix, but a substantial one. It
is tracked as a follow-on bead and deliberately deferred so it doesn't run
ahead of the 0.13 lever-(a) predecoded-IR work.

## Demand signatures (eu-oaz72.77)

The blob carries a demand signature for each prelude global, by slot
(`PreludeBlob::demand_signatures`). `cargo xtask prelude-compile` derives
them by running the demand analysis (`derive_top_level_signatures` in
`src/core/analyse_demand.rs`) over the merged prelude core: the same
analysis source mode runs over the prelude. A signature records which
arguments the binding's own lambda forces on every path. An alias takes
the signature of the function it names (`zip-with: map2`), and a partial
application the signature of its function less the arguments it supplies
(`zip: zip-with(pair)`); a block or other value has none (eu-oaz72.92).
The analysis reads an application spine as one call, so a pipeline step
such as `xs nil? then(d, xs head)` saturates `then` and `head-or` is
strict in its list, and a call of a conditional written through an alias
or a wrapper (`if: __IF`, `then(t, f, c): if(c, t, f)`) joins its branches
as a call of `__IF` does, where the analysis can see the wrapper: in the
prelude analysed at blob build, and in a user program's own definitions.

In blob mode the demand analysis of the user program also takes these
signatures, for calls whose callee is a free variable naming a prelude
global, as source mode's analysis of prelude and program together sees
them. It takes only their signatures: a user call of the blob's `if` or
`then` does not join its branches, which is sound but less precise than
source mode, where the call has been inlined to `__IF`.

The STG compiler uses these signatures for a call whose callee is a free
variable resolving to a prelude global, both in user code at run time and
for intra-prelude calls when the blob is compiled. It looks them up by the
global's slot, never by name, so a user helper named like a prelude
function neither lends nor borrows a signature. A complex argument in a
strict position is evaluated before the call; every other argument stays
lazy.

The signatures replace a hand-written table that claimed more strictness
than the prelude has for 31 of its 64 entries
(`docs/superpowers/reports/2026-11-13-prelude-demand-signatures-design.md`).
Because they are derived, they cannot drift from the definitions. The
blob's freshness hash covers the analysis sources
(`DEMAND_ANALYSIS_PATHS` in `src/eval/stg/wire_format.rs`), so a blob whose
signatures came from an older analysis is stale, not misread.

## Arities (eu-oaz72.80)

The blob also carries the arity of each prelude global, by slot
(`PreludeBlob::arities`). `cargo xtask prelude-compile` reads it from each
peeled binding's form (`prelude_arities` in `src/eval/stg/arity.rs`): a
lambda's parameter count, an intrinsic's catalogue arity, the arity of the
global an alias names (`zip-with: map2`), or what a partial application
leaves to supply (`zip: zip-with(pair)`). A block or other value has none.

The STG compiler compiles a call to `DirectApp` (exact-arity dispatch,
which skips pushing an `ApplyTo` continuation) when the call supplies
exactly the callee's arity: an intrinsic's catalogue arity, a let-bound
lambda's parameter count, or a prelude global's arity from this table.
Arity is kept apart from the demand signatures so that what is known of a
callee's strictness never changes how a call to it is dispatched. Every
prelude global is stored as an arity-0 thunk, so the arity cannot be read
from the global's form at run time; it travels in the blob instead. The VM
checks the arity again and falls back to an ordinary application on a
mismatch.

The hash also covers every `.rs` file under `src/eval/stg/` and
`src/eval/machine/intrinsic.rs` (`STG_SOURCE_ROOTS`), because the blob
bakes in the encoded intrinsic wrapper globals and the wrapper bodies
inlined into prelude code. Editing a hand-written wrapper (for example in
`src/eval/stg/force.rs`) therefore marks a local blob stale, and the build
falls back to the source prelude, with a warning, until `cargo xtask
prelude-compile` is rerun (eu-ox7qz).

It covers the parser and the core front end too (`FRONT_END_SOURCE_ROOTS`):
`src/syntax/rowan/` and the input, import and span modules beside it, and
the core passes that `prelude-compile` runs before STG compilation
(`src/core/desugar/`, `cook/`, `transform/`, `inline/`, the core expression
and metadata, and the type-annotation renderer in
`src/core/typecheck/parse.rs`, with the `types.rs` it uses, that the
desugarer calls). Editing any of them marks a local blob stale in the same
way (eu-d3ydw). The type checker proper, `src/core/verify/`,
`src/core/simplify/`, `src/core/analyse/` and the dump and error modules
are left out, since nothing in them can change a generated blob;
`tests/wire_format_enforcement_test.rs` makes every file under `src/core`
and `src/syntax` either hashed or excluded with a stated reason.

The same list holds the code `prelude-compile` runs the front end through
outside `src/core` and `src/syntax`: `src/driver/source.rs` (the
`SourceLoader`), `src/driver/unit_interface.rs` (the operators and monad
specs baked into the blob) and `src/driver/io.rs` (the `io` and `args`
pseudoblocks), `src/common` (source maps) and `src/import` (the YAML
importer), and the content of `build-meta.yaml`, which is loaded as the
`__build` unit. Editing any of them, or regenerating `build-meta.yaml`
locally with `eu build.eu -t build-meta`, marks a local blob stale until
`cargo xtask prelude-compile` is rerun (eu-j1vpq).

## The type checker's summary of the prelude

`eu check` and the language server do not check the prelude along with each
file. They check it once per process, whole, and keep a summary of it: the
types of its bindings, its type aliases and which of its functions branch
(`src/driver/check.rs`). Each file is then checked by itself against that
summary, so the language server does not read the prelude again after every
edit. The summary is kept in memory, never on disk, and the results are
the same as those of checking file and prelude together.

## What this means in practice

- **Released binaries are unaffected.** `cargo xtask prelude-compile` runs
  before every release build (`.github/workflows/build-rust.yaml`,
  `test-bytecode-blob` / release jobs), so shipped binaries always embed
  the blob and never take the source-prelude tick handicap.
- **A plain `cargo build`/`cargo test` on a fresh checkout** — where
  `lib/prelude.blob` has not been generated — silently uses the
  source-prelude fallback. This is correct but ~10% slower on
  arithmetic-heavy workloads. Run `cargo xtask prelude-compile` locally if
  you are taking performance measurements.
- **`tests/tick_parity_test.rs`** is a tripwire, not a fix: it asserts the
  source-prelude tick handicap on a small fused/strict-recursion fixture
  stays within its documented bound (capped at 12%, with headroom over the
  measured ~10.6%). It only has teeth when the `eu` binary it spawns
  embeds a blob — see the `tick-parity` CI job, which generates one first.
  If you are benchmarking anything performance-sensitive, always confirm
  which path is active (`cargo xtask prelude-compile` beforehand, or check
  for the `precompiled prelude not found` build warning).

## Prelude mode in CI (eu-1tkk.7.43)

Prelude mode is an explicit dimension of the `cargo test` matrix, not a side
effect of which job runs which target. Two jobs form the pair, and both say so
in their names:

| job | mode |
|---|---|
| `Test Suite (blob mode, shipped path)` | blob — the primary full `cargo test`, on the path releases take |
| `Test Suite (source-prelude fallback, no blob)` | no blob — the full `cargo test` again, keeping the fallback exercised |
| `Blob-mode cargo tests (all mode-sensitive targets)` | blob, via `scripts/blob-mode-tests.sh` |

The blob-mode target list is **derived from the tree**, not maintained by
hand. A target counts as prelude-mode-sensitive if it spawns the `eu` binary
(`CARGO_BIN_EXE_eu` — `src/bin/eu.rs` is the only caller of
`driver::eval::maybe_load_prelude_blob` besides the in-process tester) or is
gated on `cfg(prelude_blob_ok)`. A new test target that spawns `eu` is
therefore swept from its first CI run with no workflow edit.

Two things follow when you write a mode-sensitive test.

- **Gate a blob-only assertion on `cfg(prelude_blob_ok)`, and say why.**
  Without the gate it runs blob-less too, where it either fails for the wrong
  reason or — worse — passes vacuously. Register the file in
  `tests/gate_liveness.rs`; that registry is enforced, and it now requires the
  named CI job to *run* the target, not merely build a blob.
- **Check the comparison is not a tautology.** `eu check` returns from
  `bin/eu.rs` before `maybe_load_prelude_blob` is reached, so
  `EU_SOURCE_PRELUDE=1` makes no difference to it; a blob-vs-source comparison
  has to drive the eval path (`eu --strict <file>`) to compare two different
  pipelines.

A target that genuinely fails under a blob is recorded in
`scripts/blob-mode-tests.sh` with its bead, ratchet-style: it is skipped in
the whole-target run and required to *still fail* on its own, so fixing it
turns CI red until the line is deleted.

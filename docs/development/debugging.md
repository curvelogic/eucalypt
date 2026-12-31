# Debugging Tools

This page documents the debugging and diagnostic tools available for
eucalypt developers. These are primarily useful when investigating GC
bugs, runtime errors, compiler issues, or performance problems.

<!-- doctest file=myfile.eu
x: 1
-->

## Environment Variables

<!-- The one full list of variables; tests/doc_lists_test.rs checks it. -->

### GC Debugging

#### `EU_GC_POISON=1`

Fill swept memory with a `0xDE` poison pattern after each garbage
collection cycle. Detects use-after-free bugs by checking for the
poison pattern in `mark()` — if a live GC root references memory
that has been poisoned, the collector panics immediately with the
object address and type name.

Also enables **hole verification** in the bump allocator. When a
block is recycled, every free hole in it is poisoned, not only the
first. Until the next collection redraws the holes, the allocator
checks each hole as it moves into it, and panics with `GC HOLE` if
any byte is no longer poison. Anything else in a hole means a write
through a stale pointer, or a live object in a line the collector
failed to mark.

Use this when investigating segfaults, heap corruption, or
non-deterministic runtime failures.

#### `EU_GC_VERIFY=1`

After each GC mark phase, re-traverse from roots and verify that
every reachable object was marked. Panics if any unmarked-but-reachable
objects are found. This catches bugs where the mark phase misses
objects due to incorrect scanning, missing root registration, or
pointer update errors. It also panics if marking meets a stale forwarded
pointer, though level 2 is the full check for one
([Verifying forwarding](gc-implementation.md#verifying-forwarding-eu_gc_verify-eu-oaz72136)).

Moderate performance cost — roughly doubles collection time.

#### `EU_GC_VERIFY=2`

Full multi-checkpoint structural verification of the heap during
garbage collection. Level 2 implies level 1 (mark completeness is
checked). Additionally verifies:

**Post-mark (Checkpoint 1):**
- Every marked object has a valid header (tag 0-15, plausible
  allocation length)
- Every marked object's full allocation (header + payload) has all
  covering Immix lines marked in the block's LineMap
- This catches the class of bugs where objects straddling line
  boundaries have only partial line marking

**Post-evacuation (Checkpoint 2, evacuation collections only):**
- Evacuation target blocks have their lines properly marked
- Prevents lazy sweep from recycling blocks containing evacuated
  copies of live objects

**Post-update (Checkpoint 3, evacuation collections only):**
- Evacuation target blocks are properly integrated into the heap
  after `finalise_evacuation()`
- No reference reachable from the roots still points at the old copy of an
  object that has moved

**Post-sweep (Checkpoint 4):**
- Block list disjointness — no block appears in multiple HeapState
  lists (head, overflow, rest, unswept, recycled)
- Recycled blocks have no marked lines (fully clear)
- Blocks in the rest list have at least one marked line (contain
  live data)

Significant performance cost — builds verification indexes at each
checkpoint. Intended for test suite runs, not interactive use:

```sh
EU_GC_VERIFY=2 cargo test --test harness_test
```

#### `EU_GC_STRESS=1`

Force selective evacuation on every GC collection, regardless of
heap pressure. This exercises the evacuation and pointer-update paths
on every cycle, catching bugs that only manifest when objects are
relocated. Without this, evacuation only triggers under memory
pressure, making evacuation bugs hard to reproduce.

Combine with `EU_GC_VERIFY=2` for maximum coverage:

```sh
EU_GC_STRESS=1 EU_GC_VERIFY=2 cargo test
```

#### `EU_GC_INTRINSIC_COLLECT=N`

Collect at every `N`th point where a `Rooted` built-in may be collected:
each allocation it makes through its context `Cx`, and each evaluation it
asks for (see *Built-ins* in
[Garbage Collection Implementation](gc-implementation.md)). `1` collects at
every one; `0` is the same as leaving it unset. In an ordinary run a
collection inside a built-in is rare, so a value the built-in failed to root
goes unnoticed. Each of these collections first retires the head and overflow
blocks and afterwards sweeps every block, so whatever it did not reach is
freed and reused at once.

Combine with `EU_GC_STRESS=1`, which moves whatever can be moved, and
`EU_GC_POISON=1`, so that a stale pointer crashes or trips the poison check:

```sh
EU_GC_INTRINSIC_COLLECT=1 EU_GC_STRESS=1 EU_GC_POISON=1 eu myfile.eu
```

`1` is slow for a built-in that does much work: each point costs a whole
collection. Use a small input, or a larger `N` over a large one.

It also makes a builder, the part of a built-in that may not be collected,
panic if it makes more than 1,024 allocations.

A debug knob only: these collections skip the checks an ordinary one makes
afterwards, so `--heap-limit-mib` is not enforced at them, and taking a fresh
head block afterwards can grow the heap past the limit. Do not combine it with
a heap-limit test.

### Runtime Diagnostics

#### `EU_ERROR_TRACE_DUMP=1`

On every execution error, dump the full environment trace and stack
trace Smid details as diagnostic notes. Useful for debugging which
source locations are available at the point an error is raised —
helps investigate missing or incorrect source location propagation
in error messages.

#### `EU_IO_TRACE=1`

Trace all `io.shell` and `io.exec` commands to stderr before
execution. Shows the command string and whether stdin is piped. Also
traces exit codes on completion and errors on failure.

```text
IO TRACE: shell "echo hello"
IO TRACE: -> exit 0
IO TRACE: exec "ls" ["-la"]
IO TRACE: -> exit 0
```

#### `EU_ENV_DEPTH_HISTOGRAM=1`

At the end of a run, print to stderr how far through the chain of environment
frames each lookup of a local value went, and how far through the globals.

#### `EU_ENV_LAYOUT_HISTOGRAM=1`

At the end of a run, print to stderr how the frames that lookups visit are laid
out in memory.

### Choosing What Runs

#### `EU_PREDECODE=0`

Run from the bytecode's bytes, not from the pre-decoded instructions. Results
are the same. If a fault appears only one way, it is in decoding or dispatch.
This path is due to be removed.

#### `EU_SOURCE_PRELUDE=1`

Compile the prelude from source, as `--source-prelude` does, in a binary that
holds it compiled. If a fault appears only one way, look at how the prelude
blob is built or used
([The prelude blob](prelude-blob.md)).

#### `EU_CACHE_HOME=<dir>`

Keep the cache of git imports under `<dir>` instead of the home directory.

### Process Parallelism (`par-map` and friends)

HIGHLY EXPERIMENTAL, macOS/Linux only (see
[Parallel Evaluation](../guide/parallelism.md)). All `EU_PP_*` variables below
are unix-only: on Windows the fork path does not exist, so they have no
effect and `par-*` is always the sequential fallback.

The parallel path is unobservable by design — same value, same errors, same
order — so a build that never forks looks exactly like a working one. These
exist to tell them apart, and to force the fork path in tests.

#### `EU_PP_TRACE=1`

Report to stderr which path each `par-*` call took, and why:

```text
par-map: 20000 elements — forked 13 workers
par-sum: 1 elements — sequential (below threshold)
par-max: 4096 elements — sequential (process is not a declared fork-safe host)
par-map: 4096 elements — sequential (fork path declined)
```

"not a declared fork-safe host" is the normal answer outside the `eu` CLI:
forking is unsafe unless the process owner can vouch that its other threads are
parked, so only `src/bin/eu.rs` opts in (past the LSP branch). The LSP server,
the WASM API, embedders and the test harness never fork; `par-*` is sequential
there, which is the identical result.

#### `EU_PP_THRESHOLD=<n>`

Fewest elements for which forking is considered (default 2). Set it above the
length of the list to force the sequential path, for example to compare the
two.

#### `EU_PP_WORKERS=<n>`

Worker count (default: available parallelism minus one).

#### `EU_PP_STRICT=1`

Treat a fork-path fault as an error instead of falling back to sequential
evaluation.

Normally any fault in the parallel path — a worker exiting non-zero, an arena
that will not map, a corrupt or short-counted segment — is swallowed: the
parent re-runs the whole map sequentially and produces the correct answer.
That is what makes `par-*` a transparent advisory, and it is also what makes
worker-side code untestable by comparing output, because a worker that crashes
still yields the right result and exit code. `EU_PP_STRICT=1` removes the
safety net so a test (or a person) can see the fault:

```text
par-map: the parallel path failed (parallel worker 0 failed) and EU_PP_STRICT=1
forbids the sequential fallback
```

Diagnostics only. Production wants the fallback.

#### `EU_PP_ASSUME_SINGLE_THREADED=1`

Bypass the fork-safety check. For diagnostics only — it does not make an unsafe
fork safe. It applies in *any* host, including ones that deliberately never
declared themselves fork-safe (the language server, the WASM API, an
embedder), so it prints a warning to stderr the first time it takes effect.

### Crash Diagnostics

The crash signal handler installs unconditionally in `main()` (no
environment variable needed). On SIGSEGV or SIGBUS, it prints a
diagnostic to stderr showing the signal and the faulting address
before the process dies of the signal. It runs on the alternate
signal stack, so it can still report when the thread's own stack is
full. On Linux and macOS, a stack overflow is named as the cause, on the
main evaluation thread and on those the language server evaluates on.

After that come the VM's ticks and heap counters and the last garbage
collections, each with the stage it reached, so a crash inside a
collection shows as one that has not ended. They are recorded at each GC
poll, so a crash before the first poll says there are none, and ticks may
be a little behind. The handler is gated with `cfg(unix)` — not available
on Windows.

## Dump Commands

Use `eu dump <phase>` to inspect intermediate representations at
each stage of the compilation pipeline. These are the **primary
tool** for investigating compiler and core expression issues.

<!-- The one full list of phases; tests/doc_lists_test.rs checks it. -->
| Command | Shows |
|---------|-------|
| `eu dump ast <file>` | Parsed syntax tree |
| `eu dump desugared <file>` | Core expression after desugaring |
| `eu dump cooked <file>` | After operator precedence resolution |
| `eu dump split <file>` | After splitting recursive `let`s into the smallest groups |
| `eu dump inlined <file>` | After hoisting and inlining |
| `eu dump pruned <file>` | After dead code elimination |
| `eu dump demands <file>` | The pruned expression, with the demand found for each binding |
| `eu dump reflatten <file>` | After nested `let` scopes are flattened again, ready to compile |
| `eu dump stg <file>` | Compiled STG syntax |
| `eu dump runtime <file>` | Runtime globals |

### Dump Flags

- `--debug-format` — Rust Debug representation showing full structure
  including de Bruijn indices
- `--embed` — a core phase (desugared, cooked, split, inlined or pruned) as
  eucalypt source, which `eu` reads back with `parse-embed: :CORE`
  ([Embed Format Reference](embed-format.md)). It is not supported yet for
  the syntax tree, STG and the other phases

### Examples

```sh
# See how an expression desugars
eu dump desugared myfile.eu --embed

# Write desugared core that runs by itself, prelude included
eu dump desugared --embed myfile.eu > dump.eu
eu -Q dump.eu

# Inspect STG output for a specific file
eu dump stg myfile.eu --debug-format

# Check what the parser produces
eu dump ast myfile.eu
```

## Recommended Debugging Workflows

### Investigating a Segfault

1. Run with poison to detect use-after-free:
   ```sh
   EU_GC_POISON=1 eu myfile.eu
   ```
2. If that doesn't catch it, add full verification:
   ```sh
   EU_GC_VERIFY=2 EU_GC_POISON=1 eu myfile.eu
   ```
3. If it only reproduces intermittently, force evacuation:
   ```sh
   EU_GC_STRESS=1 EU_GC_VERIFY=2 EU_GC_POISON=1 eu myfile.eu
   ```

### Investigating a Wrong Result

1. Use `eu dump` to inspect the pipeline:
   ```sh
   eu dump desugared myfile.eu --embed | less
   eu dump stg myfile.eu --debug-format | less
   ```
2. Compare desugared output with expected core expression
3. Run it with a debug build (`cargo run -- myfile.eu`). After each pass that
   rewrites the program, a debug build checks that every bound variable still
   refers to the binding it names, and stops with `internal compiler error:
   after <pass>, …` if one does not. The passes are in
   `src/core/transform/passes.rs`

### Investigating an Error Message

1. Enable error trace dump:
   ```sh
   EU_ERROR_TRACE_DUMP=1 eu myfile.eu
   ```
2. Check which Smids have source locations vs synthetic locations

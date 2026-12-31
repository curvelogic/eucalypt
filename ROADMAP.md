# Eucalypt roadmap

This is the plan of record for work that is still to come: the principles and
decisions that bind it, what is open and in which release, and what 1.0 needs.
[`CHANGELOG.md`](CHANGELOG.md) says what has shipped, and
[`docs/architecture.md`](docs/architecture.md) how the implementation works.

Names such as `eu-jnam` are items in the project's tracker, which holds the
detail and the design of each. Short codes such as DS1 are names for lines of
work that the tracker and the source also use.

---

## 1. What eucalypt is for

Eucalypt's centre of gravity is data: generating, templating and transforming
YAML, JSON and TOML is the prime case, and most programs write out
configuration. But it is a real lazy, pure, functional language and it carries
no false ceiling. It must extend cleanly into general computation, and we
remove artificial limits rather than advertise them.

Its peers for the data case are the configuration languages (Jsonnet, Dhall,
CUE, Nickel, Pkl, KCL, Starlark). For the general case its lineage is the lazy
functional languages (Haskell and the STG machine, Unison). Every idea is
weighed against the data case first, but general use is intended and
legitimate.

---

## 2. Principles (non-negotiable)

1. **Syntactic conservatism.** The surface syntax stays as it is. New machinery
   lives in metadata, symbols, strings, blocks, operators or idiot-bracket
   pairs, never in new keywords or statement forms. Generality comes from the
   runtime and the libraries. The owner has agreed two additions, destructuring
   declarations and explicit lambdas (§5); each needed a decision of its own,
   as any other would.
2. **Structural over nominal.** No named classes, no `implements`, no nominal
   types. Constraints refer to shapes and functions, not names.
3. **Gradual and inference-first, and cheap enough to be always on.** Types are
   advisory. A type feature must be of value when only the prelude is
   annotated. Checking runs on every evaluation and gives warnings that never
   change the output, or the exit code unless `--strict` is given.
4. **A single-threaded, lazy, pure runtime.** The soundness of the heap depends
   on stop-the-world access. IO is an explicit monad interpreted by the driver.
   Parallelism is between isolated processes, never shared mutable memory.
5. **Data tool first, with no false ceiling.** See §1.

---

## 3. Decisions (settled)

These are resolved, with their reasoning, so that they are not argued again.

### 3.1 Versions and stability

Real semver against eucalypt's real API (syntax, prelude and rendered output),
with the CI build number in `+build.N` metadata. 1.0 commits to an enumerated
stable surface, in tiers: **Stable** (syntax, prelude v1, block semantics, the
command line, import and export formats, the embedding API), **Experimental**
(the type-annotation language and the checker) and **Not covered** (internal
representations, the collector, `dump` output, the wording of errors). The
stability policy in the documentation is the full statement.

The `requires` guard checks version ranges when a file is read. The prelude
evolves through an opt-in **v2** that coexists with a frozen **v1**, and a
deprecation lifecycle retires prelude functions in order. Making deep merge the
default, if it happens, ships in a major version or behind v2, never as a
silent change.

### 3.2 Types are trusted at run time

The boundary between typed and untyped code stays **advisory and optimistic**:
an `any` value that flows into a typed position is trusted at run time, with no
cast, proxy or blame, and types are erased before execution. Sound (guarded)
gradual typing is declined: its proxies cost up to about 100 times (Takikawa et
al., POPL 2016), and eucalypt has no JIT to win that back. The static contract
is **`eu check --strict`** as a CI gate.

**What this means for code generation.** A type-directed optimisation may fire
only on a type that is **synthesised**, that is, proven from the code, and never
on one merely **trusted** across an `any`. On an unboxed path, a wrong `any`
would reinterpret a string pointer as an integer, which is memory corruption
and not a type error. An optional test mode that checks annotated inputs at run
time, off by default, would be acceptable; none exists.

### 3.3 Types are written as strings, and `s"…"` makes one a value

Type annotations stay strings in `type:` metadata, read by a dedicated parser.
No type bracket is reserved. Where a program needs a type as a value, it writes
`s"…"`, which gives first-class **type-data**, distinct from a symbol.

### 3.4 Overloading without classes

Operator and overload constraints refer to shapes and functions, not names:
`<(a, a)` means "there is a `<` at this shape". This is the whole mechanism. No
nominal typeclass system is coming.

### 3.5 Speed is won in compilation, not in the heap's representation

Two changes to how values are represented in the heap were built, measured and
reverted (§8). The changes that paid were in compilation and dispatch: strict
evaluation of what is known to be needed, bytecode, pre-decoded instructions
and fused arithmetic. So performance work goes into the code we generate and
the machine that runs it. Persistent blocks (DS1) are the exception that is
kept, because eucalypt merges blocks all the time and the case for them is
structural.

A performance claim needs measurements made under a stated protocol:
interleaved runs, ticks before wall time, and a confidence label.

### 3.6 1.0 is a milestone, not a set of features

**No feature is scheduled for 1.0.** Every capability ships in an ordinary
point release. 1.0 is the moment we decide that the surface is complete and
proven, freeze it and turn on the version contract. §6 lists its gates.

The freeze depends on the surface and not on the engine. Engine work changes no
observable result, which is what the conformance suite proves, so it may still
be under way when 1.0 is declared.

### 3.7 WebAssembly is a way to distribute eucalypt, not an engine

Compiling eucalypt programs to WebAssembly is declined. Generating the code is
the easy fifth of the work. The rest is a second runtime system: a lazy object
model, a collector, a bridge to about two hundred intrinsics and the streaming
renderer, for small runs that would probably start more slowly than now. What
is worth having is distribution: the browser build that exists, and perhaps
sandboxed WASI components later.

### 3.8 The storage of every heap value is in the collected heap

No heap object owns memory outside the garbage-collected heap (`Rc`, `Vec`,
`HashSet`, `String` and so on), the `im`, `rpds` and `imbl` crates are not used
for heap values, and there are **no finalisers**. This is ADR-002 in
[`architectural-decisions.md`](docs/development/architectural-decisions.md).
Every new value type with storage of variable size is built under this rule.

### 3.9 Hints need evidence

A hint, note or help line is shown only when the source gives evidence for it
(the name it mentions is in the failing expression, the operator is really
there), or when it states a fact about the program: what was parsed, or what
was called. A hint chosen from the run-time type of a value, or from the shape
of a name alone, is not shown.

---

## 4. Non-goals

- **A package registry.** Git with GitHub or GitLab is enough: imports pinned
  by content, a manifest in the language and version selection (W18).
- **Editions, as in Rust.** The `requires` guard and an opt-in prelude v2 cover
  the need without a desugarer that carries every old meaning.
- **Capability types.** A hermetic *mode* is planned (W17), a type system for
  capabilities is not.
- **An algebraic-subtyping (MLsub) core.** It collides with the higher-kinded
  types that shipped. Reconsider only if the bidirectional checker visibly
  creaks.
- **Nominal types or classes** (principle 2).
- **Sound gradual typing, or a run-time type check that is always on** (§3.2).
- **WebAssembly as an execution engine** (§3.7).
- **A speculative rebuild of the generational collector** (§8).
- **Shared-memory parallelism** (principle 4).

---

## 5. Open work

### 5.1 By release

| Release | Theme | Items |
|---|---|---|
| **0.17** | Native filesystem IO, destructuring and correctness | Epic eu-xind0. **EF2** file and directory IO (eu-1tkk.3); destructuring declarations (eu-jnam); one rule for lists, tuples and prefix lists in the checker (eu-mtppu); one compiler pipeline (eu-xind0.8); deleting byte dispatch (eu-1hcw); `foldl` holding on to the list it walks (eu-oaz72.180); type warnings and the compiled prelude in the browser build (eu-oaz72.20); the correctness, checker and tooling faults on the epic |
| **0.18** | New values, code as data, lambdas | **DS4** `vec.assoc` (eu-fp3dl) and `memo` (eu-wa7fn); **DS5** whole numbers of any size (eu-htryt, eu-kh5um, eu-igsa5); the syntax tree embedding (eu-1y8kq, eu-07uym, eu-x0a1a); explicit lambdas (eu-r94dv); collection inside built-in functions, with rooting enforced by type (eu-id9nt, eu-o5ubu, eu-02sqh, eu-ngn3u, eu-dxufr) |
| **0.17+** | Value model, ecosystem, surface, diagnostics | Epic eu-kc98, which has no release yet. **DS1** persistent blocks; **DS2** general `vec`; **EF1** unified effect context; **W18** modules, with **CU1** separate compilation; **W19** watch and REPL, with **CU2** incremental cache; **W17** hermetic mode; **W22** schema interop; errors that point at the bad value (eu-1tkk.7.45); labels on the failing call (eu-1tkk.7.41); more error codes (eu-kc98.4) |
| **1.0** | Decide, prove, freeze | No features: the gates in §6 |
| **After 1.0** | Candidates | §7 |

### 5.2 Effects and IO

**EF2: native filesystem IO** (0.17, eu-1tkk.3). IO is `io.shell`, `io.exec` and
their variants, with the environment, the arguments and the time. Reading a
directory tree means running `ls` or `find`, splitting one large string and
rebuilding a list. Native `io.read-file`, `io.walk`, `io.ls`, `io.stat` and
`io.glob` remove the subprocess and the text round trip, give structured
results, and can be lazy, so that a large tree is not held in full. This is a
gap in capability, not in speed. Done means that `io.walk` reads a tree of
several thousand files into a structured value in well under a second, lazily
where the consumer is lazy, with no shell.

**EF1: composing effects** (0.17+, eu-kc98.3). The `do` monad carries state,
random numbers and IO in one block. The next step is one effect context that
`io`, `state` and `random` are operations within, in place of the lifts between
them. It is one structural monad, not a stack of transformers. Typed effect
rows are the long-term end (§7).

### 5.3 The value model

- **DS1: persistent blocks** (0.17+, eu-iv2j.1). Blocks are what eucalypt exists
  to produce and merge, yet they are linked lists: a lookup takes time in
  proportion to the number of keys, and a merge copies both sides. An earlier
  attempt used reference-counted nodes outside the heap, leaked, and was
  reverted (ADR-001). A new one is built in the collected heap (§3.8). A small
  block, below about 16 keys, stays a list. A larger one gets an index from key
  to position and a persistent sequence that keeps the order of insertion, so
  that lookup is logarithmic and a merge allocates in proportion to the
  difference. The bars: rendered key order identical over the conformance
  suite, no loss in collector work, and gains shown on programs that merge
  heavily, not on microbenchmarks. Until then, large tables belong in a `dict`.
- **DS2: `vec` of any value** (0.17+, eu-iv2j.2). Today a `vec` holds scalars.
  It should hold blocks and lists too, which is the shape of CSV and JSON
  input. Growing a `vec` cheaply at its end (eu-oaz72.23) has no release.
- **DS4: fast updates and memoisation** (0.18, design agreed under eu-kc98.1).
  `vec.assoc` is a pure update, done in place on the newest version of a `vec`.
  `memo(f)` is a function that remembers its answers.
- **DS5: whole numbers of any size** (0.18, design agreed under eu-kc98.2). A
  result that does not fit in 64 bits becomes a big number instead of an error,
  with one `number` type, no new syntax and no cost to ordinary arithmetic.
  There are no exact fractions.

### 5.4 Types as values

Type-data (§3.3) feeds many uses from one source. `as-spec` turns it into a
pattern for `match?`, and `validate` and `ensure` report where a value breaks
it. What is left:

- **Optional fields** (0.17+). `name?: T` is accepted, but reading such a field
  as if it were always there is not reported (eu-j8pyr). After that, infer
  presence from use, and warn about a missing required field (eu-1tkk.4).
- **One interpreter of type-data** (eu-lzfj5). `as-spec` and `validate` walk it
  separately and can disagree.
- **Filling defaults.** Type-data that carries defaults could complete a
  partial block.
- **Schema interop** (W22, 0.17+, eu-u9xj.7). Write JSON Schema from type-data,
  and read external schemas, Kubernetes CRDs included, as contracts.
- **Reading by type.** `parse-as` could take type-data and convert what it reads
  to fit.
- **Generation.** The same type-data could make examples, fixtures and property
  test inputs.

The `t-*` lists that `to-data` gives are the documented form of type-data. They
grow by addition, and old ones stay readable.

### 5.5 EC-embed: code as data

Eucalypt has a family of **embeddings**, each a form of one internal
representation as ordinary eucalypt data:

| Embedding | Represents | Used for |
|---|---|---|
| Syntax tree, `a-*` | Source: blocks, lists, declarations, units | Programs that write or read eucalypt source |
| Core, `c-*` | The desugared core language | Building and testing the compiler's representation; what macros would build on |
| STG, `s-*` | The compiled form, before bytecode | Compiler work |
| Type, `t-*` | Types: the `to-data` form of `s"…"` | §5.4 |

They serve different ends. The **syntax tree** embedding is the path from data
to source: data, then a tree, then `.eu` text. The **core** embedding is the
path for metaprogramming over what the compiler sees. It bypasses the front
end, or quotes code. Separately, `-x eu` writes plain *values* as eucalypt
source.

**This must not die.** Neither half may be deleted as unused, and the
commitments are:

1. **Keep both alive.** The core embedding is documented in
   [`embed-format.md`](docs/development/embed-format.md), `eu dump --embed`
   writes it, `parse-embed: :CORE` reads it, and tests check the round trip.
   Its tags are a documented surface, as those of the syntax tree will be.
2. **Build the syntax tree embedding** (0.18, design agreed under eu-xind0.16).
   Today `eu dump ast --embed` says that it is not supported. First, write
   trees as source with `-x code` and `render-as(:code)` (eu-1y8kq). Then let
   programs read them with `code@`, `parse-as(:code)` and `eu dump ast --embed`
   (eu-07uym). Then `quote: :ast` on a declaration (eu-x0a1a). A tree written
   out and read back must mean the same, and tests hold it to that.
3. **Give worked examples** that write `.eu` source from data and take a parsed
   file through data and back.

**Macros stay deferred** (§7). Keeping the core embedding working keeps that
door open at no extra cost.

### 5.6 Syntax

- **Destructuring declarations** (0.17, eu-jnam): `{x y}: e` and `[a, b]: e`,
  the patterns that parameters already allow.
- **Explicit lambdas** (0.18, eu-r94dv): `λx. e`, for what sections and
  anaphora do not reach.

### 5.7 Modules, tools and reproducible output

- **W18: modules and packages** (0.17+, eu-u9xj.3). Git imports pinned by commit
  and content hash, a manifest in eucalypt syntax found by searching upwards,
  isolated namespaces, and a lock file for the whole closure, as `go.sum` is.
- **CU1 and CU2: separate compilation and an incremental cache** (0.17+,
  eu-nzps, eu-y7le). Units are merged straight after desugaring, so everything
  later sees the whole program and an edit to one file recompiles all of it.
  CU1 puts the merge off and is needed by W18 too. CU2 caches each unit's
  compiled form. Its first step is the cache's envelope: how a compiled unit is
  serialised and when it stops being valid (eu-lb0r).
- **W19: `eu watch` and a REPL** (0.17+, eu-u9xj.4). Render again on a change,
  and a thin REPL. Both rest on CU2.
- **W17: hermetic mode** (0.17+, eu-u9xj.2). Pin the clock, the environment, the
  random seed and the order of results, so that output depends on declared
  inputs alone.
- **W7: an incremental, query-based front end.** Continue it in point releases,
  for the language server and the command line together.
- **EC-hl: one grammar family for highlighting** (eu-ioz21). The compiler's own
  parser is the reference. Tree-sitter serves editors, the documentation and
  the web, and TextMate is VS Code's base layer, with a CI check that compares
  them. What is left is on the epic.

### 5.8 Diagnostics

The diagnostics epic, eu-1tkk.7, is closed: errors have structure and codes,
locations prefer the user's own code, traces are curated, and CI holds a corpus
of errors to stated rules. What is left has no release yet, and is in the 0.17+
row:

- **Point at the bad value** (eu-1tkk.7.45). An error names the operation that
  failed, not the value in the user's data that made it fail.
- **Label the failing call** (eu-1tkk.7.41), where the label now covers the
  whole declaration.
- **Give more errors a code** (eu-kc98.4).

### 5.9 The engine

- **Delete byte dispatch** (0.17, eu-1hcw). Pre-decoded dispatch is the default,
  and the older path is kept behind `EU_PREDECODE=0` only until it has proved
  unnecessary.
- **Collection inside built-in functions** (0.18, design agreed under
  eu-xind0.15). Built-in functions that build large results are converted, group
  by group, to hold their values through rooted handles, so that the collector
  can run while they do.
- **BV3: register frames** (unscheduled, eu-2sa6.2). Flat frames for the common
  case, spilled to the heap where a closure escapes. It is revived only when a
  workload that matters spends at least 25 to 30% of its time entering locals
  and walking environments.
- **CG5: type-directed code** (unscheduled, eu-u9xj.5). Unboxed arithmetic, dead
  branches and faster interpolation, on synthesised types only (§3.2). It waits
  for BV3, for a checker that records a type and its provenance for each
  expression (eu-03fg8), and for a string workload of 200 ms or more. If real
  rendering gains less than twice, it is dropped.
- **`par-*` on Windows** (unscheduled, eu-9udwg). Process parallelism forks, so
  Windows runs it in sequence. Starting fresh workers from serialised bytecode
  would fix that. A general `par-fold` has not been built either.

---

## 6. The gates of 1.0

- **The surface is complete.** Nothing that the stable tier should hold is
  still to be designed.
- **Conformance is green (W5).** The conformance suite covers every export
  format and the frozen prelude, a 24-hour fuzz run gives no panic, and the
  whole harness passes under `EU_GC_VERIFY=2`.
- **The deprecation lifecycle has been exercised** on real functions.

Then the tiers of §3.1 are ratified and frozen, and the version contract is
turned on.

---

## 7. Deferred candidates

Not scheduled. They are recorded so that they are not forgotten and can be
taken up if priorities change.

- **Macros:** compile-time metaprogramming over the core embedding (§5.5).
  Deferred, not declined.
- **First-class types** beyond `s"…"`: a `typeof` that gives type-data, and
  computation on types.
- **Other backends:** WASI components and other targets, for distribution and
  not for speed (§3.7), held to the conformance suite.
- **Streaming in bounded memory:** inputs that do not fit in the heap, large
  directory trees among them. Lines, CSV and JSON Lines files already stream
  into a program. Reading a command's output line by line would extend this to
  IO.
- **Debugging lazy evaluation:** a debug adapter, a record of why a value was
  forced, or where a value came from.
- **Effect rows:** typed effects beyond the IO monad, the far end of EF1.
- **More from diagnostics:** the path in the output document where an error
  arose (`$.report.servers[2].port`), example values that show a type error,
  and slices of the program that explain one.

---

## 8. Tried and declined

Kept so that the experiments are not repeated.

- **A generational collector (0.10).** A sticky-mark-bit collector passed every
  test and was reverted: no gain in wall time, and losses of 10% to 1500%. The
  first minor collection after each major one traces everything, live data
  dwarfed any nursery budget, and the write barrier cost more than it saved. A
  separate copying nursery is the layout that could work. Revisit only when a
  real program under memory pressure shows the need.
- **Flat closures (0.10).** Replacing linked environments with copied captures
  made variable lookup 27% cheaper and programs 2% to 10% slower. Environments
  are shallow, about two deep on average, and every frame paid for copying. The
  idea survives in BV3, for hot, deep captures only.
- **Skipping updates of values used once.** This is unsound here: rendering
  enters a block's values twice, a dynamic lookup can enter a value that
  analysis did not predict, and a function passed to `map` is written once and
  entered many times. Strictness, the other half of demand analysis, shipped.
- **A standalone move of source locations out of the bytecode.** Pre-decoding
  already does it. The stored bytecode still carries them inline, at a small
  cost on loading.

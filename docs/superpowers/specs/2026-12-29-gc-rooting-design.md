# Garbage collection inside built-in functions — design

**Status:** draft for owner review · **Date:** 2026-12-29 · **Bead:** eu-xind0.15 · **Epic:** eu-xind0 (0.17)

The owner decided on 27 December 2026 that built-in functions may trigger a
collection, with rooting enforced by type at compile time. This is the design
to approve before any of it is built. The decisions needed are in §10.

## 1. In brief

- A built-in stops receiving the raw heap view. It receives a context, `Cx`,
  and refers to heap values through **handles**: slots the collector knows
  and updates.
- Allocating needs `&mut cx`. Reading a value out of the heap borrows `cx`.
  So a value read before an allocation and used after it **does not
  compile**. No new checker is involved; it is Rust's ordinary borrow rule.
- Small, bounded pieces of work may opt out: they collect once at the start,
  if at all, and then run as they do today.
- Conversion goes module by module. A built-in that is not converted keeps
  today's interface, whose allocations never collect, so it stays as safe as
  it is now.
- A throwaway prototype converted `MERGE`, `MERGE_FAST`, `DICT.ASSOC` and
  `SET.UNION`. The compiler refused every unsafe pattern tried, and the cost
  was between nothing and 3% where the opt-out is used, against 25% for a
  large set union without it (§8).

**What it buys.** Mostly safety. "No handle is held across a force", and "a
raw pointer may be held across an allocation", are conventions kept today by
comments; both become compile errors when broken. The saving in memory is
real but narrow: a collection is due only after at least 32 MiB of
allocation, so it helps single calls that build tens of MiB. One union of
two 400,000-element sets allocated 96 MiB for a 61 MiB result.

## 2. Today

Collection happens in the machine's drive loops, every 500 steps, and
therefore also when a built-in forces a value. Allocation never collects. So:

- `MutatorHeapView` is `Copy` and allocates through `&self`. `RefPtr<T>` is a
  bare `NonNull<T>`, and `ScopedPtr` borrows the view, not the allocation
  state. None of these types says how long a pointer is good for.
- `AbiClosure` is a `BcValue` by value. Held over `force`, it dangles.
- The parallel driver is the one place that must hold values across forces.
  It pushes them on the machine's root set by hand (`gc_root_push`,
  `with_roots`) and marks safepoints with `gc_alloc_safepoint`. This design
  is that code with types on it, and uses the same root set.

## 3. The types

| Type | What it is | Good for |
|---|---|---|
| `Cx<'f, '_>` | The root frame, and the only way to the heap | One call, or one nested scope |
| `Handle<'f>` | A slot in the frame. `Copy`, four bytes | Until its frame ends |
| `Peek<'a>` | A value read out of the heap | Until the next `&mut cx` |
| `NoCollect<'a>` | What a builder is given: it allocates and cannot collect | The builder's closure |

```rust
impl<'f> Cx<'f, '_> {
    fn peek(&self, h: Handle<'_>) -> Peek<'_>;
    fn root(&mut self, read: impl for<'a> FnOnce(NoCollect<'a>) -> Peek<'a>) -> Handle<'f>;
    fn alloc(&mut self, build: impl for<'a> FnOnce(NoCollect<'a>) -> Result<Peek<'a>, E>)
        -> Result<Handle<'f>, E>;
    fn force(&mut self, h: Handle<'_>) -> Result<Handle<'f>, E>;
    fn scope(&mut self, body: impl for<'i> FnOnce(&mut Cx<'i, '_>) -> Result<Handle<'i>, E>)
        -> Result<Handle<'f>, E>;
}
```

- **`alloc` collects first and builds second.** It asks whether a collection
  is due, collects, and only then runs the builder, which reads its handles,
  allocates and fills in the object. The raw pointers inside a half-built
  object therefore never live through a collection.
- **`scope`** drops everything rooted inside it except its result, on the
  error path too. Loops and recursion use it to keep the frame small. The
  root set counts towards the heap limit, as the continuation stacks do.
- **`for<'a>` and `for<'i>`** are what stop a pointer or a handle leaving
  its closure through a captured variable.
- **`force` has the same shape as `alloc`,** so the two hazards have one
  rule.
- **Slots hold more than values.** A dict's list key has no `Native` form, so
  the root set's element becomes an enum: a value, or a dict key. The
  prototype did not need this, as it only used number keys.

These are the prototype's results for the four mistakes that matter:

| Mistake | Compiler |
|---|---|
| Read a value, allocate, use the value | E0502, `*cx` is already borrowed |
| Collect while building an object | E0501, E0500 |
| Keep a handle after its scope ends | "lifetime may not live long enough" |
| Carry a pointer out of a builder | E0521, "borrowed data escapes" |

They become `compile_fail` doc tests on `Cx`, so that a later change cannot
loosen the types unnoticed.

**Closing the door.** While any module is unconverted, `NoCollect` can hand
out today's raw view for old helpers to use, and a `RefPtr` can escape
through one. When the last module is converted that access goes, `execute`
loses its view, and each built-in module gets `#![forbid(unsafe_code)]`.
Without a view or `unsafe`, a stray `RefPtr` cannot be read. Three places
need an exemption or a small move first: the parallel driver's `fork.rs` and
`arena.rs`, and `render_to_string.rs`.

**Pinning** stops an object moving; it does not keep it alive. A borrowed
`&str` from `cx.peek` needs no pin, because it cannot be held over an
allocation. Where one must be, a pinned string is made from a handle, which
roots it as well.

## 4. Arguments

The machine passes `&[Ref]`, a view of a `BifFrame` which a collection
rewrites in place. That is sound only while nobody copies a pointer out of
it, and it leaves a shared slice in use while its contents change.

A converted built-in gets `Args`: a count, with no pointer in it.
`cx.arg(i)` reads argument `i` from the innermost `BifFrame`, which already
roots the environment and constants, and gives a `Handle`. Typed readers sit
on top: `cx.num(i)`, `cx.str(i)`, `cx.dict(i)`, `cx.elements(i)`.

This is where eu-xind0.9 is heading. Its second PR (#1509) puts every
argument reader on one helper, `native_arg`, with one error, `wrong_type`. The
typed readers are those helpers with `cx` in place of `(machine, view)`, and
the errors do not change. Its table will declare each built-in's name, arity
and argument types once. The design needs one column more: whether the body
is `Raw(execute)` or `Rooted(run)`. The dispatcher reads it, and a test lists
the `Raw` rows left, so the list can only shrink. Until the table exists, a
provided method on `StgIntrinsic` does the same job.

## 5. One built-in, before and after

`MERGE` collects the entries of two blocks by key, right-hand entries
winning, and builds one list. Before:

```rust
fn execute(&self, machine, view, _emitter, args: &[Ref]) -> Result<(), ExecutionError> {
    let l = data_list_arg(machine, view, args[0].clone())?;   // Vec<AbiClosure>
    let r = data_list_arg(machine, view, args[1].clone())?;
    let mut merge: IndexMap<SymbolId, AbiClosure> = IndexMap::new();
    for item in l.iter().chain(r.iter()) {
        let (k, kv) = deconstruct(machine, view, item)?;
        merge.insert(k, kv);
    }
    machine.return_closure_list(view, merge.into_iter().map(|(_, v)| v).collect())
}
```

Every `AbiClosure` in `merge` is a raw pointer, and `return_closure_list`
allocates twice per entry while they wait. Nothing but the allocator's policy
makes that safe. After:

```rust
fn run<'f>(&self, cx: &mut Cx<'f, '_>, args: Args) -> Result<(), ExecutionError> {
    let mut merged: IndexMap<SymbolId, Handle<'f>> = IndexMap::new();
    for list in args.iter() {
        for pair in cx.elements(list)? {
            let (key, value) = deconstruct(cx, pair)?;
            merged.insert(key, value);
        }
    }
    let values: Vec<_> = merged.into_values().collect();
    let list = cx.list(&values)?;     // may collect at every cell
    cx.give(list)
}
```

`Vec` and `IndexMap` stay ordinary Rust collections, because a handle is only
an index. `cx.list` keeps its growing list in one slot:

```rust
let acc = cx.alloc(|nc| nc.data(ListNil, &[]))?;
for item in items.iter().rev() {
    cx.alloc_into(acc, |nc| nc.data(ListCons, &[nc.peek(*item), nc.peek(acc)]))?;
}
```

## 6. Bounded work that does not collect

Rooting every node of a tree update costs more than it is worth: an insert
into a dict allocates a few dozen nodes at most. So a builder may make
several allocations, not only one. `DICT.ASSOC` becomes one `alloc` whose
builder calls today's `Dict::insert`. `SET.UNION` recurses over handles while
the two trees together hold more than 256 entries, and below that calls
today's `union_with`.

The opt-out is limited, so that it cannot become the usual way: a builder may
make at most 1,024 allocations. The stress mode counts them and panics
beyond that. Bulk storage (a string, an array's backing) is one allocation of
any size.

## 7. The safety net

**Stress mode.** `EU_GC_INTRINSIC_COLLECT` replaces `EU_GC_SAFEPOINT_COLLECT`.
`=1` collects at every `cx.alloc` and `cx.force`; `=N` at every Nth. Each
collection frees and reuses at once whatever it did not reach, as the
safepoint mode does. The types prove that converted code roots its values;
the stress mode tests what types cannot see: `Cx` itself, the old helpers a
builder calls, and that each type is traced fully.

Collecting at every allocation is too slow to run over the whole harness. In
the prototype 2,042 collections took 76 seconds under full verification, and
the harness makes at least 43,868 `DICT.ASSOC` calls. So:

- one small fixture for each converted module runs at `=1`, and its test
  requires a minimum number of collections, as
  `test_pp_gc_collects_while_building_result` does now;
- the GC-verified CI job runs the whole harness at a large N, chosen so that
  it adds no more than five minutes. That is a CI change, for the owner to
  merge.

It works: with one raw pointer deliberately kept over an allocation, the
prototype's union gave the right answer in an ordinary run and crashed at
once under stress.

**A type that holds a pointer must be traced.** Three changes, all checked to
compile on today's code:

1. `scan_and_update` loses its empty default. One type relied on it,
   `OpaqueHeapBytes`, which has nothing to update and now says so.
2. `StgObject`, which allocation requires, requires `GcScannable`. Three
   types that are never allocated by themselves lose the marker.
3. The matches on `Native` and `DictKey` name every kind, with no wildcard.
   The two copies for constants (`scan_const`, `update_const`) call the two
   for values. The root and continuation tracers name every field, with no
   `..`, so that a new field does not compile until someone decides.

Whether `scan` and `scan_and_update` agree is still for `EU_GC_VERIFY=2`.

## 8. Cost

**How `cx.alloc` decides.** It compares the heap's count of lines handed out
with the last value seen, and asks the collection policy only when that has
moved, which is about once per 32 KiB. The heap limit's own check works the
same way.

Evaluation time without collections, median of five interleaved runs, with
the spread. Release build of `f66dd28` with the source prelude, four cores.
Confidence: **measured-single**; these are to choose a design by, not to
publish.

| Program | Today | Handles | With the opt-out |
|---|---|---|---|
| 100,000 `dict.assoc` | 1.517 s (1.513–1.536) | 1.600 s (1.586–1.619), +5% | 1.531 s (1.516–1.565), +1% |
| 20 unions of 60,000-element sets | 1.092 s (1.047–1.107) | 1.364 s (1.336–1.405), +25% | 1.093 s (1.062–1.119), +3% ¹ |
| 400 merges into a 3,000-key block | 2.488 s (2.429–2.733) | 2.322 s (2.316–2.448), no slower ² | not needed |

¹ In a separate set of runs, against 1.064 s (1.037–1.085).
² The ranges overlap, so this is not claimed as a gain.

**How conversion is measured.** Ticks do not move, since a tick is a machine
step and this work is inside one. So each PR reports, before and after, on
one machine with one prelude mode:

- instruction counts under `cachegrind`, which are repeatable to about 0.1%;
- evaluation time for benches 015 to 025, and for a program that does little
  but the converted operation, in interleaved pairs as `PROTOCOL.md`
  describes;
- peak blocks for one large call.

The budget proposed is no measurable change on the benches, and at most 5% on
the single-operation program (§10, decision 3).

**The heap limit** becomes stricter and more exact. Today a call may take the
heap to twice `--heap-limit-mib` before it is stopped, because nothing can be
collected meanwhile. A converted built-in collects at the limit, and stops
only if what is live does not fit. A long call also starts to notice Ctrl-C.

## 9. Order of work

Each step is one bead, and each of its PRs needs two independent reviews.
Every step leaves `master` releasable.

1. **Tracing fails closed** (§7). Small, and useful on its own.
2. **`Cx`, `Args` and the stress mode,** with the parallel driver and its
   serialiser moved onto them. They root everything by hand already, so the
   stress mode starts on code known to be right. `with_roots` and
   `gc_alloc_safepoint` go.
3. **Merges** (`block.rs`): `MERGE`, `MERGE_FAST`, `MERGEWITH`, `DEEPMERGE`,
   and the lookups that force. After #1503, which changes them.
4. **Dict and set** (`memory/dict.rs`, `stg/dict.rs`, `stg/set.rs`). The most
   raw pointers of any module; they need the root for keys, and the opt-out.
5. **Lists, vecs, arrays and strings,** with `parse-as` and `LETTERS`, the
   largest single calls in the harness (28 MiB for `LETTERS`).
6. **Everything else:** arithmetic, time, emitters, equality, debugging.
   Many short bodies; mostly the change of argument readers. This step and
   step 5 may each take more than one PR.
7. **Close the door** (§3), and delete `execute`, the raw helpers and the
   "twice the limit" rule.

Steps 3 to 6 can stop anywhere and stay safe, because an unconverted body
still runs with an allocator that never collects. What a stop loses is the
guarantee: until step 7, an old helper called from a builder is held to the
rule by review and stress, not by the compiler.

**Not part of this.** The machine's own code (`src/eval/bytecode/`) keeps raw
pointers: it decides when to collect. Moving, generational or concurrent
collection is a separate matter.

**Documents.** `docs/development/gc-implementation.md` gets the rule in full,
in a new section on built-ins, and loses "allocation never collects" and its
advice to pin. The backend skill states it in a sentence with a link.
`debugging.md` and `CLAUDE.md` describe the stress mode. The comments that
state the convention now (`Dict`, `gc_alloc_safepoint`, `roots.rs`) go with
the code they describe. Step 2 writes the section; step 7 makes it
unconditional.

## 10. Decisions for the owner

1. **May bounded work opt out of collecting (§6)?**
   Recommended: **yes**, limited to 1,024 allocations and checked by the
   stress mode. Without it, large set unions are about 25% slower.
2. **Convert every built-in, or stop after the large ones (step 5)?**
   Recommended: **every one.** The small ones gain no memory, but only when
   the last is done can the compiler refuse a raw pointer everywhere, which is
   what was asked for.
3. **Is a cost of up to 5% on a single operation acceptable,** with no
   measurable change on the benches? Recommended: **yes**, with a step over
   the budget brought back to the owner instead of merged.
4. **What goes in 0.17?** Recommended: **steps 1 and 2 only,** and the rest in
   0.18. Those two bring the types, the stress mode and stricter tracing,
   with no change to how any ordinary built-in runs. Steps 3 to 7 are at
   least five more PRs in the collector's area with two reviews each, which
   the release should not wait for.
5. **Should a converted built-in stop at the heap limit itself,** rather than
   at twice the limit (§8)? Recommended: **yes.** It is what the option says,
   and garbage is collected before the check, so a result that fits is no
   longer refused.

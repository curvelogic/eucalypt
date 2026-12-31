# Fast updates and remembered results: design

- **Status:** Agreed by the owner, 2026-12-29: all four recommendations in §8,
  built in 0.18
- **Date:** 2026-12-29
- **Bead:** eu-kc98.1 (ROADMAP DS4). Agreed for 0.17 as a design only
- **Measurements:** [the report](../reports/2026-12-29-mutable-storage-prototype.md),
  which has every program and run

"[ran]" marks what was run, on `c5779c72` and a throwaway prototype that is
not part of this change. All figures are **measured-single**.

## 1. Summary

The bead asks how programs could update an array in place, and how to remember
results found during a recursion. It names three candidates. The answer is:

| Candidate | Recommendation |
|---|---|
| (a) Mutable arrays inside a `{ :do }`-style block | **No.** The sequencing costs more than the updates save |
| (b) Transients | **No.** Under laziness, whether a program is correct depends on evaluation order |
| (d) `vec.assoc`, a pure update that is done in place (new here) | **Yes** |
| (c) `memo(f)` | **Yes**, with two rules that keep it pure |

- **`vec.assoc(i, x, v)`** gives vec `v` with `x` at index `i`. It means what a
  copy would mean, and costs O(1) on average when `v` is the newest version,
  which in a loop it always is. It needs no new syntax, type or block.
- **`memo(f)`** is `f`, remembering its answers.
- **It is faster than a dict, but not a new class of program.** A loop that
  does nothing but update does 10 million updates in 65 s, against 97 s on a
  dict. The bead's example, 10 million *moves* of 2020 day 23, is 30 million
  updates and 50 million reads, and would take at least 5 minutes even with
  storage that cost nothing extra. The rest is the evaluator (§6).

## 2. Why laziness decides this

In eucalypt a value is computed when it is first needed, not where it is
written. The prototype has a plain in-place write, `vec.poke`. This function
reads element 0, and writes 9 to it:

```eu,notest
pokes(x): { old: x vec.nth(0) new: x vec.poke(0, 9) vec.nth(0) }

pokes(vec.of[1, 2, 3]).[old, new]   # [1, 9]
pokes(vec.of[1, 2, 3]).[new, old]   # [9, 9]
```

Asking for `new` first changes `old` [ran]. Each candidate is a different way
to stop that.

**(a) Confine it to a block.** Actions run in order, and the array cannot be
seen outside. That is sound, as in Haskell's `ST`, but:

- every read and write becomes a bind. A step of the `:state` monad, with two
  binds, takes 147 ticks and keeps 7 stack frames until the end [ran]. A cups
  move makes eight reads and writes, and takes 446 ticks in all, so at that
  rate the binds alone would cost more than the whole move does now. A built-in
  bind would be cheaper, and is not measured, but cannot beat no bind;
- nothing stops an array being returned from its block. Haskell uses a type for
  that. Eucalypt's types are advisory, so each access needs a check at run
  time;
- the algorithm has to be written in another style, and cannot use `foldl`,
  `map` or an ordinary recursive function on the array.

**(b) Transients.** An update makes the old handle unusable, and using it is an
error. In the function above, `[old, new]` would work and `[new, old]` would
fail. The user cannot see which order they get: it depends on demand, and can
change when the compiler gets better at finding strict arguments.

**(d) Let the old version answer too.** This is a known technique, called
*rerooting* or version arrays (Baker, 1978; Conchon and Filliâtre, 2007). The
newest version owns the storage. An update writes in place, and turns the
version before it into a note: "as the next one, but with 1 at index 0". Both
orders above give 1 and 9 [ran], because reading an old version still finds the
old value. The meaning is that of a copy. Only the cost differs.

## 3. `vec.assoc`

```eu,notest
vec.assoc : number → any → vec → vec        # vec.assoc(i, x, v)
vec.update : number → (any → any) → vec → vec   # vec.update(i, f, v)
```

The names and the argument order follow `dict.assoc` and `dict.update`. The
prototype has only `vec.assoc`.

- **Errors** are those of `vec.nth`: an index that is negative, not whole, or
  past the end. It never extends a vec.
- **Strict** in all its arguments, as vecs hold evaluated single values. A long
  loop still needs `foldl-strict` or `seq`, as with a dict.
- **Everything else that reads a vec** (`vec.to-list`, `vec.slice`, output, …)
  works on any version. §5 says how that is enforced.

**What reading an old version costs.** The first read moves the storage back to
the version asked for, one step per update in between. That suits a search that
backtracks: 4,096 boards of 16,000 cells took 0.2 s [ran]. It is bad for a
program that goes back and forth, such as one that reads the old row while it
writes the new one. There, each read undoes and redoes every write so far.

So storage is copied, rather than shared, in two cases.

1. **Reading.** Each version counts the steps spent on reading it. When they
   reach the length of the vec, it takes a copy of its own, and is direct from
   then on. The copy keeps the storage's count of updates, which rule 2 uses.
2. **Writing.** The *storage* counts the updates made to it, by whichever
   version. When there have been enough, the next update takes a fresh copy,
   leaves the old version its storage, and starts both counts again. Enough is
   a number between one and two lengths of the vec, mixed (by splitmix64) from
   how many copies that line of storage has made.

The second rule copies at most one element for each update, on average, because
every copy it makes starts the count again. A copy made by the first rule can
bring one copy by the second forward, as both storages then hold the same count.
The reads that led to it have already cost a length of the vec, so the total
stays in proportion to the work done. The first rule means that going back and
forth between versions costs no more, in the end, than a copy for each version
that is read. The first read of an old version still costs its distance from the
newest.

The count belongs to the storage because a count kept by each version can be
spent many times: a hundred updates made from one well-used version would take
a hundred copies. The number varies because a fixed one can fall in step with
the program. In a loop that tries an update, drops it, and makes another, every
copy could go to the one that is dropped. Runs still repeat exactly. How it is
mixed matters: the first attempt worked out each number from the last, got stuck
on one value at some lengths, and leaked there.

The first rule's copy keeps the count for the same reason. Take a loop that
tries at least as many updates as the vec has cells and then keeps one, as a
search over every cell does. The tries make the version they start from copy
itself each time round. If that copy started the count at zero, the kept update
would always be the first one counted, the newest would never get storage of its
own, and the loop would leak.

On the program that reads the old row and writes the new, at 16,000 cells:

| | time |
|---|---|
| Rerooting only | 25.0 s |
| **With both rules** | **0.34 s** |
| The same on a dict | 0.60 s |

**Memory.** An old version that nothing refers to is garbage at once: the
newest never points to it. One that is still held keeps a small object for each
update since, until the second rule gives the newest its own storage. That
matters in ordinary programs, because giving the starting vec a name at the top
level holds it for the whole run:

| 1,000,000 updates of 1,000 cells | time | peak blocks |
|---|---|---|
| start named, first rule only | 15 to 19 s | 15,775 |
| **start named, both rules** | **5.8 s** | **1,045** |
| start written inline, both rules | 5.6 s | 1,029 |
| `dict`, start named | 6.6 s | 1,166 |

At three million updates the second row still peaks at 1,045 blocks. The other
shapes that could go wrong, all measured on the prototype:

| | time | memory, max RSS |
|---|---|---|
| 3,000 results held, all made from one vec of 16,000 cells that has had 16,000 updates | 0.27 s | 87 MB |
| the same with a count for each version | 0.80 s | 833 MB |
| the same on a dict | 0.65 s | 194 MB |
| 40,000 such results, each dropped | 0.85 s | 87 MB |
| the same with a count for each version | 3.2 s | 116 MB |
| the same on a dict | 0.99 s | 194 MB |
| start named, 1,000,000 steps that each try an update, drop it and make another; 8, 24, 80, 104, 1,000 and 1,017 cells | 11 to 14 s | 65 to 66 MB |
| the same on a dict, 80 cells | 15.2 s | 65 MB |
| start named, 8 cells, 400,000 steps that each try 8 updates and then keep one | 21 s | 65 MB |
| the same if the first rule's copy starts the count at zero | 59 s | 265 MB, and growing |
| the same on a dict | 28 s | 65 MB |

The bound on copying holds for every program. The one on memory is likely and
not certain. A simulation of both rules covers loops that drop some updates and
keep one at each step. The dropped ones are made before the kept one, after it,
or in a chain. It ran at every length from 8 to 2,000 with up to eight dropped,
and at lengths 8 to 48, 64, 80 and 104 with up to twice the length dropped. It
never held more than 21 lengths' worth of small objects, nor copied more than
1.7 elements for each update. A program whose dropped updates happened to match
the sequence would hold more.

**The worst case** is a program that keeps many old versions and reads them in
no particular order. Each can end up with a copy of its own, so the memory is
the number of versions times the length. A dict shares structure between
versions and does not do this, and is the better choice there. So would be the
32-way tree in §8.

### The cups program

The labels are linked in a ring, and `next` says which cup follows each. A move
lifts three cups and puts them down elsewhere: five reads and three writes.

```eu,notest
` "one move from cup `cur`: the new links and the next cup"
turn(m, next, cur): {
  a: next vec.nth(cur)
  b: next vec.nth(a)
  c: next vec.nth(b)
  t: next vec.nth(c)
  e: destination(m, cur - 1, a, b, c)
  f: next vec.nth(e)
}.(moved(t, seq(f, next vec.assoc(c, f)) vec.assoc(cur, t) vec.assoc(e, a)))

moved(t, next): [next, t]

` "the links after `n` moves"
play(m, n, [next, cur]): (n = 0) then(next, { s: turn(m, next, cur) }.(seq(s first, seq(s second, play(m, n - 1, s)))))
```

It gives the published answer for 100 moves of the puzzle's example [ran].
The `dict` version is the same with `dict.get` and `dict.assoc`.

| 100,000 moves, without set-up | 1,000 cups | 100,000 cups |
|---|---|---|
| `dict` | 4.4 s | 8.0 s |
| `vec.assoc` | 3.0 s | 4.6 s |
| `vec.poke`, plain mutation | 2.9 s | 4.4 s |

The last row is the most that (a) or (b) could give, before the cost of their
binds or checks. `vec.assoc` is already there, within the spread of the runs.

## 4. `memo`

```eu,notest
memo : (a → b) → a → b
```

The stones of 2024 day 11, whose states turn up only as the recursion finds
them:

```eu,notest
stones: memo(count-stones)

` "how many stones `x` becomes after `n` blinks"
count-stones([n, x]): (n = 0) then(1, blink-stone(x) map({ y: • }.(stones([n - 1, y]))) sum)
```

Written without `memo` this is the plain recursion. Today's way is to pass a
dict through every call and return `[answer, dict]` from each, which the
Advent of Code guide needs a page to explain.

| 75 blinks of two stones | ticks | peak blocks |
|---|---|---|
| `memo` | 3.87 million | 1,079 |
| a dict passed through | 4.43 million | 3,500 |
| no memo (25 blinks only) | 82.6 million | 1,038 |

**How it works.** `memo(f)` holds a dict in a cell that no program can reach.
A call evaluates the argument fully and looks it up. If it is new, it stores
the unevaluated `f(k)` and returns it, so nothing runs inside the built-in.

- **A result that needs itself** meets its own unfinished entry, and gives
  today's error, "infinite loop detected" [ran].
- **Several arguments** go in a list, as above. The argument must be a valid
  dict key: a number, string or symbol, or a list of them. Anything else is an
  error that names `memo`.
- **`f` becomes strict** in its argument, since that is the key.
- **`par-map` and friends:** each worker has its own copy of the cell. Work can
  be repeated, and answers are the same.
- **Lifetime.** The answers live as long as the function. At the top level that
  is the whole run, and there is no eviction. A `memo` made inside a function is
  collected with it.

**Two rules keep it pure.** A dict treats `1` and `1.0` as one key, but
`str.of` tells them apart. In the prototype `memo(str.of)` gave `"1"` for both,
or `"1.0"` for both, depending on which was asked first [ran]. A value's
metadata could leak in the same way. So:

1. The table keeps `1` and `1.0` as different keys, and `0.0` and `-0.0` too.
2. `f` is given the key as the table holds it, without metadata, and not the
   caller's own value. It cannot see anything the table does not compare.

**The trap for users** is `g(x): memo(f)(x)`, which makes a new, empty table at
each call. It is correct and saves nothing. The documentation says to give the
memo a name of its own, and `eu check` warns when `memo(…)` is called on the
spot. The compiler must not make that mistake either: it may not copy
`memo(f)` into the places that use it. The rule against copying work under a
function already prevents this (eu-w2oi8), and a test will hold it.

**Without a built-in,** the choices are passing a dict, as above, or an
infinite lazy tree over the keys. The tree works for whole numbers, and is
awkward for strings and lists. States that can be listed in advance need
nothing new: a dict that refers to itself already does it.

## 5. The collector and the engine

- **Every value stays in the managed heap** (ROADMAP §3.8). An old version is
  its index, its value there and a pointer to the next version. The memo cell is
  one pointer to a dict.
- **No write barrier is needed.** The collector stops the program, traces
  everything and has no generations. If it ever gets them, the barrier goes in
  two places: where a version changes, and where the memo cell does.
- **A replaced value must be traced** in the version that keeps it. The
  prototype forgot this for strings.
- **Every reader must go through one door.** An old version has no storage of
  its own, so code that looks straight at a vec's elements sees none. The first
  prototype printed old versions as `[]` for this reason, since output does not
  use the usual argument helper. In the real one the elements are private to
  the vec's module, and the only way to them takes the heap view and makes the
  version direct first. A missed reader then does not compile.
- **Rooting (eu-xind0.15).** Both built-ins allocate first and change the heap
  last, with nothing allocated in between, so they fit that design's builders.
  A copy is one large allocation, made before anything is changed.
- **The bytecode engine** needs no change. These are ordinary built-ins, and
  there is no new kind of evaluation.

## 6. Speed: what stands in the way

A cups move takes about 446 ticks, of which the storage is a small part: its
five reads and three writes are one built-in call each. On the machine used:

| | per step |
|---|---|
| A loop that only counts down | 1.8 µs |
| A cups move, 1,000 cups, `vec.assoc` | 30 to 34 µs |
| 10 million moves at that rate | 5 to 6 minutes |
| One update in a loop that only updates | 6 µs |
| Needed for 10 million in a minute | 6 µs |

Five minutes is a lower bound: the puzzle has 1,000,000 cups, where memory is
slower to reach. Setting up a vec that long takes over 20 s, and two runs of
100,000 moves came to 30 and 90 µs a move.

The bead's gate is a loop step well below a microsecond. It is **not met**, and
no form of storage changes that. A fault found on the way matters more to such
loops than either built-in: a loop whose state comes from `%` or `&` keeps
about 1 GB for each million steps (eu-awt2c).

## 7. Go or no-go

| Step | Go if | Now |
|---|---|---|
| `vec.assoc` | It is faster than a dict on the cups program, at both sizes, and within 10% of plain mutation; and with the starting vec named, 3 million updates of 1,000 cells use no more than 1.1 times the memory (max RSS) of 1 million; and 3,000 results held from one well-used version use less than on a dict | **Go** |
| `memo` | It takes no more ticks than passing a dict by hand | **Go** |
| (a), mutable arrays in a block | A cups move on `vec.assoc` is under 6 µs, **and** a profile shows more than half of it in vec updates | **No-go** |
| (b), transients | Never, while evaluation is lazy | **No-go** |

The third row is the only one to look at again. It is a check on the engine
work, and needs no work of its own.

## 8. Decisions for the owner

1. **Rule out mutable arrays in a block and transients?**
   *Recommended: yes*, with the gate in §7 for the first.
2. **Add `vec.assoc` and `vec.update`, done in place with the two copy rules
   (§3)?**
   *Recommended: yes.* The alternative is the tree of 32-way nodes in
   eu-oaz72.23, whose cost is the same for every version but which copies
   several nodes at each update. It is better only for programs that keep many
   old versions and read them in no particular order. That bead would become
   this one, and keep its other two parts for later: growing a vec at its end,
   and vecs of any value (eu-iv2j.2).
3. **Add `memo(f)` as a function (§4)?** *Recommended: yes*, with the two
   rules. The alternative is metadata on a declaration, `` ` :memo ``. It would
   avoid the trap in §4, but could not be applied to a function you are given.
4. **When to build them?** *Recommended: 0.18.* They are small and separate, and
   nothing in 0.17 needs them. eu-awt2c should be fixed in 0.17.

## 9. Building it

Two beads for 0.18, a PR each, in either order. Both touch memory management,
so each needs two reviews.

1. **`vec.assoc` and `vec.update`:** the version field on a vec, the two copy
   rules, the one door for readers (§5), and the types and documentation. A
   property test compares random updates and reads of random versions with a
   model that copies. Another puts old versions through every reader: output in
   each format, conversion, slices, sampling and error messages. The programs
   in §3 are benches: the cups, the named start, the results held and dropped,
   and the loop that tries and drops, at several lengths, 80 among them, and
   with as many tries as there are cells. Memory is compared by max RSS, since
   peak blocks leave out a copy larger than a block.
2. **`memo`:** the cell, keys that keep `1` and `1.0` apart, the types, the
   warning, and the guide's *Memoising discovered states* rewritten to use it.

Both run under `EU_GC_VERIFY=2`, `EU_GC_POISON=1` and `EU_GC_STRESS=1`, with
strings among the replaced values.

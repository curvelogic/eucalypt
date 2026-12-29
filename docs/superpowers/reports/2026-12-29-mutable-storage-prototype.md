# Fast vec updates and `memo`: prototype and measurements (eu-kc98.1)

Date: 2026-12-29. For the design in
[plans/2026-12-29-mutable-storage-design.md](../plans/2026-12-29-mutable-storage-design.md).
The prototype is throwaway and in no branch; its patch is at the end.

**Set-up.** Base `c5779c72`, `cargo build --release`, source prelude (no blob),
one binary for every row. Linux cloud VM, 4 cores, Xeon 2.80 GHz, 15 GB. Nothing
else was running during the eight rounds. Times are `bytecode-eval` from `-S`.
Confidence: **measured-single**, one machine and one session. Ticks and peak
blocks are deterministic.

**The prototype** adds `vec.assoc` (rerooting, with the copy rule),
`vec.poke` (plain mutation), and `memo`. In program names, `baker` is
`vec.assoc` and `poke` is `vec.poke`. Known gaps: the value kept by an old
version is not traced when it is a string, and `memo` does not keep `1` and
`1.0` apart. No measured program holds a string in a vec.

## 1. Cups: eight interleaved rounds

`m_<storage>_<cups>_<moves>`. The order was rotated by three places each round.
Seconds, by round:

| program | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 |
|---|---|---|---|---|---|---|---|---|
| `m_dict_1000_100000` | 3.76 | 3.58 | 3.66 | 5.14 | 3.74 | 3.79 | 4.55 | 3.69 |
| `m_baker_1000_100000` | 2.90 | 2.91 | 2.92 | 4.14 | 3.95 | 3.20 | 3.00 | 2.95 |
| `m_poke_1000_100000` | 2.90 | 2.94 | 3.00 | 2.98 | 2.92 | 2.96 | 3.58 | 2.99 |
| `m_dict_1000_1` | 0.01 | 0.02 | 0.01 | 0.01 | 0.01 | 0.01 | 0.02 | 0.01 |
| `m_baker_1000_1` | 0.01 | 0.01 | 0.02 | 0.01 | 0.01 | 0.02 | 0.01 | 0.01 |
| `m_dict_100000_100000` | 9.94 | 8.79 | 9.79 | 12.45 | 11.29 | 10.55 | 8.95 | 9.63 |
| `m_baker_100000_100000` | 6.88 | 5.40 | 5.44 | 5.52 | 8.53 | 8.73 | 5.68 | 5.26 |
| `m_poke_100000_100000` | 6.46 | 6.40 | 5.55 | 5.69 | 6.60 | 6.01 | 5.98 | 6.46 |
| `m_dict_100000_1` | 2.26 | 2.87 | 2.25 | 2.40 | 2.30 | 2.28 | 3.03 | 2.28 |
| `m_baker_100000_1` | 1.54 | 1.53 | 1.55 | 1.55 | 2.12 | 1.69 | 1.67 | 1.68 |
| `m_countdown` | 1.71 | 1.63 | 1.68 | 1.68 | 1.92 | 2.23 | 1.70 | 1.64 |

| program | ticks | peak blocks |
|---|---|---|
| `m_dict_1000_100000` | 41,055,811 | 1,034 |
| `m_baker_1000_100000` | 44,741,452 | 1,028 |
| `m_poke_1000_100000` | 44,741,452 | 1,028 |
| `m_dict_1000_1` | 176,519 | 0 |
| `m_baker_1000_1` | 116,613 | 0 |
| `m_dict_100000_100000` | 59,428,755 | 23,034 |
| `m_baker_100000_100000` | 56,261,004 | 23,881 |
| `m_poke_100000_100000` | 56,261,004 | 23,881 |
| `m_dict_100000_1` | 17,600,519 | 10,129 |
| `m_baker_100000_1` | 11,600,613 | 11,614 |
| `m_countdown` | 31,000,073 | 1,026 |

Medians, less the median of the one-move run at the same size:

| 100,000 moves | 1,000 cups | 100,000 cups |
|---|---|---|
| `dict` | 3.73 s | 7.57 s |
| `vec.assoc` | 2.97 s | 3.99 s |
| `vec.poke` | 2.96 s | 4.59 s |

`vec.poke` uses the one-move run of `vec.assoc`, as making the vec is the same.
It cannot really be slower than `vec.assoc`, so differences of 15% at 100,000
cups are noise.

With 1,000,000 cups, two runs each: making the vec took 22.6 and 23.8 s, and
with 100,000 moves 31.2 and 26.8 s. Making the dict took 40.5 and 41.4 s, and
with 100,000 moves it did not finish in 100 s.

The program for `vec.assoc`, 100,000 cups and 100,000 moves. The others differ
in the names of the two functions, the two numbers and, for a dict, `ring`,
which is `((range(1, m) map(nxt)) ++ [[m, 1]]) dict.of`:

```eu,notest
` :suppress
dest(m, d, a, b, c): (d < 1) then(dest(m, m, a, b, c), (d = a ∨ d = b ∨ d = c) then(dest(m, d - 1, a, b, c), d))
` :suppress
turn(m, nx, cur): {
  a: nx vec.nth(cur)
  b: nx vec.nth(a)
  c: nx vec.nth(b)
  t: nx vec.nth(c)
  e: dest(m, cur - 1, a, b, c)
  f: nx vec.nth(e)
}.(play-on(t, seq(f, nx vec.assoc(c, f)) vec.assoc(cur, t) vec.assoc(e, a)))
` :suppress
play-on(t, nx): [nx, t]
` :suppress
play(m, n, [nx, cur]): (n = 0) then(nx, { s: turn(m, nx, cur) }.(seq(s first, seq(s second, play(m, n - 1, s)))))
` :suppress
nxt(i): [i, i + 1]
` :suppress
ring(m): ([0] ++ range(2, m + 1) ++ [1]) vec.of
` :target
r: play(100000, 100000, [ring(100000), 3]) vec.nth(1)
```

`m_countdown`:

```eu,notest
` :suppress
go(n): (n = 0) then(0, go(n - 1))
` :target
r: go(1000000)
```

**Correctness.** The same moves on the puzzle's example, `389125467`, give
`67384529` after 100 moves with each storage, as published.

## 2. Reading an old version

One run each. "Rerooting only" is a build without the copy rule.

| program | rerooting only | with the copy rule |
|---|---|---|
| `auto`, 4,000 cells | 0.79 s | 0.09 s |
| `auto`, 16,000 cells | 24.95 s | 0.37 s |
| `auto`, 16,000 cells, on a dict | 0.56 s | 0.54 s |
| `back`, 4,000 cells | 0.08 s | 0.08 s |
| `back`, 16,000 cells | 0.20 s | 0.20 s |

`auto` reads two cells of the old row for each cell it writes to the new one:

```eu,notest
` :suppress
n: 16000
` :suppress
row: range(0, n) vec.of
` :suppress
go(i, old, new): (i = n) then(new, seq(new, go(i + 1, old, new vec.assoc(i, (old vec.nth(i)) + (old vec.nth((i + 1) % n))))))
` :target
r: go(0, row, row) vec.nth(n - 1)
```

`back` searches depth first, each branch updating the board it was given:

```eu,notest
` :suppress
n: 16000
` :suppress
row: range(0, n) vec.of
` "depth-first search over 2^d boards, each branch updating the board it was given"
search(d, v): (d = 0) then(v vec.nth(0), search(d - 1, v vec.assoc(d, 1)) + search(d - 1, v vec.assoc(d, 2)))
` :target
r: search(12, row)
```

Versions stay right in any order. This gives
`["y", 3, "x", "w", [0,1,2,"y","z",5,6,7,8,9], [0,1,…,9], [0,1,2,"x",4,…,9]]`
in both builds:

```eu,notest
` :suppress
v0: range(0, 10) vec.of
` :suppress
v1: v0 vec.assoc(3, :x)
` :suppress
v2: v1 vec.assoc(3, :y) vec.assoc(4, "z")
` :suppress
v3: v0 vec.assoc(3, :w)
` :target
r: [v2 vec.nth(3), v0 vec.nth(3), v1 vec.nth(3), v3 vec.nth(3), v2 vec.to-list, v0 vec.to-list, v1 vec.to-list]
```

## 3. Evaluation order

With plain mutation the answer depends on what is asked for first; with
`vec.assoc` it does not. Output: `a: [1, 9]`, `b: [9, 9]`, `c: [1, 9]`,
`d: [9, 1]`.

```eu,notest
` :suppress
v: vec.of[1, 2, 3]
` :suppress
before(v): v vec.nth(0)
` :suppress
u: vec.of[1, 2, 3]
` :suppress
pokes(x): { old: x vec.nth(0) new: x vec.poke(0, 9) vec.nth(0) }
` :suppress
assocs(x): { old: x vec.nth(0) new: x vec.assoc(0, 9) vec.nth(0) }
` :target
r: { a: pokes(v).[old, new] b: pokes(u).[new, old] c: assocs(vec.of[1, 2, 3]).[old, new] d: assocs(vec.of[1, 2, 3]).[new, old] }
```

## 4. The cost of sequencing

A loop in the `:state` monad with one update a step:

| steps | ticks | max stack |
|---|---|---|
| 20,000 | 2,940,170 | 140,011 |
| 40,000 | 5,880,170 | 280,011 |

That is 147 ticks and 7 stack frames for each step.

```eu,notest
{ import: "resource:state" }
` :suppress
loop(n): (n = 0) then(state.return(0), { :state _: state.lift(+ 3) r: loop(n - 1) }.r)
` :target
r: state.run(loop(20000), 0).state
` :target
r2: state.run(loop(40000), 0).state
```

## 5. `memo`

One run each.

| program | ticks | peak blocks | max stack | time |
|---|---|---|---|---|
| `memo`, 75 blinks | 3,872,225 | 1,079 | 472 | 0.59 s |
| dict passed through, 75 blinks | 4,434,068 | 3,500 | 464 | 0.63 s |
| `memo`, 25 blinks | 945,797 | 1,024 | 172 | 0.11 s |
| dict passed through, 25 blinks | 1,084,447 | 1,024 | 168 | 0.12 s |
| plain recursion, 25 blinks | 82,555,246 | 1,038 | 147 | 9.4 s |

All give 55312 at 25 blinks. `loopy` gives `infinite loop detected: binding
refers to itself`. The plain recursion is `stones(k): count-stones(k)` in place
of the `memo` line.

```eu,notest
` :suppress
blink-stone(x): {
  s: str.of(x)
  half: (s str.len) / 2
  join(cs): cs str.join-on("") num
}.(cond[
  x = 0 => [1],
  (s str.len) % 2 = 0 => s str.letters split-at(half) map(join),
  [x * 2024]
])
` :suppress
count-stones([n, x]): (n = 0) then(1, blink-stone(x) map({ y: • }.(stones([n - 1, y]))) sum)
` :suppress
stones: memo(count-stones)
` :suppress
loopy: memo({ k: • }.(loopy(k) + 1))
` :target
short: [125, 17] map({ x: • }.(stones([25, x]))) sum
` :target
long: [125, 17] map({ x: • }.(stones([75, x]))) sum
` :target
bad: loopy(3)
```

With the dict passed through:

```eu,notest
` :suppress
blink-stone(x): {
  s: str.of(x)
  half: (s str.len) / 2
  join(cs): cs str.join-on("") num
}.(cond[
  x = 0 => [1],
  (s str.len) % 2 = 0 => s str.letters split-at(half) map(join),
  [x * 2024]
])
` :suppress
stones(memo, k): (memo dict.contains?(k)) then([memo dict.get(k), memo], found(k, count-stones(memo, k)))
` :suppress
found(k, [r, memo]): [r, memo dict.assoc(k, r)]
` :suppress
count-stones(memo, [n, x]): (n = 0) then([1, memo], blink-stone(x) foldl(add(n - 1), [0, memo]))
` :suppress
add(n, [total, memo], y): plus(total, stones(memo, [n, y]))
` :suppress
plus(total, [r, memo]): [total + r, memo]
` :target
short: [125, 17] foldl(add(25), [0, dict.empty]) first
` :target
long: [125, 17] foldl(add(75), [0, dict.empty]) first
```

**The `1` and `1.0` fault.** `r` is `["1", "1"]` and `s` is `["1.0", "1.0"]`:

```eu,notest
` :suppress
f: memo(str.of)
` :suppress
g: memo(str.of)
r: [f(1), f(1.0)]
s: [g(1.0), g(1)]
```

## 6. The prototype

Applies to `c5779c72`.

````diff
diff --git a/lib/prelude.eu b/lib/prelude.eu
index 1c86cdd..7c073ef 100644
--- a/lib/prelude.eu
+++ b/lib/prelude.eu
@@ -2661,6 +2661,8 @@ vec: {
   ` { doc: "`vec.nth(n, v)` - return the element at index `n` (0-based) in vec `v`; an index past the end, negative or not an integer is an error."
       type: s"number → vec → any" }
   nth: '__VEC.NTH'
+  assoc: '__VEC.ASSOC'
+  poke: '__VEC.POKE'
 
   ` { doc: "`vec.slice(from, to, v)` - return a new vec with elements in the range `[from, to)` of `v`; indices past the end are clamped to the length, and a negative or non-integer index is an error."
       type: s"number → number → vec → vec" }
@@ -3247,3 +3249,6 @@ parse-args(defaults, args): {
         [[:args, final-state.rest]] block merge(final-state.opts)) )
 
 }.parse(defaults, args)
+
+__memo-with(g, c, k): __MEMO_GET(k, g(k), c)
+memo(g): __memo-with(g, __MEMO_CELL(g))
diff --git a/src/eval/intrinsics.rs b/src/eval/intrinsics.rs
index 19b5e9b..244f677 100644
--- a/src/eval/intrinsics.rs
+++ b/src/eval/intrinsics.rs
@@ -1402,6 +1402,10 @@ lazy_static! {
             ty: function(vec![num(), unk(), unk(), bool_()]).unwrap(),
             strict: vec![0, 1, 2],
     },
+    Intrinsic { name: "VEC.ASSOC", ty: function(vec![num(), unk(), unk(), unk()]).unwrap(), strict: vec![0, 1, 2], },
+    Intrinsic { name: "VEC.POKE", ty: function(vec![num(), unk(), unk(), unk()]).unwrap(), strict: vec![0, 1, 2], },
+    Intrinsic { name: "MEMO_CELL", ty: function(vec![unk(), unk()]).unwrap(), strict: vec![], },
+    Intrinsic { name: "MEMO_GET", ty: function(vec![unk(), unk(), unk(), unk()]).unwrap(), strict: vec![], },
     ];
 }
 
diff --git a/src/eval/memory/dict.rs b/src/eval/memory/dict.rs
index 6260cd7..5223844 100644
--- a/src/eval/memory/dict.rs
+++ b/src/eval/memory/dict.rs
@@ -299,6 +299,7 @@ impl DictNode {
     }
 
     /// This node's value, as stored.
+    pub fn value_mut_proto(p: RefPtr<DictNode>) -> &'static mut BcValue { unsafe { &mut (*p.as_ptr()).value } }
     pub fn value(&self) -> &BcValue {
         &self.value
     }
diff --git a/src/eval/memory/vec.rs b/src/eval/memory/vec.rs
index 9e849ea..89deef5 100644
--- a/src/eval/memory/vec.rs
+++ b/src/eval/memory/vec.rs
@@ -12,6 +12,7 @@ use super::{
     array::Array,
     collect::{CollectorHeapView, CollectorScope, GcScannable, ScanPtr},
     set::{scan_primitive_array, update_primitive_array, Primitive},
+    syntax::RefPtr,
 };
 use crate::eval::error::ExecutionError;
 
@@ -22,6 +23,10 @@ pub struct HeapVec {
     /// no heap pointer, so a vec without strings needs no per-element
     /// tracing or updating at GC (eu-oaz72.52).
     has_strings: bool,
+    /// PROTOTYPE: an older version: index, its value here, the newer version
+    diff: Option<(usize, Primitive, RefPtr<HeapVec>)>,
+    /// PROTOTYPE: rerooting steps spent on reading this version
+    charge: usize,
 }
 
 impl StgObject for HeapVec {}
@@ -34,14 +39,80 @@ impl GcScannable for HeapVec {
         out: &mut Vec<ScanPtr<'a>>,
     ) {
         scan_primitive_array(&self.elements, self.has_strings, scope, marker, out);
+        if let Some((_, _, next)) = &self.diff {
+            if marker.mark(*next) {
+                out.push(ScanPtr::from_non_null(scope, *next));
+            }
+        }
     }
 
     fn scan_and_update(&mut self, heap: &CollectorHeapView<'_>) {
         update_primitive_array(&mut self.elements, self.has_strings, heap);
+        if let Some((_, _, next)) = &mut self.diff {
+            if let Some(n) = heap.forwarded_to(*next) {
+                *next = n;
+            }
+        }
     }
 }
 
 impl HeapVec {
+    /// PROTOTYPE: make `v` directly readable: reroot, until rerooting it has
+    /// cost as much as a copy, then give it a copy of its own.
+    pub fn access<'guard, A: ScopedAllocator<'guard>>(mem: &'guard A, v: RefPtr<HeapVec>) -> Result<(), ExecutionError> {
+        unsafe {
+            if (*v.as_ptr()).diff.is_none() { return Ok(()); }
+            let (mut k, mut cur, mut edits) = (0, v, vec![]);
+            while let Some((i, x, next)) = (*cur.as_ptr()).diff { k += 1; edits.push((i, x)); cur = next; }
+            let len = (*cur.as_ptr()).elements.len();
+            let me = &mut *v.as_ptr();
+            me.charge += k;
+            if me.charge < len { Self::reroot(v); return Ok(()); }
+            let mut a = Array::from_slice(mem, (*cur.as_ptr()).elements.as_slice())?;
+            for (i, x) in edits.into_iter().rev() { a.as_mut_slice()[i] = x; }
+            me.elements = a; me.diff = None; me.charge = 0;
+        }
+        Ok(())
+    }
+    /// PROTOTYPE: make `v` hold the storage (Baker's rerooting).
+    pub fn reroot(v: RefPtr<HeapVec>) {
+        let mut path = vec![];
+        let mut cur = v;
+        // SAFETY (prototype): single-threaded, no collection here
+        unsafe {
+            while let Some((_, _, next)) = (*cur.as_ptr()).diff {
+                path.push(cur);
+                cur = next;
+            }
+            while let Some(older) = path.pop() {
+                let o = &mut *older.as_ptr();
+                let c = &mut *cur.as_ptr();
+                let (i, x, _) = o.diff.take().unwrap();
+                std::mem::swap(&mut o.elements, &mut c.elements);
+                let was = std::mem::replace(&mut o.elements.as_mut_slice()[i], x);
+                c.diff = Some((i, was, older));
+                cur = older;
+            }
+        }
+    }
+    /// PROTOTYPE: O(1) update; `v` becomes a difference from the result.
+    pub fn assoc<'guard, A: ScopedAllocator<'guard>>(mem: &'guard A, v: RefPtr<HeapVec>, i: usize, x: Primitive) -> Result<RefPtr<HeapVec>, ExecutionError> {
+        Self::access(mem, v)?;
+        let new = mem.alloc(HeapVec { elements: Array::default(), has_strings: false, diff: None, charge: 0 })?.as_ptr();
+        unsafe {
+            let o = &mut *v.as_ptr();
+            let n = &mut *new.as_ptr();
+            n.has_strings = o.has_strings || matches!(x, Primitive::Str(_));
+            std::mem::swap(&mut n.elements, &mut o.elements);
+            let was = std::mem::replace(&mut n.elements.as_mut_slice()[i], x);
+            o.diff = Some((i, was, new));
+        }
+        Ok(new)
+    }
+    /// PROTOTYPE: plain mutation.
+    pub fn poke(v: RefPtr<HeapVec>, i: usize, x: Primitive) {
+        unsafe { (&mut *v.as_ptr()).elements.as_mut_slice()[i] = x; }
+    }
     /// Create a vec by copying a slice of primitives into the heap.
     pub fn from_slice<'guard, A: ScopedAllocator<'guard>>(
         mem: &A,
@@ -50,6 +121,7 @@ impl HeapVec {
         Ok(HeapVec {
             elements: Array::from_slice(mem, elements)?,
             has_strings: elements.iter().any(|p| matches!(p, Primitive::Str(_))),
+            diff: None, charge: 0,
         })
     }
 
diff --git a/src/eval/stg/dict.rs b/src/eval/stg/dict.rs
index 97f5acd..a245ce1 100644
--- a/src/eval/stg/dict.rs
+++ b/src/eval/stg/dict.rs
@@ -1277,3 +1277,42 @@ impl StgIntrinsic for DictRenderView {
 }
 
 impl CallGlobal1 for DictRenderView {}
+
+/// PROTOTYPE: a fresh mutable cell: a one-node dict whose value is the memo table.
+pub struct MemoCell;
+impl StgIntrinsic for MemoCell {
+    fn name(&self) -> &str { "MEMO_CELL" }
+    fn execute(&self, machine: &mut dyn IntrinsicMachine, view: MutatorHeapView<'_>, _e: &mut dyn Emitter, _args: &[Ref]) -> Result<(), ExecutionError> {
+        let tree = Dict::new(view, machine.symbol_pool()).insert(None, DictKey::from_number(&0.into()), BcValue::Native(Native::Dict(None)))?;
+        return_dict(machine, view, tree)
+    }
+}
+impl CallGlobal1 for MemoCell {}
+/// PROTOTYPE: MEMO_GET(k, thunk of g(k), cell)
+pub struct MemoGet;
+impl StgIntrinsic for MemoGet {
+    fn name(&self) -> &str { "MEMO_GET" }
+    fn wrapper(&self, _annotation: Smid) -> LambdaForm { key_dict_wrapper(self.index(), 3) }
+    fn execute(&self, machine: &mut dyn IntrinsicMachine, view: MutatorHeapView<'_>, _e: &mut dyn Emitter, args: &[Ref]) -> Result<(), ExecutionError> {
+        let v = {
+            let m: &dyn IntrinsicMachine = machine;
+            let key = key_arg(m, view, &args[0])?;
+            let cell = dict_arg(m, view, &args[2])?.unwrap();
+            let slot = DictNode::value_mut_proto(cell);
+            let BcValue::Native(Native::Dict(tree)) = slot else { unreachable!() };
+            let d = Dict::new(view, m.symbol_pool());
+            match d.lookup(*tree, &key) {
+                Some(p) => d.node(p).value().clone(),
+                None => {
+                    let value = m.resolve_closure(view, &args[1])?;
+                    let AbiClosure::Byte(value) = m.memo_cell(view, value)?;
+                    let t = d.insert(*tree, key, value.clone())?;
+                    *slot = BcValue::Native(Native::Dict(t));
+                    d.node(d.lookup(t, &key).unwrap()).value().clone()
+                }
+            }
+        };
+        machine.set_result(AbiClosure::Byte(v))
+    }
+}
+impl CallGlobal3 for MemoGet {}
diff --git a/src/eval/stg/mod.rs b/src/eval/stg/mod.rs
index 87c0db1..0a00665 100644
--- a/src/eval/stg/mod.rs
+++ b/src/eval/stg/mod.rs
@@ -285,6 +285,10 @@ fn build_standard_runtime(
     rt.add(Box::new(vec::VecOf));
     rt.add(Box::new(vec::VecLen));
     rt.add(Box::new(vec::VecNth));
+    rt.add(Box::new(vec::VecAssoc));
+    rt.add(Box::new(vec::VecPoke));
+    rt.add(Box::new(dict::MemoCell));
+    rt.add(Box::new(dict::MemoGet));
     rt.add(Box::new(vec::VecSlice));
     rt.add(Box::new(vec::VecSample));
     rt.add(Box::new(vec::VecShuffle));
diff --git a/src/eval/stg/support.rs b/src/eval/stg/support.rs
index b94c502..55985b1 100644
--- a/src/eval/stg/support.rs
+++ b/src/eval/stg/support.rs
@@ -724,6 +724,7 @@ pub fn vec_arg<'guard>(
 ) -> Result<ScopedPtr<'guard, HeapVec>, ExecutionError> {
     let native = machine.resolve_native(view, arg)?;
     if let Native::Vec(ptr) = native {
+        HeapVec::access(&view, ptr)?;
         Ok(view.scoped(ptr))
     } else {
         Err(ExecutionError::TypeMismatch(
diff --git a/src/eval/stg/vec.rs b/src/eval/stg/vec.rs
index de4fced..4bd93a0 100644
--- a/src/eval/stg/vec.rs
+++ b/src/eval/stg/vec.rs
@@ -405,3 +405,25 @@ impl StgIntrinsic for VecToList {
 }
 
 impl CallGlobal1 for VecToList {}
+
+macro_rules! upd { ($T:ident, $n:literal, $poke:literal) => {
+pub struct $T;
+impl StgIntrinsic for $T {
+    fn name(&self) -> &str { $n }
+    fn execute(&self, machine: &mut dyn IntrinsicMachine, view: MutatorHeapView<'_>, _e: &mut dyn Emitter, args: &[Ref]) -> Result<(), ExecutionError> {
+        let smid = Smid::default();
+        let ni = resolve_native_unboxing(machine, view, &args[0])?;
+        let i = vec_index("vec.assoc", "index", &ni, smid)?;
+        let x = machine.resolve_closure(view, &args[1])?;
+        let x = closure_to_element(machine, view, &x, &IntrinsicType::Vec)?;
+        let len = vec_arg(machine, view, &args[2])?.len();
+        if i >= len { return Err(ExecutionError::Panic(smid, "vec.assoc index out of range".to_string())); }
+        let Native::Vec(p) = machine.resolve_native(view, &args[2])? else { unreachable!() };
+        let r = if $poke { HeapVec::poke(p, i, x); p } else { HeapVec::assoc(&view, p, i, x)? };
+        machine.return_native(view, Native::Vec(r))
+    }
+}
+impl CallGlobal3 for $T {}
+}}
+upd!(VecAssoc, "VEC.ASSOC", false);
+upd!(VecPoke, "VEC.POKE", true);
````

# Fast vec updates and `memo`: prototype and measurements (eu-kc98.1)

Date: 2026-12-29. For the design in
[plans/2026-12-29-mutable-storage-design.md](../plans/2026-12-29-mutable-storage-design.md).
The prototype is throwaway and in no branch; its patch is at the end.

**Set-up.** Base `c5779c72`, `cargo build --release`, source prelude (no blob),
one binary for every row. Linux cloud VM, 4 cores, Xeon 2.80 GHz, 15 GB. During the
eight rounds an instruction count of another program ran on two other cores for
about six minutes. Each run is `eu -S FILE -t r`, and times
are its `bytecode-eval`. Peak blocks depend on the output format: with
`-x json`, `m_baker_100000_100000` peaks at about half the figure here.
Confidence: **measured-single**, one machine and one session. Ticks and peak
blocks are deterministic.

**The prototype** adds `vec.assoc` (rerooting, with both copy rules),
`vec.poke` (plain mutation), and `memo`. In program names, `baker` is
`vec.assoc` and `poke` is `vec.poke`. Known gaps: the value kept by an old
version is not traced when it is a string, and `memo` does not keep `1` and
`1.0` apart. Of the readers that do not use `vec_arg`, only output was made to
work on old versions; two debugging printers still show such a vec's length as
0. No measured program holds a string in a vec.

## 1. Cups: eight interleaved rounds

`m_<storage>_<cups>_<moves>`. The order was rotated by three places each round.
Seconds, by round:

| program | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 |
|---|---|---|---|---|---|---|---|---|
| `m_dict_1000_100000` | 4.61 | 3.79 | 4.24 | 3.77 | 3.62 | 5.34 | 5.40 | 6.16 |
| `m_baker_1000_100000` | 4.46 | 2.91 | 2.93 | 2.94 | 3.01 | 3.32 | 4.54 | 3.06 |
| `m_poke_1000_100000` | 3.89 | 2.92 | 2.88 | 2.90 | 3.89 | 2.92 | 2.96 | 2.97 |
| `m_dict_1000_1` | 0.02 | 0.02 | 0.01 | 0.01 | 0.02 | 0.02 | 0.02 | 0.01 |
| `m_baker_1000_1` | 0.01 | 0.01 | 0.01 | 0.01 | 0.01 | 0.01 | 0.01 | 0.01 |
| `m_dict_100000_100000` | 13.69 | 10.27 | 8.61 | 9.41 | 14.36 | 9.67 | 10.43 | 10.68 |
| `m_baker_100000_100000` | 8.82 | 6.15 | 6.26 | 5.67 | 6.06 | 6.71 | 5.47 | 7.95 |
| `m_poke_100000_100000` | 9.47 | 7.34 | 5.43 | 5.42 | 6.03 | 7.77 | 5.97 | 5.70 |
| `m_dict_100000_1` | 3.53 | 2.43 | 2.37 | 2.71 | 2.32 | 2.23 | 2.90 | 2.29 |
| `m_baker_100000_1` | 2.32 | 1.58 | 1.58 | 1.50 | 1.62 | 1.57 | 1.73 | 2.02 |
| `m_countdown` | 1.99 | 1.74 | 1.59 | 1.86 | 2.60 | 1.59 | 1.67 | 2.00 |
| `s_named` | 7.85 | 5.73 | 5.50 | 5.38 | 5.79 | 6.14 | 6.97 | 5.47 |
| `s_inline` | 7.60 | 5.58 | 5.41 | 5.93 | 5.54 | 5.44 | 6.83 | 5.43 |
| `s_dict` | 8.31 | 6.52 | 6.16 | 6.22 | 6.48 | 7.43 | 8.71 | 6.73 |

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
| `s_named` | 91,084,164 | 1,046 |
| `s_inline` | 91,084,165 | 1,029 |
| `s_dict` | 87,143,182 | 1,166 |

Medians, less the median of the one-move run at the same size:

| 100,000 moves | 1,000 cups | 100,000 cups |
|---|---|---|
| `dict` | 4.41 s | 7.95 s |
| `vec.assoc` | 3.02 s | 4.61 s |
| `vec.poke` | 2.93 s | 4.40 s |

`vec.poke` uses the one-move run of `vec.assoc`, as making the vec is the same.
Rounds vary by a third or more, so a small difference between those two rows
means nothing.

With 1,000,000 cups, two runs each: making the vec took 22.6 and 23.8 s, and
with 100,000 moves 31.2 and 26.8 s. Making the dict took 40.5 and 41.4 s, and
with 100,000 moves it did not finish in 100 s. (These six runs are from a build
without the second copy rule.)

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

One run each. "Rerooting only" is a build with neither copy rule.

| program | rerooting only | with both rules |
|---|---|---|
| `auto`, 4,000 cells | 0.79 s | 0.08 s |
| `auto`, 16,000 cells | 24.95 s | 0.34 s |
| `auto`, 16,000 cells, on a dict | 0.56 s | 0.60 s |
| `back`, 4,000 cells | 0.08 s | 0.09 s |
| `back`, 16,000 cells | 0.20 s | 0.25 s |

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

**Many versions, in any order.** Each of 300 steps updates one version chosen
by a pseudo-random sequence, reads another, and keeps all of them. The 301 vecs
then equal 301 dicts updated in the same way, also under `EU_GC_VERIFY=2`,
`EU_GC_STRESS=1` and `EU_GC_POISON=1`:

```eu,notest
` :suppress
rs(s): (s * 1103 + 12345) % 65536
` "versions list grows; each step updates a pseudo-random version"
step(k, s, vs, ds): (k = 0) then({ a: vs map(vec.to-list) b: ds map(vals) },
  { j: s % (vs count) i: rs(s) % 5 nv: vs nth(j) vec.assoc(i, k) nd: ds nth(j) dict.assoc(i, k) rd: vs nth(rs(s) % (vs count)) vec.nth(i) }.(seq(rd, seq(nv, seq(nd, step(k - 1, rs(rs(s)), vs ++ [nv], ds ++ [nd]))))))
` :suppress
vals(d): range(0, 5) map({ i: • }.(d dict.get(i)))
` :suppress
chk(x): [x.a = x.b, x.a count]
` :target
r: step(300, 7, [range(0, 5) vec.of], [range(0, 5) map({ k: • }.([k, k])) dict.of]) chk
```

**Output.** This prints `[[9,2,3],[1,2,3]]` and `[[1,2,3],[9,2,3]]`. Before
output was made to work on old versions, the first ended in `[]`:

```eu,notest
` :suppress
f(v): { n: v vec.assoc(0, 9) }.[n, v]
` :suppress
g(v): { n: v vec.assoc(0, 9) }.[v, n]
` :target
r: { x: f(vec.of[1, 2, 3]) y: g(vec.of[1, 2, 3]) }
```

### Holding the starting vec

A name at the top level keeps the starting vec alive for the whole run. The
`s_*` programs are in the rounds of §1; the others were run once, or twice
where two times are given.

| program | time | ticks | peak blocks |
|---|---|---|---|
| `s_named`, without the second copy rule | 15.24, 19.08 s | 91,084,164 | 15,775 |
| `s_named` | 5.76 s (median) | 91,084,164 | 1,046 |
| `s_inline` | 5.56 s (median) | 91,084,165 | 1,029 |
| `s_dict` | 6.63 s (median) | 87,143,182 | 1,166 |
| `s_named`, 3 million updates | 16.94 s | 273,084,164 | 1,046; 1,045 in the final build |
| `s_named`, 10 million updates | 65.13 s | 910,084,164 | 1,046 |
| `s_dict`, 10 million updates | 97.50 s | 870,143,182 | 1,167 |

`s_named`. `s_inline` writes `range(0, n) vec.of` in place of `start` in the
last line. `s_dict` starts from `range(0, n) map({ k: • }.([k, k])) dict.of`:

```eu,notest
` :suppress
n: 1000
` :suppress
start: range(0, n) vec.of
` :suppress
go(i, v): (i = 0) then(v, seq(v, go(i - 1, v vec.assoc(i % n, i))))
` :target
r: go(1000000, start) vec.nth(5)
```

### Where the count of updates is kept

The second copy rule needs a count of updates. "Per version" keeps one in each
version and copies when it reaches the length; "per storage" is the rule in the
design. One run each, up to three at a time; memory is the most the process
held (max RSS). Peak blocks leave out a copy larger than a block, so they do not
show the difference for `held` and `drop`.

| program | count | time | ticks | peak blocks | max RSS |
|---|---|---|---|---|---|
| `held_16000` | per version | 0.80 s | 3,310,206 | 1,658 | 833 MB |
| `held_dict` |  | 0.65 s | 4,172,230 | 5,108 | 194 MB |
| `drop_16000` | per version | 3.23 s | 7,960,159 | 1,659 | 116 MB |
| `drop_dict` |  | 0.99 s | 8,720,182 | 5,108 | 194 MB |
| `try_1` | per version | 11.73 s | 150,084,165 | 1,039 | 65 MB |
| `tryl_8` | per storage | 12.99 s | 150,000,837 | 1,028 | 65 MB |
| `tryl_24` | per storage | 11.29 s | 150,002,181 | 1,028 | 66 MB |
| `tryl_80` | per storage | 11.13 s | 150,006,885 | 1,028 | 65 MB |
| `tryl_104` | per storage | 11.00 s | 150,008,901 | 1,029 | 65 MB |
| `tryl_1017` | per storage | 13.97 s | 150,085,593 | 1,040 | 66 MB |
| `try_1` | per storage | 12.32 s | 150,084,165 | 1,040 | 66 MB |
| `try2l_24` | per storage | 4.33 s | 61,802,182 | 1,028 | 65 MB |
| `try2l_316` | per storage | 4.49 s | 61,826,710 | 1,032 | 66 MB |
| `tryl_80dict` |  | 15.20 s | 142,011,623 | 1,028 | 65 MB |
| `held_15000` | per storage | 0.28 s | 3,219,206 | 1,658 | 87 MB |
| `held_16000` | per storage | 0.27 s | 3,310,206 | 1,658 | 87 MB |
| `held_24000` | per storage | 0.32 s | 4,038,206 | 1,658 | 87 MB |
| `held_32000` | per storage | 0.60 s | 4,766,206 | 1,658 | 87 MB |
| `drop_15000` | per storage | 1.02 s | 7,869,159 | 1,658 | 85 MB |
| `drop_16000` | per storage | 0.85 s | 7,960,159 | 1,658 | 87 MB |
| `drop_24000` | per storage | 0.85 s | 8,688,159 | 1,658 | 87 MB |
| `drop_32000` | per storage | 0.66 s | 9,416,159 | 1,658 | 87 MB |
| `try_2` | per storage | 5.20 s | 61,884,166 | 1,040 | 66 MB |
| `try_3` | per storage | 7.43 s | 78,684,167 | 1,038 | 66 MB |
| `try_4` | per storage | 6.94 s | 95,484,168 | 1,033 | 66 MB |

**Two later corrections.** An intermediate build worked out each limit from the last one. At 80 cells it
got stuck on one value, and `tryl_80` peaked at 18,080 blocks. The rounds in §1,
the 3 and 10 million updates above and the `auto` and `back` figures are from
that build. Its copies are as rare, and it and the final one agree on `s_named`
(1,046 and 1,045 blocks) and on every tick count compared.

In the build that made the table above, a copy made by the *first* rule started
the count of updates at zero ("resets"). In the patch below it keeps the count
of the storage it was copied from ("keeps"). The difference shows when a step
drops at least as many updates as there are cells. One run each, up to three at
a time:

| program | first rule's copy | time | ticks | peak blocks | max RSS |
|---|---|---|---|---|---|
| `tries_8`, 400,000 steps | resets | 59.2 s | 460,000,844 | 7,406 | 265 MB |
| `tries_8`, 400,000 steps | keeps | 21.3 s | 460,000,844 | 1,029 | 65 MB |
| `tries_8`, 1,200,000 steps | keeps | 68.8 s | 1,380,000,844 | 1,029 | 65 MB |
| `tries_8` on a dict, 400,000 steps | | 27.6 s | 448,801,334 | 1,027 | 65 MB |
| `after_8`, 400,000 steps | resets | 56.8 s | 460,000,844 | 7,608 | 271 MB |
| `after_8`, 400,000 steps | keeps | 25.4 s | 460,000,844 | 1,029 | 65 MB |
| `chain_9`, 400,000 steps | resets | 63.5 s | 484,000,922 | 7,422 | 265 MB |
| `chain_9`, 400,000 steps | keeps | 20.2 s | 484,000,922 | 1,029 | 65 MB |
| `chain_9`, 900,000 steps | keeps | 54.0 s | 1,089,000,922 | 1,029 | 65 MB |
| `tries_30`, 150,000 steps | resets | 37.3 s | 594,902,714 | 2,426 | 111 MB |
| `tries_30`, 150,000 steps | keeps | 28.9 s | 594,902,714 | 1,028 | 65 MB |

With "keeps", the older programs were run again. `s_named`, `held_16000`,
`drop_16000` and `tryl_N` at 8, 24, 80, 104, 1,000 and 1,017 cells have the ticks
and peak blocks of the final build, and 65 to 86 MB. `auto` takes 0.23 s and
`back` 0.17 s at 16,000 cells. The programs of §2 that check old versions give
the same answers, the random one also under the collector's checks.

`tries_8`. `tries_30` has 30 for both 8s. `after_8` makes the kept update first,
with `seq(w, seq(t, …))` in place of `seq(t, seq(w, …))`:

```eu,notest
` :suppress
n: 8
` :suppress
start: range(0, n) vec.of
` :suppress
tries(j, v, acc): (j = 0) then(acc, seq(acc, tries(j - 1, v, acc + (v vec.assoc(j % n, j) vec.nth(5)))))
` :suppress
go(i, v): (i = 0) then(v, { t: tries(8, v, 0) w: v vec.assoc(i % n, i) }.(seq(v, seq(t, seq(w, go(i - 1, w))))))
` :target
r: go(400000, start) vec.nth(5)
```

`chain_9` drops a chain of 12 updates at each step:

```eu,notest
` :suppress
n: 9
` :suppress
start: range(0, n) vec.of
` :suppress
line(j, v): (j = 0) then(v vec.nth(5), seq(v, line(j - 1, v vec.assoc(j % n, j))))
` :suppress
go(i, v): (i = 0) then(v, { t: line(12, v) w: v vec.assoc(i % n, i) }.(seq(v, seq(t, seq(w, go(i - 1, w))))))
` :target
r: go(400000, start) vec.nth(5)
```

The simulation follows both rules through loops in which each step makes some
updates it drops and one it keeps. The dropped ones are each made from the
version kept last, before the kept one (*before*) or after it (*after*), or in a
chain (*chain*). It gives the longest chain of small objects that a named start
could hold. Lengths 8 to 48, 64, 80 and 104 have up to twice the length dropped
at each step, and the others to 2,000 up to eight:

| first rule's copy | shape | longest chain, up to twice the length dropped | longest chain, up to eight dropped | most elements copied for each update | cases over 40 lengths |
|---|---|---|---|---|---|
| resets | before | 278 lengths, and growing | 19.5 | 1.88 | 149 |
| resets | chain | 278, and growing | 19.5 | 1.68 | 148 |
| resets | after | 357, and growing | 20.2 | 1.88 | 177 |
| **keeps** | before | 14.8 | 19.5 | 1.65 | 0 |
| **keeps** | chain | 14.8 | 19.5 | 1.01 | 0 |
| **keeps** | after | 13.8 | 20.2 | 1.68 | 0 |

It takes `keeps` or `resets` as its argument:

```rust
// The longest chain of kept updates that a named start could hold, in lengths,
// and the most elements copied per update, with both copy rules.
fn mix(mut z: u64) -> u64 { z = z.wrapping_add(0x9E3779B97F4A7C15); z = (z ^ (z >> 30)).wrapping_mul(0xBF58476D1CE4E5B9); z = (z ^ (z >> 27)).wrapping_mul(0x94D049BB133111EB); z ^ (z >> 31) }
struct Storage { len: u64, made: u64, copies: u64, limit: u64, copied: u64, updates: u64, keep: bool }
impl Storage {
    fn restart(&mut self, copies: u64) { self.made = 0; self.copies = copies; self.limit = self.len + mix(copies) % self.len }
    // an update; true if the second rule gives the new version its own copy
    fn update(&mut self) -> bool { self.updates += 1; self.made += 1; let c = self.made >= self.limit; if c { self.copied += self.len; self.restart(self.copies + 1) } c }
    // a read at `steps` from the storage; true if the first rule makes a copy
    fn read(&mut self, charge: &mut u64, steps: u64) -> bool { *charge += steps; let c = steps > 0 && *charge >= self.len; if c { *charge = 0; self.copied += self.len; if !self.keep { self.restart(0) } } c }
}
#[derive(Clone, Copy, PartialEq, Debug)]
enum Shape { Before, Chain, After }
// `k` updates dropped at each step and one kept: each made from the version
// kept last, before the kept one; or in a chain; or after the kept one
fn run(len: u64, k: u64, shape: Shape, keep: bool) -> (f64, f64) {
    let mut s = Storage { len, made: 0, copies: 0, limit: 0, copied: 0, updates: 0, keep }; s.restart(0);
    let (mut chain, mut longest) = (0u64, 0u64);
    let mut charge = 0; // of the version kept last
    let steps = if k <= 8 { k + 1 } else { 1 };
    while s.updates < (len * 150 * steps).max(20_000) {
        if shape == Shape::After {
            let cut = s.update(); let mut kept = 0; let mut away = if cut { 0 } else { 1 };
            if cut { // the kept version is apart: updates of the old one use another storage
                longest = longest.max(chain); chain = 0; charge = 0; continue }
            for _ in 0..k { s.read(&mut charge, away); away = if s.update() { 0 } else { 1 } }
            // from the kept version to the old one, and on to the last dropped
            let apart = k > 0 && s.read(&mut kept, 1 + away);
            chain = if apart { 0 } else { chain + 1 }; charge = kept;
        } else {
            let mut away = 0;
            if shape == Shape::Before { for _ in 0..k { s.read(&mut charge, away); away = if s.update() { 0 } else { 1 } } }
            else { let mut apart = false; for _ in 0..k { if s.update() { apart = true } if !apart { away += 1 } } }
            s.read(&mut charge, away);
            chain = if s.update() { 0 } else { chain + 1 }; charge = 0;
        }
        longest = longest.max(chain);
    }
    (longest as f64 / len as f64, s.copied as f64 / s.updates as f64)
}
fn main() {
    for keep in std::env::args().skip(1).map(|a| a == "keeps") { for shape in [Shape::Before, Shape::Chain, Shape::After] {
        let (mut small, mut large) = ((0., 0, 0), (0., 0, 0)); let (mut copied, mut stuck) = (0f64, 0);
        for len in 8..=2000u64 { let most = if len <= 48 || [64, 80, 104].contains(&len) { 2 * len } else { 8 }; for k in 0..=most {
            let (c, e) = run(len, k, shape, keep); copied = copied.max(e); if c > 40. { stuck += 1 }
            let w = if most > 8 { &mut small } else { &mut large }; if c > w.0 { *w = (c, len, k) } } }
        println!("first rule {} the count, {shape:?}: longest chain {:.1} lengths (len {}, {} dropped) with up to 2 len dropped, {:.1} (len {}, {}) with up to 8; copied {copied:.2}; over 40: {stuck}", if keep { "keeps" } else { "resets" }, small.0, small.1, small.2, large.0, large.1, large.2);
    } }
}
```

`held_16000`. The number in the name is the first argument of `grow`:

```eu,notest
` :suppress
n: 16000
` :suppress
grow(i, v): (i = 0) then(v, seq(v, grow(i - 1, v vec.assoc(i % n, i))))
` :suppress
succ(i, v, acc): (i = 0) then(acc, { w: v vec.assoc(i, 1) }.(seq(w, succ(i - 1, v, cons(w, acc)))))
` :target
r: succ(3000, grow(16000, range(0, n) vec.of), []) map(vec.nth(5)) foldl(+, 0)
```

`drop_16000`:

```eu,notest
` :suppress
n: 16000
` :suppress
grow(i, v): (i = 0) then(v, seq(v, grow(i - 1, v vec.assoc(i % n, i))))
` :suppress
fan(i, v, acc): (i = 0) then(acc, seq(acc, fan(i - 1, v, acc + (v vec.assoc(i % n, 1) vec.nth(5)))))
` :target
r: fan(40000, grow(16000, range(0, n) vec.of), 0)
```

The two dict programs use `dict.of` on `[k, k]` pairs, `dict.assoc` and
`dict.get`, after 16,000 updates.

`try_2`. The number in the name is how many updates each step drops. `try_1`
makes 1,000,000 steps and the others 300,000. `tryl_N` is `try_1`, and `try2l_N`
is `try_2`, with `n: N`:

```eu,notest
` :suppress
n: 1000
` :suppress
start: range(0, n) vec.of
` :suppress
go(i, v): (i = 0) then(v, { t0: v vec.assoc(i % n, 0) t1: v vec.assoc(i % n, 1) w: v vec.assoc(i % n, i) }.(seq(v, seq(t0, seq(t1, seq(w, go(i - 1, w)))))))
` :target
r: go(300000, start) vec.nth(5)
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
index 9e849ea..fc98310 100644
--- a/src/eval/memory/vec.rs
+++ b/src/eval/memory/vec.rs
@@ -12,6 +12,7 @@ use super::{
     array::Array,
     collect::{CollectorHeapView, CollectorScope, GcScannable, ScanPtr},
     set::{scan_primitive_array, update_primitive_array, Primitive},
+    syntax::RefPtr,
 };
 use crate::eval::error::ExecutionError;
 
@@ -22,6 +23,13 @@ pub struct HeapVec {
     /// no heap pointer, so a vec without strings needs no per-element
     /// tracing or updating at GC (eu-oaz72.52).
     has_strings: bool,
+    /// PROTOTYPE: an older version: index, its value here, the newer version
+    diff: Option<(usize, Primitive, RefPtr<HeapVec>)>,
+    /// PROTOTYPE: rerooting steps spent on reading this version
+    charge: usize,
+    /// PROTOTYPE: belongs to the storage and moves with it: updates made to
+    /// it since the last copy, and how many copies its line has given
+    credit: (usize, usize),
 }
 
 impl StgObject for HeapVec {}
@@ -34,14 +42,101 @@ impl GcScannable for HeapVec {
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
+            me.elements = a; me.diff = None; me.charge = 0; me.credit = (*cur.as_ptr()).credit;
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
+                std::mem::swap(&mut o.credit, &mut c.credit);
+                let was = std::mem::replace(&mut o.elements.as_mut_slice()[i], x);
+                c.diff = Some((i, was, older));
+                cur = older;
+            }
+        }
+    }
+    /// PROTOTYPE: O(1) update; `v` becomes a difference from the result.
+    pub fn assoc<'guard, A: ScopedAllocator<'guard>>(mem: &'guard A, v: RefPtr<HeapVec>, i: usize, x: Primitive) -> Result<RefPtr<HeapVec>, ExecutionError> {
+        Self::access(mem, v)?;
+        let new = mem.alloc(HeapVec { elements: Array::default(), has_strings: false, diff: None, charge: 0, credit: (0, 0) })?.as_ptr();
+        unsafe {
+            let o = &mut *v.as_ptr();
+            let n = &mut *new.as_ptr();
+            n.has_strings = o.has_strings || matches!(x, Primitive::Str(_));
+            let (made, copies) = &mut o.credit;
+            let len = o.elements.len();
+            // from `len` to `2 * len`, scattered by the splitmix64 mix of the
+            // number of copies, so that no regular pattern of updates can
+            // always give the copy to a version it drops
+            let mut z = (*copies as u64).wrapping_add(0x9E37_79B9_7F4A_7C15);
+            z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
+            z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
+            z ^= z >> 31;
+            *made += 1;
+            if *made >= len + (z % len as u64) as usize {
+                // pay for a copy, and leave `v` its storage
+                *made = 0;
+                *copies += 1;
+                n.credit = (0, *copies);
+                n.elements = Array::from_slice(mem, o.elements.as_slice())?;
+                n.elements.as_mut_slice()[i] = x;
+                return Ok(new);
+            }
+            n.credit = o.credit;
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
@@ -50,6 +145,7 @@ impl HeapVec {
         Ok(HeapVec {
             elements: Array::from_slice(mem, elements)?,
             has_strings: elements.iter().any(|p| matches!(p, Primitive::Str(_))),
+            diff: None, charge: 0, credit: (0, 0),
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
diff --git a/src/eval/stg/emit.rs b/src/eval/stg/emit.rs
index 3953b92..80dd32d 100644
--- a/src/eval/stg/emit.rs
+++ b/src/eval/stg/emit.rs
@@ -235,6 +235,7 @@ fn emit_vec(
     vec_ref: RefPtr<HeapVec>,
     metadata: &RenderMetadata,
 ) -> Result<(), ExecutionError> {
+    HeapVec::access(&view, vec_ref)?;
     let vec: crate::eval::memory::alloc::ScopedPtr<'_, HeapVec> = view.scoped(vec_ref);
     emit_event(
         machine,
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

# Whole numbers of any size: prototype and measurements (eu-kc98.2)

Date: 2026-12-29. For the design in
[plans/2026-12-29-big-integers-design.md](../plans/2026-12-29-big-integers-design.md).
The prototype is throwaway and in no branch; its patch is at the end.

**Set-up.** Base `b52f1ad`, `cargo build --release`, source prelude (no blob).
Linux cloud VM, 4 cores, Xeon 2.80 GHz, 15 GB. Confidence: **measured-single**,
one machine and one session.

| Build | What it is |
|---|---|
| `base` | `b52f1ad` |
| `big-1` | The first prototype: a test for big operands in `ADD`, `SUB`, `MUL`, `DIV`, `MOD` and the comparisons |
| `big-2` | The same with floats handled before that test, and big comparisons in a cold function |
| `base+i`, `big-2+i` | Each with `#[inline(always)]` on `Array::push`. The patch below is `big-2+i` |

**What the prototype covers:** the value on the heap, `+ - * / %`, comparison and
`=`, `str.of`, and output as text, YAML and EDN. **Gaps:** no literals or
importers; not in sets, vecs or dict keys; no size limit; a big number and a
float are compared by the sign of the big one only; JSON, TOML and `-x eu` write a
string; `^` and `bit` are unchanged.

## 1. Instructions, ordinary arithmetic

`valgrind --tool=cachegrind --cache-sim=no`, whole process (`eu FILE -t r`), one
number for each run. `i_loop0` is start-up: the least a run takes.

| program | build | instructions |
|---|---|---|
| `i_loop0` | `base` | 1,153,131,004, 1,153,386,793, 1,153,113,553 |
| `i_loop0` | `big-1` | 1,151,253,940, 1,152,342,577, 1,152,071,663 |
| `j_cmp` | `base` | 3,335,124,027, 3,334,317,651, 3,334,324,194 |
| `j_cmp` | `big-1` | 3,359,637,884, 3,359,882,126, 3,358,903,746 |
| `j_cmp` | `big-2` | 3,344,628,865, 3,344,339,247 |
| `j_div` | `base` | 5,593,212,187, 5,592,833,038, 5,593,034,284 |
| `j_div` | `big-1` | 5,603,910,801, 5,604,872,515, 5,604,043,466 |
| `j_div` | `big-2` | 5,603,197,341, 5,602,562,504 |
| `j_float` | `base` | 3,334,094,079, 3,334,349,171, 3,333,729,974 |
| `j_float` | `big-1` | 3,389,086,526, 3,389,795,774, 3,389,910,769 |
| `j_float` | `big-2` | 3,310,997,795, 3,310,528,540 |
| `j_mul` | `base` | 3,885,009,606, 3,885,221,075, 3,885,202,286 |
| `j_mul` | `big-1` | 3,831,353,696, 3,830,844,743, 3,830,479,453 |
| `j_mul` | `big-2` | 3,829,931,106, 3,830,190,339 |

Less start-up, `big-2` against `base`: `j_mul` −2.0%, `j_div` +0.2%, `j_float`
−1.1%, `j_cmp` +0.5%.

Ticks are the same in `base` and `big-2`: `j_mul` 6,600,072, `j_div` 7,600,074,
`j_float` 5,400,070, `j_cmp` 5,500,063.

`j_mul`:

```eu,notest
` :suppress
go(n, a): (n = 0) then(a, seq(a, go(n - 1, (a * 3 + n) - (a * 2))))
` :target
r: go(100000, 7)
```

`j_div`:

```eu,notest
` :suppress
go(n, a): (n = 0) then(a, seq(a, go(n - 1, (a * 3 + n) / 2 % 1000003)))
` :target
r: go(100000, 7)
```

`j_float`:

```eu,notest
` :suppress
go(n, a): (n = 0) then(a, seq(a, go(n - 1, a * 0.5 + 1.25)))
` :target
r: go(100000, 7.5)
```

`j_cmp`:

```eu,notest
` :suppress
go(n, a): (n <= 0) then(a, seq(a, go(n - 1, (n > 50000) then(a + 1, a - 1))))
` :target
r: go(100000, 7)
```

`i_loop0`:

```eu,notest
` :suppress
go(n, a): (n = 0) then(a, go(n - 1, (a * 3 + n) % 1000003))
` :target
r: go(1, 7)
```

## 2. Instructions, standard benches

`tests/harness/bench/`, run with `--allow-io`. Whole process:

| bench | `base` | `big-2` | whole process |
|---|---|---|---|
| `018_string_scale` | 2,420,867,287 | 2,439,568,316 | +0.8% |
| `019_list_scale` | 1,499,880,527 | 1,503,617,242 | +0.2% |
| `020_lookup_curve` | 4,070,855,725 | 4,169,891,214 | +2.4% |
| `022_hof_fold` | 25,614,953,911 | 25,736,415,997 | +0.5% |
| `023_dict_dijkstra` | 25,112,396,179 | 25,407,819,460 | +1.2% |

`callgrind` on `020_lookup_curve` puts 133,900,935 instructions of `big-2` in
`Array::push` as a function of its own, and none in `base`, where it is inlined.
The functions that call it are smaller by less than that. The net difference is
99,189,545. With `Array::push` always inlined, in both builds; the last column has
start-up (`i_loop0`) removed:

| program | `base+i` | `big-2+i` | difference |
|---|---|---|---|
| `018_string_scale` | 2,420,701,004 | 2,399,744,308 | -1.6% |
| `019_list_scale` | 1,499,425,776 | 1,485,424,695 | -3.7% |
| `020_lookup_curve` | 4,087,885,544 | 4,031,520,469 | -1.9% |
| `022_hof_fold` | 25,604,163,833 | 24,911,722,220 | -2.8% |
| `023_dict_dijkstra` | 25,126,322,188 | 24,571,746,913 | -2.3% |
| `i_loop0` | 1,123,481,424 | 1,123,453,851 |  |
| `j_cmp` | 3,299,446,151 | 3,194,964,252 | -4.8% |
| `j_div` | 5,558,239,807 | 5,410,182,561 | -3.3% |
| `j_float` | 3,300,174,514 | 3,169,610,790 | -6.0% |
| `j_mul` | 3,851,315,942 | 3,648,427,689 | -7.4% |

The other four benches, and start-up again, in a later run:

| program | `base` | `big-2` | `base+i` | `big-2+i` |
|---|---|---|---|---|
| `015_block_merge` | 2,077,623,947 | 2,094,028,503 | 2,078,131,840 | 2,059,757,204 |
| `016_import_export_yaml` | 11,862,324,660 | 11,914,379,204 | 11,870,296,165 | 11,780,840,349 |
| `017_import_export_toml` | 8,061,376,153 | 8,127,588,432 | 8,073,773,947 | 7,992,018,507 |
| `021_io_loop` | 1,183,312,027 | 1,182,535,309 | 1,183,108,476 | 1,182,463,100 |
| `i_loop0` | 1,124,097,147 | 1,123,398,182 | 1,123,945,557 | 1,122,606,144 |

Every bench with start-up removed, using the start-up of the last table:

| bench | `big-2` against `base` | `big-2+i` against `base+i` |
|---|---|---|
| `015_block_merge` | +1.8% | −1.8% |
| `016_import_export_yaml` | +0.5% | −0.8% |
| `017_import_export_toml` | +1.0% | −1.2% |
| `018_string_scale` | +1.5% | −1.5% |
| `019_list_scale` | +1.2% | −3.4% |
| `020_lookup_curve` | +3.4% | −1.9% |
| `021_io_loop` | −0.1% | +1.2% |
| `022_hof_fold` | +0.5% | −2.8% |
| `023_dict_dijkstra` | +1.2% | −2.3% |

`021` is 95% start-up. Its own 60 million instructions are too few to compare:
start-up alone varies by about 1 million between runs.

Ticks are the same in `base` and `big-2` for `015` to `023`.

## 3. Time

Ten interleaved rounds, with the order of builds and programs rotated and nothing
else running. `bytecode-eval` in seconds. The programs are those of §1 with
400,000 steps (`w_cmp` compares with 200,000):

| program | build | median | runs |
|---|---|---|---|
| `w_cmp` | `base` | 1.451 | 1.417 1.855 1.573 1.363 2.235 1.453 1.311 1.653 1.325 1.450 |
| `w_cmp` | `big-2` | 1.373 | 1.291 1.694 1.446 1.442 1.287 1.875 1.211 1.380 1.313 1.366 |
| `w_div` | `base` | 4.314 | 3.986 4.397 4.341 3.763 3.958 5.832 4.532 4.073 4.288 4.534 |
| `w_div` | `big-2` | 4.251 | 3.688 4.162 4.166 3.809 5.263 4.337 4.586 4.978 4.098 4.546 |
| `w_float` | `base` | 1.432 | 1.268 1.626 1.560 1.360 1.247 1.504 1.329 2.100 1.887 1.156 |
| `w_float` | `big-2` | 1.403 | 1.198 2.147 1.658 1.540 1.156 1.508 1.299 1.204 2.490 1.141 |
| `w_mul` | `base` | 1.934 | 1.878 2.260 2.010 2.602 1.449 1.990 1.555 1.808 1.579 2.150 |
| `w_mul` | `big-2` | 1.608 | 1.597 1.599 2.356 1.618 1.689 1.575 1.572 1.647 1.423 2.583 |

## 4. Correct answers

- **Random operands.** 1,500 programs' worth of `+ - * / % = < >`, with operands
  of up to 400 bits and many within 2 of 0, ±2⁶³, ±2⁶⁴ and 2¹²⁷. All agree with
  Python's integers, also under `EU_GC_VERIFY=2`, `EU_GC_STRESS=1` and
  `EU_GC_POISON=1`. The generator is below.
- **Cross product.** `50861407418751068551629508161`,
  `-6906033639063400931987397711`, `-34361424659383325393251392417`, as Python
  gives. `base` stops with `numeric overflow`.
- **Fibonacci.** The 100,000th, which has 20,899 digits, modulo 1,000,000,007 is
  911435502, as Python gives: 0.68 s, peak 1,030 blocks.
- **Factorial.** 2,000! has 5,736 digits, as Python gives: 0.04 s.
- **Harness tests.** `cargo test --release --test harness_test`: 1,143 pass and 6
  fail. The six expect `numeric overflow`: `088_numeric_range`,
  `088_numeric_range_literal_operands`, `088_numeric_range_pow_sum`,
  `479_arith_overflow_div`, `479_arith_overflow_mul` and
  `479_arith_overflow_sub`. This was run on `big-2`.

```eu,notest
` :suppress
cross([a, b, c], [d, e, f]): [b * f - c * e, c * d - a * f, a * e - b * d]
` :suppress
p: [291493672529314, 259618209733833, 379287136024123]
` :suppress
q: [308409248682955, 156803514643857, 424989308414284]
` :target
r: cross(p, q) map(str.of)
` :target
z: cross(p, q) zip-with(*, p) foldl(+, 0)
```

```eu,notest
` :suppress
go(n, a, b): (n = 0) then(a, seq(b, go(n - 1, b, a + b)))
` :target
r: go(20000, 0, 1) str.of str.letters count
` :target
s: go(100000, 0, 1) % 1000000007
```

```eu,notest
` :suppress
fact(n, a): (n = 0) then(a, seq(a, fact(n - 1, a * n)))
` :target
r: fact(2000, 1) str.of str.letters count
```

```python
import random,subprocess
random.seed(17)
B=10**18
def lit(n):
    if -2**63<n<2**63: return '(%d)'%n if n>=0 and n<2**63 else '(0 - %d)'%-n if -n<2**63 else '(0 - 9223372036854775807 - 1)'
    s,m=(1,n) if n>=0 else (-1,-n); d=[]
    while m: d.append(m%B); m//=B
    e=str(d[-1])
    for c in d[-2::-1]: e='(%s * %d + %d)'%(e,B,c)
    return e if s>0 else '(0 - %s)'%e
edge=[0,1,-1,2**63-1,2**63,-2**63,-2**63-1,2**64-1,2**64,2**64+1,-2**64,2**127]
def rn():
    r=random.random()
    if r<.4: return random.choice(edge)+random.randint(-2,2)
    return random.randint(-1,1)*random.getrandbits(random.choice([5,62,64,65,130,400]))
rows=[];want=[]
for i in range(1500):
    a,b=rn(),rn(); op=random.choice('+-*/%=<>')
    if op in '/%' and b==0: op='+'
    v={'+':a+b,'-':a-b,'*':a*b,'/':b and a//b,'%':b and a%b,'=':a==b,'<':a<b,'>':a>b}[op]
    want.append(str(v).lower() if op in '=<>' else str(v)); rows.append('r%d: (%s %s %s) str.of'%(i,lit(a),op,lit(b)))
open('rnd.eu','w').write('\n'.join(rows)+'\n')
import os
for env in({},{'EU_GC_VERIFY':'2','EU_GC_STRESS':'1','EU_GC_POISON':'1'}):
    o=subprocess.run(['timeout','250','./eu-bigi','rnd.eu','-x','edn'],stdin=subprocess.DEVNULL,capture_output=True,text=True,env={**os.environ,**env})
    import re
    got=dict(re.findall(r':(r\d+) "([^"]*)"',o.stdout)); bad=[(rows[i],want[i],got.get('r%d'%i)) for i in range(1500) if got.get('r%d'%i)!=want[i]]
    print(env,len(got),'wrong',len(bad),bad[:3],o.stderr[:300])
```

## 5. How long one operation takes near the limit

`num-bigint` 0.4.8 on its own, one run each. The operand has the number of bits
given; the division is of its square by itself:

| bits | multiply | divide | to digits | from digits |
|---|---|---|---|---|
| 64,000 | 0.4 ms | 0.8 ms | 1.1 ms | 0.5 ms |
| 256,000 | 3.4 ms | 6.5 ms | 7.9 ms | 6.6 ms |
| 1,000,000 | 22 ms | 54 ms | 56 ms | 97 ms |
| 4,000,000 | 165 ms | 412 ms | 473 ms | 1.64 s |
| 16,000,000 | 1.24 s | 3.28 s | | |

`powmod` and `modinv`, one run each, up to three at a time:

| operation | exponent bits | modulus bits | time |
|---|---|---|---|
| `modpow` | 2,048 | 2,048 | 11 ms |
| `modpow` | 4,096 | 4,096 | 45 ms |
| `modpow` | 8,192 | 8,192 | 0.67 s |
| `modpow` | 16,384 | 16,384 | 4.29 s |
| `modpow` | 1,000,000 | 1,024 | 1.21 s |
| `modpow` | 4,000,000 | 256 | 0.55 s |
| `modpow` | 4,000,000 | 64 | 0.24 s |
| `modpow` | 64 | 1,000,000 | 56.8 s |
| `modinv` | | 8,192 | 7 ms |
| `modinv` | | 65,536 | 0.84 s |
| `modinv` | | 262,144 | 24.1 s |

The version matters. At 1 million bits, on another machine, one run each:

| version | divide | to digits | from digits |
|---|---|---|---|
| 0.4.6, as in `Cargo.lock` | 350 ms | 193 ms | 94 ms |
| 0.4.8 | 57 ms | 55 ms | 90 ms |

`ilog` of 2^1,000,000 − 1 on the same machine with 0.4.8, one run each:

| base | today's method | repeated squaring |
|---|---|---|
| 2 | 2.62 s | 2.1 ms |
| 3 | | 13 ms |
| 10 | | 7.9 ms |
| 2^64 − 1 | | 19 ms |

The two methods agree on 200,000 random pairs, with arguments of up to 192 bits,
and the second is right at `b^e` and `b^e − 1` for each base. For `b ≥ 2` and
`n ≥ 1`:

```rust
fn ilog(b: &BigUint, n: &BigUint) -> u64 {
    if b > n { return 0; }
    let mut powers = vec![b.clone()]; // b^1, b^2, b^4, ...
    loop {
        let last = powers.last().unwrap();
        if 2 * last.bits() - 1 > n.bits() { break; }
        let square = last * last;
        if square > *n { break; }
        powers.push(square);
    }
    let (mut rest, mut k) = (n.clone(), 0u64);
    for i in (0..powers.len()).rev() {
        if rest >= powers[i] { rest /= &powers[i]; k += 1 << i; }
    }
    k
}
```

## 6. Sizes

`rustc` on enums of the same shape as `ExactNum`, and as `DictKey` around it: 16
bytes each, whether the third case is a `u64` or a pointer.

```rust
use std::{mem::size_of,ptr::NonNull};
#[allow(dead_code)] enum EN{Int(i64),UInt(u64),Float(f64)}
#[allow(dead_code)] enum EB{Int(i64),Big(NonNull<u8>),Float(f64)}
#[allow(dead_code)] enum P<T>{Num(T),Str(NonNull<u8>),Sym(u32),List(NonNull<u8>)}
fn main(){println!("{} {} {} {}",size_of::<EN>(),size_of::<EB>(),size_of::<P<EN>>(),size_of::<P<EB>>());}
```

## 7. The prototype

Applies to `b52f1ad`. The new file `src/eval/memory/bigint.rs`:

```rust
//! PROTOTYPE: an integer outside the i64 range, digits inline in one object.
use std::{cmp::Ordering, ptr::NonNull};

use num_bigint::{BigInt, BigUint, Sign};

use super::{
    alloc::{ScopedAllocator, StgObject},
    collect::{CollectorHeapView, CollectorScope, GcScannable, ScanPtr},
    syntax::RefPtr,
};
use crate::eval::error::ExecutionError;

/// Sign and length, followed inline by `len` 64-bit digits, least first.
/// Canonical: no leading zero digit, and never a value that fits an i64.
#[repr(C)]
pub struct HeapBigInt {
    neg: u32,
    len: u32,
}

impl StgObject for HeapBigInt {}

impl GcScannable for HeapBigInt {
    fn scan<'a>(&'a self, _: &'a dyn CollectorScope, _: &mut CollectorHeapView<'a>, _: &mut Vec<ScanPtr<'a>>) {}
    fn scan_and_update(&mut self, _: &CollectorHeapView<'_>) {}
}

impl HeapBigInt {
    pub fn alloc<'guard, A: ScopedAllocator<'guard>>(mem: &A, n: &BigInt) -> Result<RefPtr<HeapBigInt>, ExecutionError> {
        let digits = n.magnitude().to_u64_digits();
        let raw = mem.alloc_bytes_uninit(8 + 8 * digits.len())?;
        let p: NonNull<HeapBigInt> = raw.cast();
        // SAFETY (prototype): fresh allocation of header plus digits
        unsafe {
            p.as_ptr().write(HeapBigInt { neg: (n.sign() == Sign::Minus) as u32, len: digits.len() as u32 });
            std::ptr::copy_nonoverlapping(digits.as_ptr(), p.as_ptr().add(1) as *mut u64, digits.len());
        }
        Ok(p)
    }
    pub fn digits(&self) -> &[u64] {
        // SAFETY (prototype): `alloc` wrote `len` digits after the header
        unsafe { std::slice::from_raw_parts((self as *const Self).add(1) as *const u64, self.len as usize) }
    }
    pub fn to_bigint(&self) -> BigInt {
        let words: Vec<u32> = self.digits().iter().flat_map(|d| [*d as u32, (*d >> 32) as u32]).collect();
        BigInt::from_biguint(if self.neg != 0 { Sign::Minus } else { Sign::Plus }, BigUint::new(words))
    }
    pub fn compare(&self, o: &Self) -> Ordering { self.to_bigint().cmp(&o.to_bigint()) }
}
```

````diff
diff --git a/src/eval/bytecode/closure.rs b/src/eval/bytecode/closure.rs
index 6cd4f90..89a3f28 100644
--- a/src/eval/bytecode/closure.rs
+++ b/src/eval/bytecode/closure.rs
@@ -150,6 +150,10 @@ fn scan_native<'a>(
             // Push so the container scans (and evacuates) its heap storage.
             out.push(ScanPtr::from_non_null(scope, *ptr));
         }
+        Native::Big(ptr) if marker.mark(*ptr) => {
+            // Push so the container scans (and evacuates) its heap storage.
+            out.push(ScanPtr::from_non_null(scope, *ptr));
+        }
         _ => {}
     }
 }
@@ -183,6 +187,11 @@ fn update_native(native: &mut Native, heap: &CollectorHeapView<'_>) {
                 *ptr = new_ptr;
             }
         }
+        Native::Big(ptr) => {
+            if let Some(new_ptr) = heap.forwarded_to(*ptr) {
+                *ptr = new_ptr;
+            }
+        }
         _ => {}
     }
 }
diff --git a/src/eval/bytecode/machine.rs b/src/eval/bytecode/machine.rs
index bc475ec..2ab1d73 100644
--- a/src/eval/bytecode/machine.rs
+++ b/src/eval/bytecode/machine.rs
@@ -744,6 +744,10 @@ fn scan_const<'a>(
             // Push so the container scans (and evacuates) its heap storage.
             out.push(ScanPtr::from_non_null(scope, *ptr));
         }
+        Ref::V(Native::Big(ptr)) if marker.mark(*ptr) => {
+            // Push so the container scans (and evacuates) its heap storage.
+            out.push(ScanPtr::from_non_null(scope, *ptr));
+        }
         _ => {}
     }
 }
@@ -777,6 +781,11 @@ fn update_const(r: &mut Ref, heap: &CollectorHeapView<'_>) {
                 *ptr = new;
             }
         }
+        Ref::V(Native::Big(ptr)) => {
+            if let Some(new) = heap.forwarded_to(*ptr) {
+                *ptr = new;
+            }
+        }
         _ => {}
     }
 }
diff --git a/src/eval/memory/array.rs b/src/eval/memory/array.rs
index fc48a9f..0c28f4b 100644
--- a/src/eval/memory/array.rs
+++ b/src/eval/memory/array.rs
@@ -305,6 +305,7 @@ impl<T: Sized + Clone> Array<T> {
     }
 
     /// Add an item at the end
+    #[inline(always)]
     pub fn push<'guard, A: ScopedAllocator<'guard>>(
         &mut self,
         mem: &A,
diff --git a/src/eval/memory/mod.rs b/src/eval/memory/mod.rs
index 81c65a2..3ae4e43 100644
--- a/src/eval/memory/mod.rs
+++ b/src/eval/memory/mod.rs
@@ -1,6 +1,7 @@
 //! Allocation and memory management for the machine
 pub mod alloc;
 pub mod array;
+pub mod bigint;
 pub mod block;
 pub mod bump;
 pub mod collect;
diff --git a/src/eval/memory/syntax.rs b/src/eval/memory/syntax.rs
index ff59ed9..35744c3 100644
--- a/src/eval/memory/syntax.rs
+++ b/src/eval/memory/syntax.rs
@@ -43,6 +43,8 @@ pub enum Native {
     Vec(RefPtr<HeapVec>),
     /// An opaque PRNG stream state (SplitMix64 state word)
     Prng(u64),
+    /// PROTOTYPE: an integer outside the i64 range
+    Big(RefPtr<super::bigint::HeapBigInt>),
     /// A handle into the ProducerTable for lazy producers
     Producer(u32),
 }
@@ -58,6 +60,7 @@ impl PartialEq for Native {
             (Native::Dict(a), Native::Dict(b)) => a == b,
             (Native::NdArray(a), Native::NdArray(b)) => a == b,
             (Native::Vec(a), Native::Vec(b)) => a == b,
+            (Native::Big(a), Native::Big(b)) => a == b,
             (Native::Prng(a), Native::Prng(b)) => a == b,
             (Native::Producer(a), Native::Producer(b)) => a == b,
             _ => false,
@@ -73,7 +76,7 @@ impl Native {
         match self {
             Native::Sym(_) => "symbol",
             Native::Str(_) => "string",
-            Native::Num(_) => "number",
+            Native::Num(_) | Native::Big(_) => "number",
             Native::Zdt(_) => "datetime",
             Native::Set(_) => "set",
             Native::Dict(_) => "dict",
@@ -115,6 +118,7 @@ impl fmt::Display for Native {
             Native::NdArray(_) => {
                 write!(f, "<array>")
             }
+            Native::Big(p) => write!(f, "{}", unsafe { p.as_ref() }.to_bigint()),
             Native::Vec(_) => {
                 write!(f, "<vec>")
             }
diff --git a/src/eval/primitive.rs b/src/eval/primitive.rs
index fb63ab7..e3b2e57 100644
--- a/src/eval/primitive.rs
+++ b/src/eval/primitive.rs
@@ -8,6 +8,8 @@ pub enum Primitive {
     Sym(String),
     Str(String),
     Num(Number),
+    /// PROTOTYPE: digits of an integer outside the i64 range
+    Big(String),
     Bool(bool),
     ZonedDateTime(DateTime<FixedOffset>),
     Null,
diff --git a/src/eval/stg/arith.rs b/src/eval/stg/arith.rs
index c9946d7..91d305a 100644
--- a/src/eval/stg/arith.rs
+++ b/src/eval/stg/arith.rs
@@ -2,7 +2,7 @@
 
 use std::rc::Rc;
 
-use num_bigint::BigUint;
+use num_bigint::{BigInt, BigUint};
 use serde_json::Number;
 
 use crate::{
@@ -14,6 +14,7 @@ use crate::{
             CallGlobal1, CallGlobal2, CallGlobal3, IntrinsicMachine, StgIntrinsic,
         },
         memory::{
+            bigint::HeapBigInt,
             mutator::MutatorHeapView,
             number::ExactNum,
             syntax::{Native, Ref},
@@ -146,6 +147,54 @@ pub(super) fn add_numbers(smid: Smid, x: &Number, y: &Number) -> Result<Number,
     total.ok_or_else(|| ExecutionError::NumericRangeError(smid, x.clone(), y.clone()))
 }
 
+/// PROTOTYPE: arithmetic with an operand or a result outside the i64 range.
+#[cold]
+#[inline(never)]
+fn big_binop(machine: &mut dyn IntrinsicMachine, view: MutatorHeapView<'_>, a: &Native, b: &Native, op: char) -> Result<(), ExecutionError> {
+    let smid = machine.annotation();
+    let int = |n: &Native| match n {
+        Native::Num(n) => exact_int(n).map(BigInt::from),
+        Native::Big(p) => Some(view.scoped(*p).to_bigint()),
+        _ => None,
+    };
+    let (Some(x), Some(y)) = (int(a), int(b)) else {
+        let float = |n: &Native| match n {
+            Native::Num(n) => n.as_f64(),
+            Native::Big(p) => view.scoped(*p).to_bigint().to_string().parse().ok(),
+            _ => None,
+        };
+        let (Some(x), Some(y)) = (float(a), float(b)) else {
+            return Err(ExecutionError::Panic(smid, "prototype: not a number".to_string()));
+        };
+        let r = match op { '+' => x + y, '-' => x - y, '*' => x * y, '/' => (x / y).floor(), _ => x - y * (x / y).floor() };
+        return match Number::from_f64(r) {
+            Some(n) => machine_return_num(machine, view, n),
+            None => Err(ExecutionError::Panic(smid, "prototype: float range".to_string())),
+        };
+    };
+    let zero = BigInt::from(0);
+    if matches!(op, '/' | '%') && y == zero {
+        return Err(ExecutionError::DivisionByZero(smid, "floor division (/)".to_string()));
+    }
+    let r = match op {
+        '+' => x + y,
+        '-' => x - y,
+        '*' => x * y,
+        _ => {
+            let (mut q, mut m) = (&x / &y, &x % &y);
+            if m != zero && ((m < zero) != (y < zero)) { q -= 1; m += &y; }
+            if op == '/' { q } else { m }
+        }
+    };
+    match i64::try_from(&r) {
+        Ok(i) => machine_return_num(machine, view, Number::from(i)),
+        Err(_) => {
+            let p = HeapBigInt::alloc(&view, &r)?;
+            machine.return_native(view, Native::Big(p))
+        }
+    }
+}
+
 /// ADD(l, r) - add l to r
 pub struct Add;
 
@@ -169,9 +218,27 @@ impl StgIntrinsic for Add {
         let a_native = machine.resolve_native(view, &args[0]);
         let b_native = machine.resolve_native(view, &args[1]);
         if let (Ok(ref a), Ok(ref b)) = (&a_native, &b_native) {
+            if let (Native::Num(x), Native::Num(y)) = (a, b) {
+                if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
+                    if let Some(n) = l.checked_add(r) {
+                        return machine_return_num(machine, view, Number::from(n));
+                    }
+                    return big_binop(machine, view, a, b, '+');
+                }
+                if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
+                    if (x.is_f64() || y.is_f64()) {
+                        if let Some(n) = Number::from_f64(l + r) {
+                            return machine_return_num(machine, view, n);
+                        }
+                    }
+                }
+            }
             if matches!(a, Native::NdArray(_)) || matches!(b, Native::NdArray(_)) {
                 return array_binop(machine, view, &args[0], &args[1], |a, b| a + b);
             }
+            if matches!(a, Native::Big(_)) || matches!(b, Native::Big(_)) {
+                return big_binop(machine, view, a, b, '+');
+            }
         }
 
         let x = num_arg(machine, view, &args[0])?;
@@ -207,9 +274,27 @@ impl StgIntrinsic for Sub {
         let a_native = machine.resolve_native(view, &args[0]);
         let b_native = machine.resolve_native(view, &args[1]);
         if let (Ok(ref a), Ok(ref b)) = (&a_native, &b_native) {
+            if let (Native::Num(x), Native::Num(y)) = (a, b) {
+                if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
+                    if let Some(n) = l.checked_sub(r) {
+                        return machine_return_num(machine, view, Number::from(n));
+                    }
+                    return big_binop(machine, view, a, b, '-');
+                }
+                if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
+                    if (x.is_f64() || y.is_f64()) {
+                        if let Some(n) = Number::from_f64(l - r) {
+                            return machine_return_num(machine, view, n);
+                        }
+                    }
+                }
+            }
             if matches!(a, Native::NdArray(_)) || matches!(b, Native::NdArray(_)) {
                 return array_binop(machine, view, &args[0], &args[1], |a, b| a - b);
             }
+            if matches!(a, Native::Big(_)) || matches!(b, Native::Big(_)) {
+                return big_binop(machine, view, a, b, '-');
+            }
         }
 
         let x = num_arg(machine, view, &args[0])?;
@@ -271,9 +356,27 @@ impl StgIntrinsic for Mul {
         let a_native = machine.resolve_native(view, &args[0]);
         let b_native = machine.resolve_native(view, &args[1]);
         if let (Ok(ref a), Ok(ref b)) = (&a_native, &b_native) {
+            if let (Native::Num(x), Native::Num(y)) = (a, b) {
+                if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
+                    if let Some(n) = l.checked_mul(r) {
+                        return machine_return_num(machine, view, Number::from(n));
+                    }
+                    return big_binop(machine, view, a, b, '*');
+                }
+                if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
+                    if (x.is_f64() || y.is_f64()) {
+                        if let Some(n) = Number::from_f64(l * r) {
+                            return machine_return_num(machine, view, n);
+                        }
+                    }
+                }
+            }
             if matches!(a, Native::NdArray(_)) || matches!(b, Native::NdArray(_)) {
                 return array_binop(machine, view, &args[0], &args[1], |a, b| a * b);
             }
+            if matches!(a, Native::Big(_)) || matches!(b, Native::Big(_)) {
+                return big_binop(machine, view, a, b, '*');
+            }
         }
 
         let x = num_arg(machine, view, &args[0])?;
@@ -335,9 +438,27 @@ impl StgIntrinsic for Div {
         let a_native = machine.resolve_native(view, &args[0]);
         let b_native = machine.resolve_native(view, &args[1]);
         if let (Ok(ref a), Ok(ref b)) = (&a_native, &b_native) {
+            if let (Native::Num(x), Native::Num(y)) = (a, b) {
+                if let (Some(l), Some(r)) = (x.as_i64(), y.as_i64()) {
+                    if let Some(n) = floor_div_i64(l, r) {
+                        return machine_return_num(machine, view, Number::from(n));
+                    }
+                    return big_binop(machine, view, a, b, '/');
+                }
+                if let (Some(l), Some(r)) = (x.as_f64(), y.as_f64()) {
+                    if (x.is_f64() || y.is_f64()) && r != 0.0 {
+                        if let Some(n) = num_from_floored((l / r).floor()) {
+                            return machine_return_num(machine, view, n);
+                        }
+                    }
+                }
+            }
             if matches!(a, Native::NdArray(_)) || matches!(b, Native::NdArray(_)) {
                 return array_binop(machine, view, &args[0], &args[1], |a, b| a / b);
             }
+            if matches!(a, Native::Big(_)) || matches!(b, Native::Big(_)) {
+                return big_binop(machine, view, a, b, '/');
+            }
         }
 
         let x = num_arg(machine, view, &args[0])?;
@@ -397,6 +518,12 @@ impl StgIntrinsic for Mod {
         _emitter: &mut dyn Emitter,
         args: &[Ref],
     ) -> Result<(), crate::eval::error::ExecutionError> {
+        let (a, b) = (machine.resolve_native(view, &args[0]), machine.resolve_native(view, &args[1]));
+        if let (Ok(ref a), Ok(ref b)) = (&a, &b) {
+            if matches!(a, Native::Big(_)) || matches!(b, Native::Big(_)) {
+                return big_binop(machine, view, a, b, '%');
+            }
+        }
         let x = num_arg(machine, view, &args[0])?;
         let y = num_arg(machine, view, &args[1])?;
 
@@ -580,6 +707,19 @@ fn num_ord(smid: Smid, x: &Number, y: &Number) -> Result<std::cmp::Ordering, Exe
     Ok(ExactNum::from_number(x).cmp(&ExactNum::from_number(y)))
 }
 
+/// PROTOTYPE: order when either side is outside the i64 range.
+#[cold]
+#[inline(never)]
+fn big_cmp(view: MutatorHeapView<'_>, x: &Native, y: &Native) -> Option<std::cmp::Ordering> {
+    let zero = BigInt::from(0);
+    match (x, y) {
+        (Native::Big(a), Native::Big(b)) => Some(view.scoped(*a).compare(&view.scoped(*b))),
+        (Native::Big(a), Native::Num(_)) => Some(view.scoped(*a).to_bigint().cmp(&zero)),
+        (Native::Num(_), Native::Big(b)) => Some(zero.cmp(&view.scoped(*b).to_bigint())),
+        _ => None,
+    }
+}
+
 /// Polymorphic ordered comparison. Dispatches on native type, computes
 /// the ordering, and applies the given predicate.
 fn ordered_cmp(
@@ -607,10 +747,13 @@ fn ordered_cmp(
             Ok(pred(ls.cmp(rs)))
         }
         (Native::Zdt(ref dx), Native::Zdt(ref dy)) => Ok(pred(dx.cmp(dy))),
-        _ => Err(ExecutionError::ComparisonTypeMismatch(
-            machine.annotation(),
-            name.to_string(),
-        )),
+        (x, y) => match big_cmp(view, &x, &y) {
+            Some(o) => Ok(pred(o)),
+            None => Err(ExecutionError::ComparisonTypeMismatch(
+                machine.annotation(),
+                name.to_string(),
+            )),
+        },
     }
 }
 
diff --git a/src/eval/stg/debug.rs b/src/eval/stg/debug.rs
index b6d65b2..7398b46 100644
--- a/src/eval/stg/debug.rs
+++ b/src/eval/stg/debug.rs
@@ -89,7 +89,7 @@ fn render_native(n: &Native, view: MutatorHeapView<'_>, machine: &dyn IntrinsicM
         Native::Sym(id) => format!(":{}", machine.symbol_pool().resolve(*id)),
         Native::Zdt(dt) => dt.to_rfc3339(),
         Native::Set(_) => "<set>".to_string(),
-        Native::Dict(_) => n.to_string(),
+        Native::Dict(_) | Native::Big(_) => n.to_string(),
         Native::NdArray(ptr) => {
             let arr = view.scoped(*ptr);
             let shape = arr
diff --git a/src/eval/stg/emit.rs b/src/eval/stg/emit.rs
index 3953b92..b2fea96 100644
--- a/src/eval/stg/emit.rs
+++ b/src/eval/stg/emit.rs
@@ -374,6 +374,10 @@ impl StgIntrinsic for EmitNative {
             memory::syntax::Native::Vec(ptr) => {
                 emit_vec(machine, view, emitter, ptr, &RenderMetadata::empty())?;
             }
+            memory::syntax::Native::Big(p) => {
+                let d = Primitive::Big(view.scoped(p).to_bigint().to_string());
+                emit_scalar(machine, emitter, &RenderMetadata::empty(), &d)?;
+            }
             memory::syntax::Native::Sym(id) => {
                 let primitive = Primitive::Sym(machine.symbol_pool().resolve(id).to_string());
                 emit_scalar(machine, emitter, &RenderMetadata::empty(), &primitive)?;
@@ -440,6 +444,10 @@ impl StgIntrinsic for EmitTagNative {
             memory::syntax::Native::Vec(ptr) => {
                 emit_vec(machine, view, emitter, ptr, &RenderMetadata::new(tag))?;
             }
+            memory::syntax::Native::Big(p) => {
+                let d = Primitive::Big(view.scoped(p).to_bigint().to_string());
+                emit_scalar(machine, emitter, &RenderMetadata::new(tag), &d)?;
+            }
             memory::syntax::Native::Sym(id) => {
                 let primitive = Primitive::Sym(machine.symbol_pool().resolve(id).to_string());
                 emit_scalar(machine, emitter, &RenderMetadata::new(tag), &primitive)?;
diff --git a/src/eval/stg/eq.rs b/src/eval/stg/eq.rs
index 8f99893..1209595 100644
--- a/src/eval/stg/eq.rs
+++ b/src/eval/stg/eq.rs
@@ -303,6 +303,7 @@ impl StgIntrinsic for Eq {
         };
         let eq = match (x, y) {
             (Native::Num(ref nx), Native::Num(ref ny)) => num_eq(nx, ny),
+            (Native::Big(a), Native::Big(b)) => view.scoped(a).digits() == view.scoped(b).digits() && view.scoped(a).compare(&view.scoped(b)).is_eq(),
             (Native::Str(sx), Native::Str(sy)) => str_eq(view, sx, sy),
             (Native::Sym(id_x), Native::Sym(id_y)) => id_x == id_y,
             (Native::Set(sx), Native::Set(sy)) => {
diff --git a/src/eval/stg/parallel/serialise.rs b/src/eval/stg/parallel/serialise.rs
index bf81e16..3c6976f 100644
--- a/src/eval/stg/parallel/serialise.rs
+++ b/src/eval/stg/parallel/serialise.rs
@@ -411,6 +411,7 @@ fn encode_scalar(
         }
         Native::Set(_) => Err(not_serialisable(smid, combinator, "set")),
         Native::Dict(_) => Err(not_serialisable(smid, combinator, "dict")),
+        Native::Big(_) => Err(not_serialisable(smid, combinator, "big integer")),
         Native::NdArray(_) => Err(not_serialisable(smid, combinator, "array")),
         Native::Vec(_) => Err(not_serialisable(smid, combinator, "vec")),
         Native::Prng(_) => Err(not_serialisable(
diff --git a/src/eval/stg/printf.rs b/src/eval/stg/printf.rs
index abe8eef..40a1919 100644
--- a/src/eval/stg/printf.rs
+++ b/src/eval/stg/printf.rs
@@ -459,6 +459,7 @@ pub fn fmt(
                     string.as_str(),
                 )?
             }
+            Native::Big(_) => return Err(PrintfError::InvalidFormatString("prototype".to_string())),
             Native::Num(num) => write_numeric(
                 &mut output,
                 printf_spec.flags,
diff --git a/src/eval/stg/string.rs b/src/eval/stg/string.rs
index 65010d9..af6bf3e 100644
--- a/src/eval/stg/string.rs
+++ b/src/eval/stg/string.rs
@@ -127,6 +127,7 @@ impl StgIntrinsic for Str {
             Native::Sym(id) => machine.symbol_pool().resolve(id).to_string(),
             Native::Str(s) => (*view.scoped(s)).as_str().to_string(),
             Native::Num(n) => format!("{n}"),
+            b @ Native::Big(_) => b.to_string(),
             Native::Zdt(d) => format!("{d}"),
             Native::Set(_) => "<set>".to_string(),
             d @ Native::Dict(_) => d.to_string(),
diff --git a/src/eval/stg/support.rs b/src/eval/stg/support.rs
index b94c502..1ec3919 100644
--- a/src/eval/stg/support.rs
+++ b/src/eval/stg/support.rs
@@ -59,7 +59,7 @@ fn describe_native(
 /// Map a resolved native value to its intrinsic type for error reporting
 pub(crate) fn native_type(native: &Native) -> IntrinsicType {
     match native {
-        Native::Num(_) => IntrinsicType::Number,
+        Native::Num(_) | Native::Big(_) => IntrinsicType::Number,
         Native::Str(_) => IntrinsicType::String,
         Native::Sym(_) => IntrinsicType::Symbol,
         Native::Zdt(_) => IntrinsicType::ZonedDateTime,
diff --git a/src/export/edn.rs b/src/export/edn.rs
index 0854133..49ae5aa 100644
--- a/src/export/edn.rs
+++ b/src/export/edn.rs
@@ -73,6 +73,7 @@ impl FromPrimitive for Ordered {
             Primitive::Sym(s) if is_keyword_name(s) => Value::Keyword(Keyword::from_name(s)),
             Primitive::Sym(s) => Value::String(s.clone()),
             Primitive::Str(s) => Value::String(s.clone()),
+            Primitive::Big(d) => Value::BigInt(d.parse().unwrap()),
             Primitive::Num(n) => {
                 if let Some(i) = n.as_i64() {
                     Value::Integer(i)
diff --git a/src/export/eu.rs b/src/export/eu.rs
index 83890d5..95b2c65 100644
--- a/src/export/eu.rs
+++ b/src/export/eu.rs
@@ -48,6 +48,7 @@ impl FromPrimitive for EuValue {
             Primitive::Sym(s) => EuValue::Sym(s.clone()),
             Primitive::Str(s) => EuValue::Str(s.clone()),
             Primitive::Num(n) => EuValue::Num(n.clone()),
+            Primitive::Big(d) => EuValue::Str(d.clone()),
             Primitive::ZonedDateTime(dt) => EuValue::ZonedDateTime(*dt),
         }
     }
diff --git a/src/export/json.rs b/src/export/json.rs
index a576bd9..217bf2e 100644
--- a/src/export/json.rs
+++ b/src/export/json.rs
@@ -26,6 +26,7 @@ impl FromPrimitive for serde_json::Value {
             Primitive::Sym(s) => serde_json::Value::String(s.clone()),
             Primitive::Str(s) => serde_json::Value::String(s.clone()),
             Primitive::Num(n) => serde_json::Value::Number(n.clone()),
+            Primitive::Big(d) => serde_json::Value::String(d.clone()),
             Primitive::ZonedDateTime(dt) => serde_json::Value::String(super::iso8601(dt)),
         }
     }
diff --git a/src/export/markup.rs b/src/export/markup.rs
index 05e9edd..191e690 100644
--- a/src/export/markup.rs
+++ b/src/export/markup.rs
@@ -420,6 +420,7 @@ fn as_text(prim: &Primitive) -> String {
         Primitive::Sym(s) => s.clone(),
         Primitive::Str(s) => s.clone(),
         Primitive::Num(n) => format!("{n}"),
+        Primitive::Big(d) => d.clone(),
         Primitive::ZonedDateTime(dt) => super::iso8601(dt),
     }
 }
diff --git a/src/export/text.rs b/src/export/text.rs
index ce3dff3..111896c 100644
--- a/src/export/text.rs
+++ b/src/export/text.rs
@@ -35,6 +35,7 @@ fn as_text(prim: &Primitive) -> String {
         Primitive::Sym(s) => s.to_string(),
         Primitive::Str(s) => s.to_string(),
         Primitive::Num(n) => format!("{n}"),
+        Primitive::Big(d) => d.clone(),
         Primitive::ZonedDateTime(dt) => super::iso8601(dt),
     }
 }
diff --git a/src/export/toml.rs b/src/export/toml.rs
index be43ce1..ec68506 100644
--- a/src/export/toml.rs
+++ b/src/export/toml.rs
@@ -80,6 +80,7 @@ impl FromPrimitive for Value {
             Primitive::Bool(b) => Value::Boolean(*b),
             Primitive::Sym(s) => Value::String(s.clone()),
             Primitive::Str(s) => Value::String(s.clone()),
+            Primitive::Big(d) => Value::String(d.clone()),
             Primitive::Num(n) => {
                 if toml_integer_overflow(n).is_some() {
                     // Unreachable through the emit intrinsics, which reject
diff --git a/src/export/yaml.rs b/src/export/yaml.rs
index 8cbf697..ea90210 100644
--- a/src/export/yaml.rs
+++ b/src/export/yaml.rs
@@ -112,6 +112,7 @@ impl FromPrimitive for yaml_rust::Yaml {
                 Some(quoted) => yaml_rust::Yaml::Real(metadata.into(), quoted),
                 None => yaml_rust::Yaml::String(metadata.into(), s.clone()),
             },
+            Primitive::Big(d) => yaml_rust::Yaml::Real(metadata.into(), d.clone()),
             Primitive::Num(n) => {
                 if yaml_integer_overflow(n).is_some() {
                     // Unreachable through the emit intrinsics, which reject
````

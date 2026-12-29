# Whole numbers of any size: design

- **Status:** Agreed by the owner, 2026-12-29: all six recommendations in §8,
  built in 0.18
- **Date:** 2026-12-29
- **Bead:** eu-kc98.2 (ROADMAP DS5). Agreed for 0.17 as a design only
- **Measurements:** [the report](../reports/2026-12-29-big-integers-prototype.md),
  which has every program and run

"[ran]" marks what was run, on `b52f1ad` or on a throwaway prototype that is not
part of this change. All figures are **measured-single**.

## 1. Summary

A whole number that does not fit in 64 bits is an error today, whether it is
written, read or worked out. This design makes it an ordinary number.

- **There is one kind of whole number, of any size.** When a result does not fit
  in 64 bits it becomes a big one, and it goes back when it fits again. Nothing
  is declared, and there is no new type or function.
- **There are no exact fractions.** `÷` still gives a float. A program that needs
  them can hold a numerator and a denominator, which are now exact.
- **Ordinary arithmetic pays nothing.** The check for overflow is made already.
  What follows it changes, and only when it fails (§5).
- **Big digits are written out** in YAML, JSON, EDN and eucalypt output. TOML,
  whose integers are 64-bit by definition, still refuses them.

This is the case the bead starts from, the cross product of two positions near
3 × 10¹⁴:

```eu,notest
cross([a, b, c], [d, e, f]): [b * f - c * e, c * d - a * f, a * e - b * d]
```

Today it stops with `numeric overflow`. The prototype gives
`50861407418751068551629508161` and the two others exactly [ran].

## 2. Promotion, or a separate type

| | What it means | |
|---|---|---|
| **Promote** | `+`, `-`, `*`, `/`, `%`, `^` and `bit.shl` give the exact answer, whatever its size (as in Python, Ruby and Haskell's `Integer`) | **Recommended** |
| **Separate type** | The user writes `big(3) * x`; mixing the two kinds is an error or converts (as in JavaScript and Java) | |
| **Wider, but fixed** | 128 bits everywhere | |

A separate type asks the user to know in advance which sums will overflow. The
data does not say, and the failure appears on the real input and not on the
example. It also needs its own literals, conversions and rules for mixing, and
eucalypt's operators do not choose by declared type.

Fixed 128 bits only moves the edge: the bead's second case, solving through a
chain of divisions, has no bound. It would also double the size of every value
the engine moves.

**Promotion itself changes no working program.** In `+`, `-`, `*`, `/`, `%`, `^`
and `bit.shl` on whole numbers it gives an answer only where there is an error
today. On the prototype 1,143 of the 1,149 harness tests pass, and the six that
fail are the ones that expect `numeric overflow` [ran].

**Two things that go with it do change programs that work today** (decision 2):

| | Today [ran] | Proposed |
|---|---|---|
| `floor`, `ceiling`, `round` or `trunc` of a float past 2⁶³, and `/` or `quot` on floats when the result is past it: `10000000000000000000.0 floor str.of` | `"1e+19"`, still a float | `"10000000000000000000"`, a whole number |
| `num` of a long run of digits: `num("99999999999999999999")` | A float, silently rounded, so equal to `num("100000000000000000000")` | Exact, so not equal |

Such values are then written with all their digits, later sums on them are exact
where they were rounded, and TOML, which writes them as floats today, refuses
them. A random stream seeded with one between 2⁶³ and 2⁶⁴ is a different stream,
as a float and a whole number are read differently as seeds (`seed_to_u64`). A
program that wants the float can say so, by
adding `0.0` or writing `num("99999999999999999999.0")`.

**What is lost** is overflow as an alarm. A loop that was meant to reduce its
result, such as `h * 31 + c` without its `% m`, stops today at the first
overflow. It would instead grow, get slower, and give a large number. The size
limit in §4 stops a runaway in the end.

## 3. What each operation does

"Big" means outside −2⁶³ to 2⁶³ − 1. A value in that range is never big.

| | Rule |
|---|---|
| `+` `-` `*`, `negate`, `abs`, `bit.shl`, and `^` with a power of zero or more | Exact |
| `/` and `%` | Exact, rounding down as now |
| `quot` and `rem` | Exact, rounding towards zero as now |
| `^` with a negative power, or with a float on either side | A float, as now: each operand is rounded to a float first. `18446744073709551615 ^ -1` and `((10.0 ^ 20) floor) ^ 0.5` still work. Past the largest float it is an error |
| `÷` | A float, worked out as now: each operand is rounded to a float and then divided. When an operand is beyond the range of a float, the nearest float to the true quotient |
| `floor`, `ceiling`, `round`, `trunc`, and `/` and `quot` on floats | Always a whole number. Today a result past 2⁶³ is a float (§2) |
| A big and a float in `+`, `-`, `*`, `/`, `%`, `quot`, `rem` | The big is rounded to a float, as whole numbers past 2⁵³ are now. Past the largest float it is an error |
| `=` `<` `max` `sort-nums` … | By exact value, never by rounding, as now (`ExactNum`) |
| `sqrt`, `ln`, `arr` elements | Rounded to a float first |
| `mulmod` | Any size. It is then `a * b % m`, but faster within 64 bits |
| `powmod`, `modinv`, `crt` | Up to the lower limit in §4. `crt` no longer overflows: only each modulus is limited, not their product |
| `ilog` | Any size, by the faster method in §4 |
| `bit.and`, `bit.or`, `bit.xor`, `bit.not`, `bit.shr`, `bit.ctz` | As if the sign repeated for ever to the left, which agrees with today's answers. `bit.ctz(0)` stays 64 |
| `bit.popcount`, `bit.clz` | Need a width. They stay 64-bit, and refuse a big |
| `str.of`, and `%d`, `%u`, `%e`, `%f`, `%g` | From the exact value, as now for 64-bit numbers (#1496) |
| `%x`, `%o`, `%b` | A positive big in full. A negative one is refused, as these use 64-bit two's complement |
| Indexes, lengths, counts, seeds, the bound of `random.int` | As now: read exactly up to 2⁶⁴ − 1, and past that as the nearest float. Whatever is accepted, clamped or refused today still is. Past the largest float it is an error |

**One oddity goes.** Whole numbers from 2⁶³ to 2⁶⁴ − 1 are half supported now:
they can be read, and `9223372036854775808 + 1` works, but
`9223372036854775807 + 1` is an error, and YAML refuses to write them. They
become big numbers like any other. What works with them today still works and
gives the same answer: `random.stream(18446744073709551615)`,
`random.int(10000000000000000000)` and `[1, 2, 3] take(9223372036854775808)`
[ran].

**The type checker** needs no change. Its type is `number`, for whole numbers
and floats alike.

**Exact fractions** would be a new kind of number, to be printed in formats that
have none, and compared, sorted and used as keys. They also grow quickly, since
adding doubles the length of the denominator. In the two puzzles the bead names,
the divisions come out whole or can be left to the end, so big whole numbers are
enough. If fractions are wanted later, they can be a library over pairs.

## 4. Reading and writing

| | Reads | Writes |
|---|---|---|
| eucalypt source, `-x eu` | Any length | All digits |
| JSON | Any length | All digits. JSON sets no limit |
| YAML | Any length | All digits. YAML 1.2 sets no limit; the 64-bit one is our library's |
| EDN | Any length, with or without `N` | All digits, with `N` |
| TOML | 64-bit, then an error | 64-bit, then `EU-RENDER-UNREPRESENTABLE` as now |
| text, HTML | | All digits |
| CSV | As now: text until the program converts it | |
| `num("…")` | Any length, exactly. Today it quietly gives a float past 2⁶⁴ [ran] | |

**The reader at the other end** may round. JavaScript keeps 53 bits, and has
done so with eucalypt's 64-bit output all along. Someone who needs the digits to
survive writes `str.of`. The guide will say so.

**A size limit.** A number may have up to 1 million bits, about 301,000 digits.
Past that is an error that names the limit. Without one, `10 ^ 10 ^ 10` would
try to fill memory. A built-in also cannot answer Ctrl-C until it finishes, so
the limit is set where one operation takes about a tenth of a second [ran]:

With `num-bigint` 0.4.8:

| | 1 million bits | 4 million bits |
|---|---|---|
| multiply | 0.02 s | 0.16 s |
| divide a number twice as long | 0.05 s | 0.41 s |
| write as digits | 0.06 s | 0.47 s |
| read from digits | 0.10 s | 1.64 s |

`^`, `*` and `bit.shl` work out the size of the result before they start, and
compare it with the heap limit too. The importers apply the same limit to the
digits they read.

**`powmod` and `modinv` need a lower one,** because their cost grows much
faster:

| | 4,096 bits | 8,192 bits | 16,384 bits | Longer |
|---|---|---|---|---|
| `powmod`, exponent and modulus | 0.04 s | 0.67 s | 4.3 s | 57 s: 64-bit exponent, 1 million bit modulus |
| `modinv` | | 0.007 s | | 0.84 s at 65,536, 24 s at 262,144 |

Both take a modulus of up to 4,096 bits, and `powmod` an exponent of up to 4,096
bits. When the modulus fits in 64 bits the exponent may be of any size: 4
million bits took 0.24 s. A number to be raised or inverted is first reduced by
the modulus, so it may be of any size. `crt` inverts its running product by each
modulus in turn, so only the moduli have this limit. Past it is an error that
names the function and the limit.

**`ilog` needs a faster method.** It multiplies by the base once for each step
today, all inside one built-in: 2.6 s for base 2 at 1 million bits. Squaring the
base repeatedly, then dividing by those powers from the largest down, takes
0.02 s at most, and agrees with today's method on 200,000 random cases [ran].

## 5. How it is held, and what it costs

**A big number is one heap object:** its sign, its length, and its digits after
them, 64 bits each. That is how a list key in a `dict` is held already. It meets
the rule of ROADMAP §4.8: no Rust `Vec` or `BigInt` in the heap, and nothing to
free. The arithmetic itself uses the `num-bigint` crate, already a dependency.
Operands are copied out, the result is copied in, and nothing of Rust's outlives
the built-in.

**The engine gains one kind of value beside the number.** Values stay the same
size, and so do the keys of dicts and the elements of sets and vecs, 16 bytes
[ran]. A value in the 64-bit range is always the ordinary kind. So two values of
different kinds are never equal, and the common path never looks at a big one.

**Why not one type that holds either.** `serde_json` can keep numbers of any
length, but does it by turning every number into a string. A Rust enum with a
`BigInt` inside breaks the rule above.

**The 64-bit path.** `ADD`, `SUB`, `MUL` and `DIV` already test for overflow,
and raise the error in the branch that fails. That branch now calls a separate
function, marked cold. The prototype also moved the test for two 64-bit operands
to the front, before the test for arrays.

| Loop, 100,000 steps | Instructions, start-up removed | Time, 400,000 steps |
|---|---|---|
| multiply, add and subtract | −7.4% | 1.61 s, was 1.93 s |
| multiply, add, divide, remainder | −3.3% | 4.25 s, was 4.31 s |
| floats | −6.0% | 1.40 s, was 1.43 s |
| compare, add and subtract | −4.8% | 1.37 s, was 1.45 s |

The engine takes the same number of ticks in every program tried. The times vary
too much to show a difference this small; the instruction counts repeat to
within 0.1%.

**A warning for the build.** At first the standard benches took up to 3.4%
*more* instructions on the prototype, start-up removed, though they do little
arithmetic. The cause was not the new code. The compiler had stopped inlining
`Array::push`, which the engine calls at every step. With `#[inline(always)]` on
it, in both builds, the prototype takes 0.8% to 3.4% *fewer* on the same
benches, and the table above gives the four loops. (`021_io_loop` is not counted
here: nearly all of it is start-up, which varies by more than its own work could
show.) Differences of this size come from the compiler's choices as much as from
the design. What they show is that the design adds no cost of its own.

So the gate in §7 counts instructions on the benches and not only on arithmetic.

**Cost of big numbers.** 100,000 additions of a Fibonacci sequence, up to 20,899
digits, take 0.68 s and peak at 1,030 blocks, about the least any long run uses
[ran]. The factorial of 2,000 takes 0.04 s.

## 6. What else has to know

- **The collector** marks and moves the object, and finds nothing inside to
  follow. A container with big numbers in it must be traced, as one with strings
  is now, so the flag `has_strings` comes to mean "has pointers".
- **Rooting (eu-xind0.15).** Operands are copied out before the result is
  allocated, so nothing is held across an allocation.
- **Source and the compiled prelude** keep numbers as text, or in a form that
  owns its digits, until the program is loaded. That is how strings work.
- **`par-map` and friends** send a number between processes as a tag and digits.
  They gain a tag.
- **JSON output** goes through `serde_json`'s own tree, which cannot hold these
  digits. It needs the small tree of its own that EDN and eucalypt output have.
- **`serde_json::Number`** stays for the 64-bit and float path in the first
  steps. Replacing it with our own two-case number (a 64-bit integer or a float)
  is the last step. That is worth doing once the values between 2⁶³ and 2⁶⁴ are
  big, since it is simpler, and it lets YAML's `.inf` and `.nan` be floats
  (eu-xind0.18).

## 7. Go or no-go

The build goes in only if all of these hold, measured against `master` on one
machine, with the compiled prelude that users run and with the source prelude:

| What | Limit |
|---|---|
| Instructions, on the four loops in §5 and the benches `015` to `023` but not `021`, start-up removed | No more than 0.5% above on any |
| Ticks, on the same and on `021` | The same |
| Size of a value, a key and an element | No larger |
| Big results, against another implementation on random operands | Equal, in every operation, around 0, ±2⁶³, ±2⁶⁴ and the size limits |
| Under `EU_GC_VERIFY=2`, `EU_GC_STRESS=1` and `EU_GC_POISON=1` | Clean |

The prototype meets all five for what it covers, with the source prelude only.
On random operands, 1,500 results in `+`, `-`, `*`, `/`, `%`, `=`, `<` and `>`
agree with Python's, also under the collector's checks [ran]. It does not cover
keys, sets and vecs, literals, importers, the size limit, or comparing a big
number with a float.

## 8. Decisions for the owner

1. **Promote to big numbers automatically, with one `number` type (§2)?**
   *Recommended: yes.* The alternative is a separate type that the user asks
   for, which keeps overflow as an alarm.
2. **Accept the two changes to programs that work today (§2)?** *Recommended:
   yes.* They finish the agreed rule that `floor` and `ceiling` return whole
   numbers, and end a silent rounding. The alternative is to leave a float a
   float past 2⁶³, and `num` as it is.
3. **Leave out exact fractions (§3)?** *Recommended: yes.*
4. **Write all the digits in YAML, JSON and EDN, and refuse in TOML (§4)?**
   *Recommended: yes.* The alternative is to refuse in YAML and JSON too, to
   protect readers that round, and make the user choose `str.of`.
5. **Limit a number to 1 million bits, and `powmod` and `modinv` to 4,096
   (§4)?** *Recommended: yes*, so that, with the faster `ilog`, no single
   operation is a long pause. The
   alternative is the heap limit alone, which allows pauses of minutes.
6. **When to build it?** *Recommended: 0.18*, as nothing in 0.17 needs it.

## 9. Building it

Three beads, in order. The first two must ship in the same release, or a big
number would be refused as a key. The first two touch the heap, so each needs
two reviews.

1. **The value and its arithmetic:** the heap object, the operators, comparison,
   `str.of` and formats, source and importers, output, the size limit, and the
   end of the 2⁶³ to 2⁶⁴ oddity. `Cargo.lock` has `num-bigint` 0.4.6, which
   divides and writes digits several times slower at the limit, so this step
   raises it to 0.4.8 or later. The six overflow tests become tests of answers,
   and new error tests cover the limit.
2. **Everywhere else:** dict keys, sets and vecs, `par-map`, `bit`, the modular
   functions, `ilog`, and the guide's *Integer Overflow* section rewritten.
3. **Our own number type** in place of `serde_json::Number`, with eu-xind0.18.

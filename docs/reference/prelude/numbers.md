# Numbers and Arithmetic

## Arithmetic Operators

| Function | Description |
|----------|-------------|
| `(l ∣ r)` | `true` if `l` divides `r`, i.e. `r % l = 0`; `3 ∣ 12` is `true`. Note `∣` is U+2223 (divides), not `\|` |
| `(l ∤ r)` | `true` if `l` does not divide `r`, i.e. `not(l ∣ r)`; `5 ∤ 12` is `true` |
| `(∸ x)` | Unary minus; negate |

## Numeric Functions

| Function | Description |
|----------|-------------|
| `inc` | Increment number `x` by 1 |
| `dec` | Decrement number `x` by 1 |
| `negate` | Negate number `n` |
| `abs(n)` | Absolute value of number `n` |
| `zero?` | Return true if and only if number `n` is 0 |
| `pos?` | Return true if and only if number `n` is strictly positive |
| `neg?` | Return true if and only if number `n` is strictly negative |
| `num` | Parse number from string |
| `floor` | Round `n` downwards to an integer: `floor(2.7)` is 2 and `floor(-2.7)` is -3. The result is an integer whenever it lies in the 64-bit signed integer range; a float beyond that range is already whole and is returned as it is |
| `ceiling` | Round `n` upwards to an integer: `ceiling(2.2)` is 3 and `ceiling(-2.2)` is -2. The result is an integer whenever it lies in the 64-bit signed integer range; a float beyond that range is already whole and is returned as it is |
| `⌈⌉` | Ceiling bracket notation, round `n` upwards to nearest integer |
| `⌊⌋` | Floor bracket notation, round `n` downwards to nearest integer |
| `round(x)` | The integer nearest to `x`, rounding a half away from zero (as C's `round` and Rust's `f64::round` do, not to even): `round(2.5)` is 3, `round(-2.5)` is -3 and `round(0.5)` is 1. An integer argument is returned unchanged. The result is an integer whenever it lies in the 64-bit signed integer range; a float beyond that range is already whole and is returned as it is |
| `trunc(x)` | The integer part of `x`, truncating towards zero: `trunc(2.7)` is 2 and `trunc(-2.7)` is -2. An integer argument is returned unchanged. The result is an integer whenever it lies in the 64-bit signed integer range; a float beyond that range is already whole and is returned as it is |
| `pow(b, e)` | Raise `b` to the power `e`; an integer base with a non-negative integer exponent gives an integer, or a numeric-overflow error when the result is out of range; a negative exponent gives a float, and a zero base with a negative exponent is an error |
| `ln(x)` | The natural logarithm of `x`, as a float; an error when `x <= 0` |
| `log2(x)` | The base-2 logarithm of `x`, as a float; an error when `x <= 0` |
| `log10(x)` | The base-10 logarithm of `x`, as a float; an error when `x <= 0` |
| `log(b, x)` | The logarithm of `x` to base `b`, as a float, so `1000 log(10)` is 3; uses `log2` or `log10` when `b` is 2 or 10, and `ln(x) ÷ ln(b)` otherwise; `log(b, 1)` is 0. An error when `b <= 0`, `b = 1` or `x <= 0` |
| `exp(x)` | `e` raised to the power `x`, as a float; a numeric-overflow error when the result is too large to represent |
| `sqrt(x)` | The square root of `x`, as a float; an error when `x < 0` |
| `ilog(b, n)` | The exact integer floor logarithm of `n` to base `b`: the largest integer `k` with `b^k <= n`, computed with integer arithmetic only, so `ilog(10, 999)` is 2 and `ilog(10, 1000)` is 3. `b` must be an integer of at least 2 and `n` an integer of at least 1; anything else is an error. A whole-valued float such as `1000.0` is accepted and taken at its stored value: a literal too large for an integer, such as `99999999999999999999`, is stored as the float `1e20`, so its `ilog` is that of `1e20` |
| `div(a, b)` | Floor division; same as `a / b` |
| `mod(a, b)` | Floor modulus; same as `a % b` |
| `quot(a, b)` | Truncation division; rounds toward zero |
| `rem(a, b)` | Truncation remainder; result has same sign as dividend |
| `mulmod(a, b, m)` | `a * b` modulo `m`, exact for all 64-bit signed integers (computed in 128 bits); result in `[0, m)` |
| `powmod(b, e, m)` | `b` raised to the power `e` modulo `m`, exact for all 64-bit signed integers; `e` must be non-negative; result in `[0, m)` |
| `modinv(a, m)` | The inverse of `a` modulo `m`: `x` in `[0, m)` with `mulmod(a, x, m) = 1 % m` (so `modinv(a, 1)` is 0); an error when `a` and `m` are not coprime |
| `crt(congruences)` | Chinese remainder theorem: given `[[r, m], ...]`, the least non-negative `x` with `x ≡ r (mod m)` for every pair; the moduli must be pairwise coprime (otherwise an error from `modinv`) and the running product of the moduli should fit within 64 bits (a running product past 2^63 may stop with a `numeric overflow` error). Remainders are normalised; the empty list gives 0 |
| `gcd(a, b)` | Greatest common divisor of integers `a` and `b`, always non-negative: `gcd(0, b)` is `\|b\|` and `gcd(0, 0)` is 0. A non-integer argument is an error |
| `lcm(a, b)` | Least common multiple of integers `a` and `b`, always non-negative: `lcm(0, _)` and `lcm(_, 0)` are 0. A non-integer argument is an error |
| `sum(l)` | Sum a list of numbers |
| `product(l)` | Multiply a list of numbers |
| `max(l, r)` | Return max of `l` and `r` by `>` |
| `max-of(l)` | Return max element in list of numbers `l` - error if empty. Strict: each step's running maximum is evaluated as it is reached, so a long list runs in constant stack |
| `max-of-by(f, l)` | Return the element of `l` that maximises `f`. Error if empty. Strict: each step's comparison is evaluated as it is reached, so a long list runs in constant stack |
| `max-map(f, l)` | Return maximum value of `f(x)` across elements of `l` |
| `max-of-or(d, l)` | Return max element in list `l`, or default `d` if empty |
| `min(l, r)` | Return min of `l` and `r` by `<` |
| `min-of(l)` | Return min element in list of numbers `l` - error if empty. Strict: each step's running minimum is evaluated as it is reached, so a long list runs in constant stack |
| `min-of-by(f, l)` | Return the element of `l` that minimises `f`. Error if empty. Strict: each step's comparison is evaluated as it is reached, so a long list runs in constant stack |
| `min-map(f, l)` | Return minimum value of `f(x)` across elements of `l` |
| `min-of-or(d, l)` | Return min element in list `l`, or default `d` if empty |

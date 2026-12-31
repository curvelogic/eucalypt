# Date, Time, and Random Numbers

<!-- description: ZDT literals, parsing/formatting dates, date arithmetic, the random stream, `{ :random ... }` blocks, and seeds -->

## Zoned Date-Time (ZDT) Values

Eucalypt has native support for date-time values through the ZDT
(Zoned Date-Time) type. ZDT values represent a point in time with
timezone information.

### ZDT Literals

Use the `t"..."` prefix to write date-time literals directly in
eucalypt source:

```eu
today: t"2024-03-15"
meeting: t"2024-03-15T14:30:00Z"
local: t"2024-03-15T14:30:00+01:00"
```

The `t"..."` syntax accepts ISO 8601 formats:

| Format | Example | Notes |
|--------|---------|-------|
| Date only | `t"2024-03-15"` | Midnight UTC |
| UTC | `t"2024-03-15T14:30:00Z"` | |
| With offset | `t"2024-03-15T14:30:00+05:00"` | |
| Fractional seconds | `t"2024-03-15T14:30:00.123Z"` | |

### Parsing and Formatting

The `cal` namespace provides functions for working with date-time
values:

```eu
# Parse from a string
d: cal.parse("2024-03-15T14:30:00Z")

# Format as ISO8601 (cal.format takes no format-string argument)
label: t"2024-03-15" cal.format  # => "2024-03-15T00:00:00+00:00"
```

`str.of` and [string interpolation](string-interpolation.md) write a
date-time in the same form.

### Date-Time Arithmetic

ZDT values support comparison operators:

```eu
before: t"2024-01-01" < t"2024-12-31"   # => true
same: t"2024-03-15" = t"2024-03-15"     # => true
```

### Sorting Date-Times

```eu
dates: [t"2024-12-25", t"2024-01-01", t"2024-07-04"]
sorted: dates sort-zdts
# => [t"2024-01-01", t"2024-07-04", t"2024-12-25"]
```

### YAML Timestamps

When importing YAML files, unquoted timestamp values are automatically
converted to ZDT values:

```yaml,file=dates.yaml
created: 2024-03-15
updated: 2024-03-15T14:30:00Z
```

Quote the value to keep it as a string: `created: "2024-03-15"`.

See [Import Formats](../reference/import-formats.md) for full details.

### Current Time

The `io.epoch-time` binding provides the current Unix epoch time in
seconds:

```eu
now: io.epoch-time
```

## Random Numbers

Eucalypt provides pseudo-random number generation via the `random`
namespace, which is a state [monad](monads.md) over a stream of
pseudo-random numbers.

### The random stream

A random stream is provided at startup as `io.random`. Each run
produces different values unless you supply a seed:

<!-- doctest file=example.eu
roll: random.int(6, io.random).value
-->
```sh
eu --seed 42 example.eu
```

### Single random values

For a single random value, pass `io.random` as the stream:

```eu
roll: random.int(6, io.random).value + 1
colour: random.choice(["red", "green", "blue"], io.random).value
```

Each operation returns a `{value, rest}` block — extract `.value`
to get the result. `rest` is a stream, which cannot be rendered, so
suppress a whole block that you give a name to.

### Multiple random values

When you need several random values, you must propagate the stream
from each call to the next. Reusing `io.random` would give the same
value each time:

```eu
# WRONG — both use the same stream, so d1 = d2
d1: random.int(6, io.random).value
d2: random.int(6, io.random).value

# RIGHT — thread the stream manually
` :suppress
r1: random.int(6, io.random)
` :suppress
r2: random.int(6, r1.rest)
total: r1.value + r2.value + 2
```

This manual threading is error-prone. The `random` monad does it for you.

### With the monad: automatic threading

A `{ :random ... }` monadic block threads the stream automatically:

```eu
triple: { :random
  d6: random.int(6)
  d20: random.int(20)
  d100: random.int(100)
}.[d6, d20, d100]

result: triple(io.random).value  # e.g. [3, 14, 57]
```

Each step receives the stream left over from the previous step —
no manual `.rest` threading needed. The return expression
(`.[d6, d20, d100]`) collects the results into a list.

The monadic block produces an *action* — a function that takes a
stream — so you run it by passing `io.random` and extracting
`.value`.

For common patterns, `sequence` and `map-m` are even more concise:

```eu
# Sequence a list of actions
two-dice: random.sequence[random.int(6), random.int(6)]
result: two-dice(io.random).value  # list of two rolls

# Map an action over a list of die sizes
dice: random.map-m(random.int, [4, 6, 8, 10, 20])
rolls: dice(io.random).value   # e.g. [2, 4, 1, 7, 15]
```

**Important:** always extract `.value` before rendering — the `.rest`
field is an infinite stream and will hang if you try to print it.

### Other operations

```eu
shuffled: random.shuffle(["a", "b", "c", "d"], io.random).value
picked: random.sample(3, range(1, 50), io.random).value
```

### Deterministic seeds

For reproducible output (useful in tests), pass `--seed` on the
command line or create a stream from a fixed seed:

```eu
rolls: random.map-m(random.int, [6, 6])(random.stream(42)).value  # => [1, 1]
```

### How the random monad works

Under the hood, `random.return` and `random.bind` are:

```eu
# return: wrap a pure value as a do-nothing action
random-ret(v, stream): { value: v, rest: stream }

# bind: run m, pass result to f, run f's action with remaining stream
random-bind(m, f, stream): {
  r: m(stream)
  run: f(r.value)(r.rest)
  value: run.value
  rest: run.rest
}
```

`random-bind(m, f)` is a 3-arg function; calling it with only two
arguments returns an action (function of `stream`). This is the curried
partial application pattern used throughout eucalypt.

### Random combinators reference

| Function | Description |
|----------|-------------|
| `random.bind(m, f)` | State monad bind |
| `random.return(v)` | State monad return |
| `random.run(action, stream)` | Run action on stream; returns value/rest block |
| `random.eval(action, stream)` | Run action, return only the value |
| `random.exec(action, stream)` | **Deprecated** — use `random.run(action, stream).rest`. Run action, return only the remaining stream |
| `random.float` | Action: random float in [0,1) |
| `random.int(n)` | Action: random integer in [0,n) |
| `random.choice(list)` | Action: random element from list |
| `random.shuffle(list)` | Action: shuffled copy of list |
| `random.sample(n, list)` | Action: n elements sampled without replacement |

Derived combinators (`map`, `then`, `join`, `sequence`, `map-m`,
`filter-m`) are also available — see
[Random Numbers reference](../reference/prelude/random.md).

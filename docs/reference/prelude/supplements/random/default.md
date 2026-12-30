## Usage Pattern

The `random` namespace is a state monad. A random stream is provided
at startup as `io.random`. Each operation takes a stream and returns
a `{value, rest}` block:

```eu
` :suppress
result: random.int(6, io.random)

die-roll: result.value    # a number from 0 to 5
```

For multiple random values, propagate `.rest` into the next call — or
use the random monad to handle threading automatically:

```eu
# Monadic block — no manual threading
dice: { :random
  a: random.int(6)
  b: random.int(6)
}.[a + b + 2]

result: dice(io.random).value
```

`random.sequence` and `random.map-m` also handle threading:

```eu
two-dice: random.sequence([random.int(6), random.int(6)], io.random).value
```

## Shuffling and Sampling

```eu
deck: range(1, 53)
hand: random.shuffle(deck, io.random).value take(5)
```

```eu
colours: ["red", "green", "blue", "yellow", "purple"]
two-colours: random.sample(2, colours, io.random).value
```

## Deterministic Seeds

For reproducible output (useful in tests), use `--seed` on the
command line or create a stream from a fixed seed:

<!-- doctest file=my-template.eu
roll: random.int(6, io.random).value
-->
```sh
eu --seed 42 my-template.eu
```

```eu
` :suppress
stream: random.stream(12345)
random.int(100, stream).value  # => 44
```

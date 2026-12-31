# Testing with Eucalypt

<!-- description: Built-in test runner, simple tests, test files, test formats, custom validators, and debug tracing -->

Eucalypt has a built-in test runner which can be used to run tests
embedded in eucalypt files.

Test mode is invoked by the `eu test` subcommand and:

- analyses the file to build a test plan consisting of a list of test
  targets and validations to run
- executes the test plan and generates an *evidence* file
- applies validations against the evidence to generate a results file
- outputs results and generates an HTML report

## Simple tests

By default eucalypt searches for targets whose names begin with `test`
(conventionally `test-…`, though `test` and `tests` qualify too) and
runs each to render a `yaml` output. The result is parsed read back in
and eucalypt checks for the presence of a `RESULT` key. If it finds it
and the value is `PASS`, the test passes. Anything else is considered
a fail.

```eu
my-add(x, y): x + y

` { target: :test-add }
test: {
  RESULT: (2 + 2 = 4) then(:PASS, :FAIL)
}
```

Several test targets can be embedded in one file. Each is run as a
separate test.

`eu test` takes files and directories. A file reached more than once is
tested once; a symbolic link is tested as the file it links to, from
that file's directory. A format prefix (`yaml@settings.conf`) is kept
for the run and the validation, and naming one file in two formats tests
it in each.

The tester runs a file's `test…` and `bench-` targets, its `main`
target, and any target that names validators with `verify`. Any other
target is not run. So that its checks are not skipped silently,
`eu test` fails a file that declares such a target when the target's
body binds `RESULT` or uses an inline assertion (`//=`, `//=>`, `//!`,
`//=!`, `//=?`, `//=?>`): name it `test-…` or give it `verify`. The failure
shows in the console, the exit code and the HTML report. This applies
to a target nested inside one that runs too: its `RESULT` is rendered
as part of the outer target's output, but does not decide the outer
verdict. The check reads the target's own body, so checks reached
only through a reference to another declaration are not seen, and nor
is a target that relies on every value being `true` with no `RESULT`
(any block of booleans would look like one).

## How the default verdict is computed

Each test target is rendered to output, and that output is parsed back
into eucalypt data as `result`. An *expectation function* maps the
evidence to `:PASS` or `:FAIL`. Unless a target names its own validator
(see [Custom validators](#custom-validators)), the built-in
`default-expectation` in `lib/test.eu` is used, and it derives the
verdict from `result` as follows:

- if `result` is a block containing a `RESULT` key, the verdict is that
  key's value — `true` gives `:PASS`, `false` gives `:FAIL`, and any
  other value is used as the verdict directly;
- otherwise, if `result` is a block, it passes when every value in the
  block is `true` and there is at least one: a target with no checks
  fails;
- otherwise `result` is treated as a bare boolean, passing on `true`.

Because the `RESULT` key takes precedence, a target that defines
`RESULT` is judged solely on that value; its other bindings reach the
verdict only through whatever computes `RESULT`. Computing `RESULT`
from the checks keeps every check in the verdict: gather them into a list
and finish with `all-true? then(:PASS, :FAIL)`.

```eu
` { target: :test-sums }
sums: {
  checks: [1 + 1 = 2, ([1, 2, 3] sum) = 6]
  RESULT: checks all-true? then(:PASS, :FAIL)
}
```

Regardless of `RESULT`, `default-expectation` also fails the target if
`stderr` contains an `EXPECT FAILED` diagnostic (see
[Inline assertions](#inline-assertions) below) — a target can no longer
mask a genuinely failing `//=`/`//!`/`//=!`/`//=>`/`//=?`/`//=?>` assertion
behind a `RESULT` that doesn't account for it, such as a hardcoded
`RESULT: :PASS`. Tests that deliberately construct assertions expected
to fail, to verify the assertion mechanism itself reports failure
correctly, should use `unguarded-expectation` instead (a target-level
`verify: ["unguarded-expectation"]`).

## Inline assertions

An expression can carry an inline expected value with the `//=>`
operator:

```eu
total: [1, 2, 3] sum //=> 6
```

`//=>` is a pass-through assertion: when it holds, the expression keeps
its value and so composes inside larger expressions. When it does not
hold, eucalypt emits an `EXPECT FAILED` diagnostic to `stderr`; in test
mode the expression then evaluates to `false` and execution continues
(outside test mode an assertion error is raised instead). Like any
binding, an inline assertion reaches a target's verdict only through
the `result` the expectation function sees — for instance by feeding
its value into `RESULT`, or via the all-values-true inference when no
`RESULT` key is present — and, independently of `result`, through
`default-expectation`'s `stderr` gate described above.

Because a failing `//=>` returns `false` in test mode regardless of
whether the *expected* value was `true` or `false`, an assertion that
expects `false` cannot be told apart from a passing one by its return
value alone: `x //=> false` evaluates to `false` both when `x` really
is `false` (pass) and when `x` mismatches (fail). Hand-computing a
`RESULT` with `all-true?` over such bindings therefore cannot
distinguish pass from fail for expecting-`false` assertions. Use the
raw predicate result instead (with `not()` where you want to assert
absence), rather than folding a `//=>`-wrapped expecting-`false` value
into the aggregate.

[Operators](operators.md#the-assertion-operators) describes `//=>` beside
the other assertion operators, `//=` and `//!`.

## Expecting an error

`//=!` holds when the expression on its left raises an error. The string on
its right must appear in the error message; `""` accepts any error:

```eu
xs: [1, 2, 3]

` { target: :test-nth }
nth-errors: {
  past-end: xs nth(9) //=! "out of range"
  negative: xs nth(-1) //=! "start at 0"
  in-range: xs nth(0) //= 1
}
```

The error does not stop the target, so one target can check several. When the
expression has a value, or raises some other error, the check fails as the
other assertions do: it reports `EXPECT FAILED` with what it found, and gives
`false` in test mode or stops the run otherwise.

- The expression is evaluated in full, so an error inside a list or block
  counts: `[1, panic("no")] //=! "no"` holds. An infinite list never
  finishes.
- Running out of memory, an interrupt and a fault in `eu` itself are never
  the error expected: they stop the run.
- The text is matched against the message as `eu` prints it. It starts with
  `panic: ` only for a call to `panic` in your own code.
- `//=!` can be nested about 10,000 deep, as when a function that uses it
  calls itself on the left of it. Some built-in functions that evaluate their
  arguments count towards that too. Any deeper is an error that stops the run.
- Another assertion on the left, such as `(1 //= 2) //=! ""`, raises an error
  only outside test mode. In test mode it gives `false`, so the check fails,
  and it is still reported if it fails itself.
- A mistake found before the program runs, such as an unknown name, still
  stops the file.
- An IO action is not performed, so the error it would raise is not seen.
  To test for that, or for the exit code and the whole of what `eu` prints,
  use a validator that reads `exit` (see
  [Custom validators](#custom-validators)).

## Test files

If your intention is not to embed tests in a eucalypt file but instead
to write a test as a single file, then you can omit the test targets.
Eucalypt will use a `main` target or run the entire file as usual and
then validate the result (looking for a `RESULT` key, by default).

## Running several files

`eu test` accepts any number of files and directories and tests every
one, in the order given. A directory contributes each test file in it,
in name order; with no arguments the current directory is tested.

<!-- doctest file=parsing.eu
` { target: :test } t: { RESULT: :PASS }
-->
<!-- doctest file=solver.eu
` { target: :test } t: { RESULT: :PASS }
-->
<!-- doctest file=tests/more.eu
` { target: :test } t: { RESULT: :PASS }
-->
```sh
eu test parsing.eu solver.eu tests/
```

Each file is analysed and run on its own, as if tested alone, but the
run is one suite: one report covers every test, and `eu test` exits
non-zero if any test in any file fails. If the inputs contain no test
files at all, `eu test` reports an error and exits non-zero.
A file reached more than once — named twice, or named and also inside
a directory given — is tested once, at its first position.

Paths are looked up in the current directory first and then in each
`-L` directory in turn, so `eu test -L tests solver.eu` finds
`tests/solver.eu`.

### Where results go

Each test writes its working files (`<file>.evidence.yaml` and
`<file>.report.yaml`, named from the test file's full name, so `x.eu`
and `x.yaml` do not collide) to `.result/<run id>/` beside the test
file. The combined `results.yaml` and the HTML `report.html` go in the
same directory when every test file is in one directory; when they
span several, they go in `.result/<run id>/` under the current
directory. `-o PATH` writes the HTML report to `PATH` instead; the
combined `results.yaml` stays where it would otherwise be.

## Other formats

In test mode, eucalypt processes the test subject to generate output
and then parses that back to validate the result. This is to provide
for validation of the rendered text and the parsing machinery.

By default YAML is generated and parsed back for each test target in
the file but other formats can be selected in header metadata.

```eu
{
  test-targets: [:yaml, :json]
}

` { target: :test-add }
add: {
  RESULT: (2 + 2 = 4) then(:PASS, :FAIL)
}

` { target: :test-sub }
sub: {
  RESULT: (2 - 2 = 0) then(:PASS, :FAIL)
}
```

Running this file using `eu test` will result in four tests being run,
two formats for each of the two targets.

Using the default validator, for all formats for which eucalypt
provides import and export capability, it shouldn't make any
difference which format is used. However, custom validators provide
the ability to check the precise text that is rendered.

## Custom validators

When a test runs, the execution generates an evidence block which has
the following keys:

- `exit` the exit code (0 on success) of the eucalypt execution
- `stdout` text as a list of strings
- `stderr` text as a list of strings
- `result` (the stdout parsed back)
- `stats` some statistics from the run

A target that stops with an error fails, even if its validator passes
the evidence, unless the validator reads `exit`. So a test of a whole run
that expects or allows an error must say so (to expect one from an
expression, use [`//=!`](#expecting-an-error)):

<!-- notest: `eu test` runs this; `eu` stops with the error it expects -->
```eu,notest
` "the run fails with the right message"
rejected(context):
  ((context.exit ≠ 0) ∧ (context.stderr any(str.contains?("bad number format"))))
    then(:PASS, :FAIL)

` { target: :test-hex verify: [:rejected] }
hex: "0x1f" num
```

## Debug Tracing

Use `▶` (U+25B6) to print any value to stderr and return it transparently:

<!-- doctest setup
x: 1
y: 2
data: [1, 2]
f(n): n + 1
-->
```eu
# Print y inline, and return it unchanged
x + ▶y  # => 3

# Print x, not the sum: write ▶(x + y) for that
▶x + y  # => 3

# Print the function `head` in a pipeline
data map(f) ▶head  # => 2
```

For labelled output or pipeline use, prefer `dbg`:

<!-- doctest setup
value: 42
-->
```eu
value dbg{}                   # prints: ▶ <repr>
value dbg{label: "here"}      # prints: ▶ here: <repr>
```

Both `▶` and `dbg` return the value unchanged, so they can be inserted
anywhere without affecting the result.

`▶` is intentionally prominent — the Unicode triangle is hard to overlook
in a code review.

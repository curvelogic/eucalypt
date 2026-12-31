# Error Messages Guide

<!-- description: How to read a diagnostic, the common errors with their causes and fixes, and error output as JSON -->

This page explains how to read the diagnostics eucalypt prints when
something goes wrong — their layout, the main categories you will meet,
the difference between warnings and errors, and how to interpret stack
traces and source locations.

All the transcripts below were produced by running small broken programs
against the `eu` binary. They are shown without terminal colour; in a
real terminal the severity word and the underlines are colourised.

## Anatomy of a diagnostic

Eucalypt renders diagnostics in the `codespan` style — the same style
used by `rustc`. Some diagnostics carry a stable code (e.g.
`error[EU-EVAL-TYPE]`); see [Error Codes](error-codes.md) for the
catalogue. A diagnostic without a code is still identified by its
**message**, and the location is shown by pointing at the offending
source span.

A typical diagnostic has four parts:

<!-- doctest file=example.eu
total: subtotal + tax
-->
```console,fails
$ eu example.eu
error: unresolved variable 'subtotal'
  ┌─ example.eu:1:8
  │
1 │ total: subtotal + tax
  │        ^^^^^^^^
  │
  = check that the variable is defined and in scope
```

1. **Severity and message** — the first line. `error:` (evaluation cannot
   proceed) or `warning:` (advisory; see below).
2. **The source pointer** — `┌─ file:line:column` names where the problem
   is.
3. **The primary label** — the `^^^^^^^^` underline marks the exact span
   the message is about. Some diagnostics add *secondary* labels (further
   underlines with their own text) to relate two spans, for example the
   annotation and the value it disagrees with.
4. **Notes and help** — the `=` lines carry advice: what the problem
   usually means and how to fix it. Some errors also print `help:` lines
   immediately under the message.

When an error originates inside an intrinsic or a piece of code with no
usable source span, the pointer may be omitted and replaced by an `in
<name>` note instead.

## Warnings versus errors, and `--strict`

Type checking runs on **every** `eu` invocation, but its findings are
**warnings**: they print to stderr and do **not** stop evaluation or
change the exit code. Everything else here — parse failures, unresolved
variables, runtime faults — are **errors**: they stop evaluation and set a
non-zero exit code.

A type warning that does not correspond to a real runtime fault leaves the
program running normally:

<!-- doctest file=example.eu
` { type: s"number" }
first-score: [10, 20, 30] nth(0)
-->
```console
$ eu example.eu
warning: expression type does not match annotation
  ┌─ example.eu:2:1
  │
2 │ first-score: [10, 20, 30] nth(0)
  │ ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ expected number, found number!

---
first-score: 10
```

The warning went to stderr; the result (`first-score: 10`) still went to
stdout and the exit code was `0`.

Pass `--strict` to promote type warnings to errors and abort:

| Command | Behaviour | Exit |
|---|---|---|
| `eu file.eu` | evaluate; type issues are warnings only | `0` |
| `eu check file.eu` | type-check only, report warnings, do not evaluate | `0`, or `1` if a file could not be checked |
| `eu check file.eu --strict` | type-check only; any warning is an error | `1` |
| `eu file.eu --strict` | abort before evaluation if there are type warnings | `1` |
| `eu file.eu --suppress-type-warnings` | evaluate, showing no type warnings (with `--strict`, their number, and exit `1`) | `0` |

`--type-check` is a deprecated no-op kept for backwards compatibility —
the checker already runs whether or not it is passed. See
[Type Checking](../guide/type-checking.md) for an introduction to the
checker, and the [Type Checking Reference](type-checking.md) for the rest.

## Error categories

Errors surface at different stages of the pipeline (parse → desugar →
cook → verify → type-check → evaluate). The stage rarely matters to a
user, but the *category* of message does.

### Parse errors

Raised when the source text is not well-formed — an unclosed delimiter,
a stray token, a malformed declaration head. The pointer shows where the
parser gave up; for an unterminated bracket the span often spills onto the
following line, because that is where the missing close-delimiter was
expected:

<!-- doctest file=example.eu
greeting: { name: "Alice"
-->
```console,fails
$ eu example.eu
error: unterminated block (missing '}')
  ┌─ example.eu:1:11
  │
1 │   greeting: { name: "Alice"
  │ ╭───────────^
2 │ │
  │ ╰^
```

An expression may nest at most 10,000 levels deep, counting brackets, and
counting each operator in a chain without parentheses (`1 + 1 + …`) as a
level, and what is inside the innermost of them as one more. Each step of a
monadic block is nested inside the one before and counts as two, so a block
may have a little under 5,000, and the steps of blocks inside each other add
up. Deeper than that is `expression nested too deeply`, pointing at the
bracket, operator, operand or declaration where the limit is passed, or at
the start of an expression that is only just too deep. An imported data file
has the same limit: past it the error is `nested too deeply` or `expression
nested too deeply`, pointing into the file where it can. So does text given to
`parse-as`. Generated source is the usual cause: put the values in a list, or in a
data file, and fold over them instead. The limits here are those of `eu`;
[in the browser](../guide/wasm.md#nesting-limits) they are lower.

A type may nest at most 1,000 levels deep. Each list, tuple, record, arrow,
`?`, `forall` and argument of a type constructor is a level; brackets that
only group are not, though a type with thousands of them, one inside another,
is refused too. Deeper than that is `invalid type annotation: … type
nested too deeply`: a warning on a `type:` annotation or a `types:` alias,
which is then ignored, and an error on an `s"…"` type string. A type may
reach 2,000 levels once its aliases are expanded: past that the same
warning or error adds `once its aliases are expanded`, and an `s"…"` type
fails when evaluated. It may also have at most 100,000 parts once expanded,
since aliases that each name the next one twice double it at every step; past
that the message is `type too large`.

### Binding errors (unresolved and self-referential names)

Once the syntax is valid, eucalypt resolves every name to a binding. A
name with no binding in scope is the single most common error:

<!-- doctest file=example.eu
total: subtotal + tax
-->
```console,fails
$ eu example.eu
error: unresolved variable 'subtotal'
  ┌─ example.eu:1:8
  │
1 │ total: subtotal + tax
  │        ^^^^^^^^
  │
  = check that the variable is defined and in scope
```

This is also what you get for an **operator** that is not defined:
operators are ordinary names in eucalypt, so an unknown operator such as
`<?>` reports as `unresolved variable '<?>'`.

A binding whose right-hand side refers to itself (rather than to an outer
value of the same name — a frequent surprise, since a block key shadows any
outer binding of that name) is caught before it can diverge:

<!-- doctest file=example.eu
loop: loop
-->
```console,fails
$ eu example.eu
error: binding 'loop' refers to itself — this will always diverge
  ┌─ example.eu:1:7
  │
1 │ loop: loop
  │       ^^^^
  │
  = the binding `loop: loop` (or `loop: loop(…)`) always loops
  = if you want a lazy fixpoint, put the self-reference in argument position: e.g. `ones: cons(1, ones)`
```

Declarations use `:` , not `=`; the assignment form is caught with a
targeted hint:

<!-- doctest file=example.eu
total = 3
-->
```console,fails
$ eu example.eu
error: assignment-style syntax: 'total = ...' is not a valid eucalypt declaration
  ┌─ example.eu:1:7
  │
1 │ total = 3
  │       ^
  │
  = eucalypt uses ':' for declarations, not '='; write 'total: <value>' instead of 'total = <value>'
```

The hint appears when the name is not defined. `count = 3` at the top of a
file is a warning instead, because `count` is a prelude function and the
comparison is legal: it is read as the file's metadata.

<!-- doctest file=example.eu
count = 3
-->
```console
$ eu example.eu
warning: the expression at the start of this file is taken as metadata, not as content
  ┌─ example.eu:1:1
  │
1 │ count = 3
  │ ^^^^^^^^^
  │
  = '=' compares; to declare 'count', write 'count: …'
  = this file has no declarations, so its value is {}; to give it content, name the value, as in 'result: …'

---
{}
```

### Type warnings

The type checker reports mismatches as warnings. A mismatch at a call site
names the function and points at the offending argument:

```eu,warns,file=example.eu
` { type: s"number -> string" }
describe(n): "value: {n}"
result: describe("hello")
```

```console
$ eu example.eu
warning: type mismatch calling 'describe'
  ┌─ example.eu:3:18
  │
3 │ result: describe("hello")
  │                  ^^^^^^^ expected number, found "hello"

---
result: "value: hello"
```

The warning is advisory: it went to stderr, the program still evaluated,
and the exit code was `0`. Under `--strict` this same finding becomes an
error and exits `1`. See [Type Checking](../guide/type-checking.md) for
what the checker does and does not catch.

### Execution errors

Raised while the program runs — applying a non-function, indexing past the
end of a list, taking the `head` of an empty list, an explicit `panic`, a
failed `requires:` constraint, and so on. These carry help text and,
importantly, a **`while evaluating (outermost first):`** note:

<!-- doctest file=example.eu
x: 1
f(n): n + 0
result: x f(1) + 1
-->
```console,fails
$ eu example.eu
error: tried to call the number 2 as a function
  help: only functions and blocks can be called with arguments
  ┌─ example.eu:3:16
  │
3 │ result: x f(1) + 1
  │                ^
  │
  = note: 'x f(1) + 1' was read as 'x (f(1) + 1)'; parenthesise the pipeline: '(x f(1)) + 1'
  = note: the value called here is the result of '+'
  = while evaluating (outermost first):
    - result at example.eu:3:16
```

The note states which operator's result was called. Behind it is a
precedence trap: catenation binds more loosely than `+`, so `x f(1) + 1`
calls the number `f(1) + 1` with `x`. Notes that guess at a cause are
shown only when the source gives evidence for them, read through the
eucalypt lexer. See [Syntax Gotchas](../appendices/syntax-gotchas.md) for
the precedence traps behind these messages.

## Reading "while evaluating" traces and source locations

When an error is raised deep inside a chain of calls, the diagnostic's
primary pointer shows **where the fault occurred**, and the
`while evaluating (outermost first):` note shows **how execution got
there**. It is not literally the call stack: it is curated (library
plumbing dropped, recursion collapsed), its entries mix declarations and
named combinator boundaries, and laziness means the order need not match
the call nesting you wrote — see [Error Traces](cli.md#error-traces) for
the full explanation and `--debug-trace` for the raw form. Consider:

```eu,fails,file=example.eu
first-elem(xs): xs head
process(xs): first-elem(xs)
main: process([])
```

Running it:

```text
error: head of empty list
  ┌─ example.eu:2:14
  │
2 │ process(xs): first-elem(xs)
  │              ^^^^^^^^^^^^^^
  │
  = guard against empty lists with 'nil?', e.g. 'if(xs nil?, default, xs head)'
  = 'head' and 'tail' are only defined on non-empty lists
  = while evaluating (outermost first):
    - main at example.eu:3:7
    - process at example.eu:2:14
```

The pointer lands on the call that was given the empty list, and the trace
runs from `main`, which started the chain, to `process`. `first-elem` is not
in it, because a helper as short as that is inlined into its caller. Each
trace entry is `function at file:line:column` for a
user-file frame, or `function (library-name)` — no coordinate — for a
frame resolving into bundled library source such as the prelude, since
that coordinate is not something you can act on. Note that the trace
reflects the *evaluated* call structure: because eucalypt is lazy and
inlines aggressively, tail calls and fully-inlined helpers may not each
appear as a separate frame, so a trace can be shorter than the source call
chain suggests.

### How wide the underline is

The primary label underlines the whole of the expression the message is
about. For a call that means the callee *and* its arguments — an
under-applied call underlines all of it, because the incomplete call, not
the function's name, is the thing that went wrong:

<!-- doctest file=example.eu
xs: [1, 2]
n: xs foldl(+, 0) + 1
-->
```console,fails
$ eu example.eu
warning: type mismatch calling '+': no matching overload
  ┌─ example.eu:2:7
  │
2 │ n: xs foldl(+, 0) + 1
  │       ^^^^^^^^^^^ expected number | array, found [a] → number

error[EU-EVAL-TYPE]: type mismatch: expected number, found a function
  ┌─ example.eu:2:7
  │
2 │ n: xs foldl(+, 0) + 1
  │       ^^^^^^^^^^^ - called from here
  │
  = note: 'xs foldl(+, 0) + 1' was read as 'xs (foldl(+, 0) + 1)'; parenthesise the pipeline: '(xs foldl(+, 0)) + 1'
  = a function value cannot be used directly here; it must first be called with all of its remaining arguments
  = while evaluating (outermost first):
    - n at example.eu:2:19
```

The extent follows the *parse*, not the layout: `a.b(x)` underlines from
`a`, `f(a)(b)` underlines both argument tuples, and a call spread over
several lines underlines from its callee to its closing parenthesis.

An error about the callee itself still underlines only the callee. A
missing key in `text str.gsub("o", "0")`, for instance, is about `str`
not having a `gsub` key, so `str` alone is underlined even though the
enclosing call is wider.

### Getting more location detail

Source spans are threaded through the pipeline as *source-map ids*
(`Smid`s). Occasionally an error's own span is synthetic (it came from an
intrinsic), and the renderer falls back to the nearest enclosing span with
a real file location. If you are debugging a diagnostic that points at a
surprising place, set `EU_ERROR_TRACE_DUMP=1` to dump the full environment
and stack traces with their `Smid` details to stderr, which shows every
source location available at the point of failure.

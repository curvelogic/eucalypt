# Embed Format Reference

The embed system allows core and STG expressions to be represented as
tagged lists within eucalypt syntax. This enables testing, debugging,
and programmatic construction of compiler intermediate representations.

## Overview

Embedding works in two directions:

- **Embed** (`Embed` trait, `src/core/export/embed.rs`): converts a core
  expression into tagged lists. `eu dump <phase> --embed` prints them as a
  parse-embed block. The dump holds the prelude, so it can be run by
  itself, with or without `-Q`. The prelude is compiled from source for this,
  as with `--source-prelude`. Syntax trees and STG are not supported yet
- **Disembed** (parse-embed): reads tagged list structures from
  eucalypt source and reconstructs core expressions

## Parse-Embed Blocks

A parse-embed block is a eucalypt declaration block with a `parse-embed`
metadata key indicating the target representation:

```eu
{ parse-embed: :CORE }

` { embedding: :core }
CORE: [:c-app, [:c-bif, :HEAD], [[:c-list, [:c-lit, 42], [:c-lit, 43]]]]
```

```yaml
42
```

The `parse-embed` metadata value determines the interpreter:
- `:CORE` — interpreted as core expressions
- `:STG` — interpreted as STG expressions (future)

## Core Embedding Tags

All core embedding tags use the `c-` prefix. The items of a list are separated
by commas, which the tables here leave out.

### Variables and Names

| Tag | Format | Description |
|-----|--------|-------------|
| `c-var` | `[:c-var "name"]` | Variable reference (resolved against enclosing scope) |
| `c-name` | `[:c-name "identifier"]` | Unresolved name (for lookup) |

### Literals and Intrinsics

| Tag | Format | Description |
|-----|--------|-------------|
| `c-lit` | `[:c-lit value]` | Primitive value (string, symbol, number, boolean, null, type) |
| `c-type` | `[:c-type "text"]` | Type whose text no `s"…"` literal can hold here |
| `c-bif` | `[:c-bif :NAME]` | Built-in function reference |

Literal values are represented directly:
- Strings: `"hello"`, or a c-string such as `c"a\n\{b\}"` if the text needs
  escapes or has a brace, which would make a plain string a pattern
- Symbols: `:foo`
- Numbers: `42`, `3.14`
- Booleans: `true`, `false`
- Null: `null`
- Types: `s"number → string"`. A type that contains a `"`, or `_` for a type to
  infer, is written as a string instead: `[:c-type "number → _"]`

Names and lookup keys are strings, and may be c-strings too.

### Compound Expressions

| Tag | Format | Description |
|-----|--------|-------------|
| `c-list` | `[:c-list item1 item2 ...]` | List construction |
| `c-block` | `[:c-block {key: val, ...}]` | Block/object construction |
| `c-args` | `[:c-args arg1 arg2 ...]` | Function argument tuple |
| `c-soup` | `[:c-soup item1 item2 ...]` | Operator soup (unresolved precedence) |
| `c-bracket-soup` | `[:c-bracket-soup item1 item2 ...]` | Operator soup inside idiot brackets, collected as a list |

Keys are quoted where they need to be, as in `{'a b': [:c-lit 1]}`. A quoted
name cannot hold a `'`, so a block with such a key is a list of pairs:
`[:c-block [["it's", [:c-lit 1]]]]`.

### Binding and Abstraction

| Tag | Format | Description |
|-----|--------|-------------|
| `c-let` | `[:c-let {x: binding, ...} body]` | Let bindings (recursive) |
| `c-lam` | `[:c-lam ["p1" "p2"] body]` | Lambda function |
| `c-app` | `[:c-app func [arg1 arg2]]` | Function application |

A last item may say what kind of let or lambda it is:

- `c-let`: `:block` for the let that a block declaration makes,
  `:destructure-block` or `:destructure-list` for one made from a parameter
  pattern, `:unit-scope` for a copy of an earlier unit's.
- `c-lam`: `:inline` for a lambda marked for inlining.

Variables are written by name. Where a name would hide another that is in
use, its binder is written with a number after it, as in `x-2`.

### What Cannot Be Written

`eu dump <phase> --embed` stops with an error that gives the reason, and writes
nothing, if the core:

- reads a stream import (`jsonl-stream@` and the like), which is a file that the
  running `eu` has open
- is nested so deeply that the parser would refuse its text

Two things differ from the other forms of a dump. After pruning, a type that
names another (`s"Shape"`) is written in full, as the definition may be gone.
The types of the prelude's operators are left out, as cooking ignores them.

### Metadata and Lookup

| Tag | Format | Description |
|-----|--------|-------------|
| `c-meta` | `[:c-meta expr metadata]` | Metadata annotation |
| `c-lookup` | `[:c-lookup obj "key"]` | Property lookup |
| `c-lookup` | `[:c-lookup obj "key" fallback]` | Lookup with fallback |

A dynamic lookup such as `block.(x + y)` looks up each name in the block, with
the variable of that name as the fallback. So a fallback, unlike any other
expression, may be a `c-var` that nothing binds; it matters only if the lookup
fails.

### Operators

| Tag | Format | Description |
|-----|--------|-------------|
| `c-op` | `[:c-op :fixity precedence expr]` | Operator with fixity info |

Fixity values: `:nullary`, `:unary-prefix`, `:unary-postfix`, `:infix-left`,
`:infix-right`

### Anaphora

| Tag | Format | Description |
|-----|--------|-------------|
| `c-bk-ana` | `[:c-bk-ana "•0"]` | Block anaphor |
| `c-ex-ana` | `[:c-ex-ana "_0"]` | Expression anaphor |

The string is the anaphor as written (`"_"`, `"_0"`, `"•"`), or `"left"` or
`"right"` for one that a section implies.

### Error Markers

| Tag | Format | Description |
|-----|--------|-------------|
| `e-unresolved` | `[:e-unresolved "name"]` | Unresolved variable |
| `e-redeclaration` | `[:e-redeclaration "name"]` | Redeclared variable |
| `e-eliminated` | `[:e-eliminated]` | Eliminated code marker |
| `e-pseudodot` | `[:e-pseudodot]` | Pseudo dot operator |
| `e-pseudocall` | `[:e-pseudocall]` | Pseudo call operator |
| `e-pseudocat` | `[:e-pseudocat]` | Pseudo concatenation |

## STG Embedding Tags

All STG embedding tags use the `s-` prefix.

### Atoms and References

| Tag | Format | Description |
|-----|--------|-------------|
| `s-atom` | `[:s-atom ref]` | Single reference or value |

References are represented as:
- Local: `"L0"`, `"L1"`, etc. (index into local environment)
- Global: `"G0"`, `"G1"`, etc. (index into global environment)
- Native values: strings, symbols, numbers directly

### Evaluation

| Tag | Format | Description |
|-----|--------|-------------|
| `s-case` | `[:s-case scrutinee [[tag body]...] fallback]` | Case expression |
| `s-cons` | `[:s-cons tag ref1 ref2 ...]` | Data constructor |
| `s-app` | `[:s-app callable ref1 ref2 ...]` | Function application |
| `s-bif` | `[:s-bif :NAME ref1 ref2 ...]` | Saturated intrinsic call |

### Bindings

| Tag | Format | Description |
|-----|--------|-------------|
| `s-let` | `[:s-let [binding1 ...] body]` | Let bindings |
| `s-letrec` | `[:s-letrec [binding1 ...] body]` | Recursive let bindings |

### Lambda Forms

| Tag | Format | Description |
|-----|--------|-------------|
| `s-lambda` | `[:s-lambda bound body]` | Lambda (bound = arity) |
| `s-thunk` | `[:s-thunk body]` | Thunk (updateable) |
| `s-value` | `[:s-value body]` | Value (no update needed) |

### Annotations and Metadata

| Tag | Format | Description |
|-----|--------|-------------|
| `s-ann` | `[:s-ann smid body]` | Source annotation |
| `s-meta` | `[:s-meta meta-ref body-ref]` | Metadata wrapper |
| `s-demeta` | `[:s-demeta scrutinee handler or-else]` | Metadata destructuring |
| `s-hole` | `[:s-hole]` | Black hole (uninitialised) |

## Scoping Rules

### Core Embed Scoping

Variables in `c-var` are resolved against the enclosing eucalypt scope.
This allows embedded core to reference variables defined in surrounding
eucalypt code:

```eu
x: [42, 43]

result: {
  { parse-embed: :CORE }

  ` { embedding: :core }
  CORE: [:c-app, [:c-bif, :HEAD], [[:c-var, "x"]]]
}
```

```yaml
x:
  - 42
  - 43
result: 42
```

The `c-var "x"` reference will be resolved to the `x` binding in the
enclosing scope.

For `c-let` and `c-lam`, the bound variable names are added to the
scope for the duration of their body:

```eu
{ parse-embed: :CORE }

` { embedding: :core }
CORE: [:c-let, {y: [:c-lit, 10]}, [:c-var, "y"]]
```

```yaml
10
```

### STG Embed Scoping

STG uses de Bruijn-style indices rather than names. Local references
(`L0`, `L1`, etc.) refer to positions in the current environment
frame. Global references (`G0`, `G1`, etc.) refer to the global
environment (runtime intrinsic wrappers).

## Stability

The embed format is stable by convention. Changes to tag names, argument
order, or representation structure should be documented here and made
deliberately with backward compatibility in mind.

Tests hold the core format to its round trip, not to its exact text. A property
test embeds arbitrary core and reads it back (`src/core/export/embed.rs`), and
`tests/written_forms_test.rs` runs the dumps of a whole program. A renamed tag
that is written and read alike would pass both, so check a change against this
page.

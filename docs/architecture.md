# Eucalypt Architecture

<!-- description: How eucalypt is built: the steps from source text to output, and where each is in the source -->

This page describes how eucalypt is built: what happens to a program between
its source text and its output, and where in the source each step is. It is for
people who want to work on eucalypt, or who are curious.

## Overview

Eucalypt is a compiler and a virtual machine in one Rust program. It reads
source and data files, translates them all to one *core* language, compiles
that to bytecode, and runs the bytecode, which writes the output as it goes.
Nothing is written to disk between the steps: each run compiles the program
again, except for the prelude, which is compiled when `eu` is built.

```text
 .eu files            YAML, JSON, TOML, EDN, XML, CSV, text
     │                                │
     ▼                                │
   parse          src/syntax/         │ src/import/
     │                                │
     ▼                                ▼
  desugar ◄───────────────────────────┘
     │            src/core/desugar/
     ▼
  merge inputs    src/driver/
     │
     ▼
  cook            src/core/cook/
     │
     ├──────────► type check          src/core/typecheck/
     │              (warnings only)
     ▼
  hoist, prune, verify, inline        src/core/
     │
     ▼
  analyse demand, compile to STG      src/core/analyse_demand.rs,
     │                                src/eval/stg/
     ▼
  encode as bytecode, pre-decode      src/eval/bytecode/
     │
     ▼
  run ◄─────────► garbage collector   src/eval/memory/
     │
     ▼
  YAML, JSON, TOML, EDN, HTML, text   src/export/
```

The language server, `eu check`, `eu fmt`, `eu doc` and the browser build each
use part of the same pipeline: see [Other ways in](#other-ways-in).

`eu dump` prints the program after a step: see
[Dump Commands](https://github.com/curvelogic/eucalypt/blob/master/docs/development/debugging.md#dump-commands)
for its phases, or run `eu dump --help`.

### Where things are

| Directory | Holds |
|-----------|-------|
| `src/bin/eu.rs` | The entry point of the command line |
| `src/driver/` | Options, loading, running a program, the test runner, `eu check`, `eu doc` |
| `src/driver/lsp/` | The language server |
| `src/syntax/rowan/` | The lexer, the parser, the syntax tree and the formatter |
| `src/import/` | Readers for data formats, streams and git imports |
| `src/core/` | The core language and the passes over it |
| `src/core/typecheck/` | The type checker |
| `src/eval/stg/` | The STG language, its compiler, the built-in functions and the compiled prelude |
| `src/eval/bytecode/` | The encoder and the virtual machine |
| `src/eval/machine/` | What the machine shares: environments, the interface of built-in functions, metrics, crash reports |
| `src/eval/memory/` | The heap, the garbage collector and the layout of values |
| `src/export/` | Writers for output formats |
| `src/wasm.rs`, `src/wasm_pipeline.rs` | The browser build |
| `lib/` | The prelude and the libraries, in eucalypt |

## Parsing

*Implementation*: `src/syntax/rowan/`

The lexer and parser are written by hand and build a
[Rowan](https://github.com/rust-analyzer/rowan) tree. The tree is *lossless*:
it keeps white space and comments, so the formatter and the language server
work from the same tree as the compiler. Typed wrappers in `ast.rs` (`Unit`,
`Block`, `Declaration`, `Soup` and so on) give access to it.

Two things follow from the design of the language:

- **The parser knows nothing about operator precedence.** An expression is a
  *soup*, a flat run of names, literals and operators, because the program can
  define operators and their precedence. Cooking sorts it out later.
- **White space can matter.** `f(x)` applies `f`, while `f (x)` is two items
  next to each other. The lexer gives the two parentheses different tokens.

The parser recovers from errors. A missing bracket or a declaration with no
name leaves an error in the list and a tree for the rest, so the language
server can go on working in a file that is being edited.

## The core language

*Implementation*: `src/core/expr.rs`

`Expr` is a small functional language: variables, literals, lists, blocks,
recursive `let`, lambdas, application, lookup and metadata, with a reference
to a built-in function as a form of its own. Some forms exist only between two
passes, such as `Soup`, `Operator` and the anaphora. Every expression carries
a `Smid`, a number that leads to its place in the source, so an error found at
any later step can point at the text.

### Desugaring

*Implementation*: `src/core/desugar/`

Desugaring turns syntax trees and imported data into core.

A eucalypt block does two jobs: it names things, as `let` does, and it is a
piece of data. Desugaring separates them, so `{ a: 1 b: a + 1 }` becomes a
recursive `let` of `a` and `b` around a block that refers to them. Imports,
targets, documentation, monadic blocks and destructured parameters are dealt
with here too.

Each input is desugared by itself and then merged: each one is wrapped round
those after it, so later inputs see the names in earlier ones. From here on
there is one program.

### The passes

*Implementation*: `src/core/transform/passes.rs`

`passes.rs` lists the passes and the order they run in, for evaluation, for
type checking and for building the prelude. For evaluation they are, in short:

1. **Cook** (`src/core/cook/`). Resolve operator precedence with a shunting
   yard, supply the operands missing from a section such as `(+ 10)`, and turn
   expressions with anaphora (`_ + 1`) into lambdas.
2. **Split** recursive `let`s into the smallest groups that refer to each
   other.
3. **Resolve type strings**, so that the aliases in an `s"…"` value are known
   before unused names are removed.
4. **Hoist** the functions of namespaces such as `str` to names of their own.
5. **Prune** names that nothing uses.
6. **Verify**. Report what is certain to fail, such as `x: x`.
7. **Inline** small functions, the prelude's among them, and fold lookups in
   the literal blocks that this leaves.
8. **Prune** and **verify** again.

Inlining must not repeat work. If a function uses its parameter twice, copying
the argument into both places would evaluate it twice, and in a recursive
function that makes linear work exponential. So an argument is copied only if
it is a variable, a literal or a built-in, or is used at most once and not inside
a lambda, which could run many times. (A lambda may be copied into another: it
does no work until it is called.) Otherwise it is bound to a new name around the
body. The result keeps the location of
the *call*, so an error blames the caller and not the library function that was
inlined.

### Type checking

*Implementation*: `src/core/typecheck/`

The type checker runs on every evaluation, on its own copy of the program,
taken after cooking and before anything is inlined. It reads the `type:`
annotations, infers types for the rest and gives **warnings**. They never
change the output, and nothing in the compiler relies on a type. With
`--strict` a warning stops the run before it starts. `eu check` does the same
without evaluating.

[Type Checking](guide/type-checking.md) is the guide, and the
[reference](reference/type-checking.md) lists the types and rules.
`docs/development/type-system.md` in the repository says how the checker works and
what it does not check.

## Compiling to STG

*Implementation*: `src/eval/stg/`

The STG machine (*spineless tagless G-machine*) is the classic design for
running lazy functional languages. Its language is lower than core: every
argument is a variable or a literal, `case` is the only thing that forces a
value, and `let` is the only thing that allocates. `StgSyn` in `syntax.rs` is
eucalypt's version.

A `let` binds *lambda forms*, which say how a value is held:

- **Lambda:** a function that takes a known number of arguments.
- **Thunk:** an expression not yet evaluated. The first use evaluates it and
  replaces it with the result.
- **Value:** something already evaluated.

### Demand analysis

*Implementation*: `src/core/analyse_demand.rs`, `src/core/demand.rs`

A thunk costs memory and time, and is wasted if the value is certain to be
needed. Demand analysis works out which arguments and names are always used,
following recursive functions, and the compiler evaluates those at once. An
accumulator in a loop then stays a number, where it would have become a chain
of thunks. The signatures of the prelude's functions are worked out when the
prelude is compiled.

### Built-in functions

*Implementation*: `src/eval/intrinsics.rs`, `src/eval/stg/`

Arithmetic, string handling, block merging, output and the rest of what
eucalypt cannot say for itself are written in Rust. Each has a row in the
table in `intrinsics.rs`: its name, its type, which arguments it needs
evaluated, and its implementation. To add one, write the implementation under
`src/eval/stg/` and add a row at the end. The build fails for an
implementation with no row, or a row with no implementation. In core a
built-in is written with two underscores, as `__ADD`.

## The bytecode engine

*Implementation*: `src/eval/bytecode/`

### From STG to bytecode

`encode.rs` flattens the STG program into one array of bytes. An instruction
is an opcode and its operands, and refers to other code by its position. There
is an opcode for each STG form, and some do several steps in one: for example,
`DirectApp` calls a known function with exactly the arguments it takes, and
`FusedPrimop` evaluates two operands and does arithmetic on them. Strings and
symbols go in a table of constants.

Code lives outside the garbage-collected heap and never moves, so the
collector has no code to scan.

### Pre-decoding

The byte array is the form in which code is stored. Before it runs,
`predecode.rs` decodes it once into an array of fixed-size instructions, so
that the main loop reads fields and not bytes. Source locations move to a
table beside it and take no step to run. `EU_PREDECODE=0` runs from the bytes
instead. That path gives the same results and is due to be removed.

### The machine

`machine.rs` holds the main loop. Its state is small:

- **The current value or code**, with the environment it runs in.
- **The environment:** a chain of frames, one for each `let` or call, that
  hold local values. A closure is code and the frame that it closes over.
- **The globals:** the built-in functions and the prelude.
- **The stack of continuations:** what to do with a value once there is one.

Each step runs one instruction. The continuations (`cont.rs`) say most about
how the machine works:

| Continuation | Once there is a value |
|--------------|-----------------------|
| `Branch` | Choose the branch of a `case` that matches it |
| `Update` | Store it in the thunk it came from |
| `ApplyTo` | Apply it to the waiting arguments |
| `DeMeta` | Take the metadata off it |
| `SeqBind` | Bind it to a name and go on with the body |
| `LookupLitForce` | Look up a key, known when compiled, in it |
| `FusedPrimopLeft`, `FusedPrimopRight` | Keep the first operand and evaluate the second, then calculate |
| `CaptureEnd` | Finish collecting rendered output as a string |

`Update` is what makes evaluation lazy without repeating work. When a thunk is
entered, an `Update` is pushed. When the value arrives, it replaces the thunk,
so the expression is evaluated once at most.

### Output and IO

The program ends in a built-in function that walks the result and sends events
(start of a block, a key, a number) to a writer for the output format. So
output drives evaluation: a value is evaluated when the writer reaches it, and
one that nothing reaches is never evaluated.

An IO action is a value that describes a command. The driver runs the program
until it gives an action, performs it if `--allow-io` was given, and passes
the result to the rest of the program (`src/driver/bytecode_io_run.rs`).
Evaluation has no side effects.

`par-map` and its relatives (`src/eval/stg/parallel/`) copy the whole process
with `fork`, evaluate a share of the list in each copy, and collect the
results as plain data. Within a process, evaluation is always on one thread.

## Memory

*Implementation*: `src/eval/memory/`

The heap follows the design of *Immix*. Memory comes in blocks of 32 KiB,
divided into lines of 128 bytes. Allocation moves a pointer through a block,
which is very fast. An object of 32 KiB or more has a block of its own.

The collector stops the program and marks every object it can reach, and every
line that holds one. Free lines are then used again, block by block, as the
allocator needs them. If blocks have become sparse, a collection copies their
live objects together and updates every pointer to them. The collector is not
generational and not concurrent.

A collection is due when enough has been allocated since the last one, judged
by how much was live then. The machine checks every 500 steps. Under
`--heap-limit-mib` the limit is taken into account as well.

All the storage of every value, the nodes of a dict or the items of a vec
included, is in this heap. No value needs a finaliser.

`docs/development/gc-implementation.md` in the repository has the detail.

## The prelude and the libraries

*Implementation*: `lib/`

The prelude is an ordinary eucalypt file, `lib/prelude.eu`, over the built-in
functions. The other libraries (`lens.eu`, `state.eu`, `do.eu`, `contract.eu`,
`markup.eu`, `reflect.eu`, `test.eu`) are read only if a program imports them.

Compiling the prelude takes far longer than running a small program, so
released binaries hold it compiled, as a *blob*. The blob has the encoded
functions, and what the passes above need to know about them: operators,
types, small functions to inline and demand signatures. Every input that shapes
the blob goes into a hash. A build whose blob is missing or out of date
compiles the prelude from source at each run, with the same results.

`docs/development/prelude-blob.md` in the repository has the detail.

## Other ways in

- **`eu check`** (`src/driver/check.rs`) parses, desugars and cooks, then runs
  the type checker on every file named.
- **The language server** (`src/driver/lsp/`), started by `eu lsp`, keeps the
  syntax tree of each open file, and gives diagnostics, completion, hover,
  navigation, renaming, formatting and highlighting. It runs the type checker
  in the background, and never fetches a git import. See
  [Language Server Protocol](guide/lsp.md).
- **The browser build** (`src/wasm.rs`) is the same pipeline compiled to
  WebAssembly. The library itself is compiled, not the programs it runs, which
  still become bytecode. It has no IO and no file system. See
  [Eucalypt in the Browser](guide/wasm.md).
- **`eu test`** (`src/driver/tester.rs`) runs each test target and evaluates a
  verdict on its output with `lib/test.eu`. See
  [Testing with Eucalypt](guide/testing.md).
- **`eu fmt`** and **`eu doc`** work on the syntax tree and evaluate nothing.

## Why it is built this way

- **Core as the middle.** Because users define operators, precedence cannot be
  settled while parsing. A core language with soup in it lets that be one pass
  among others. Imported data becomes core too, so nothing after desugaring
  knows whether a block came from YAML or from eucalypt.
- **STG.** It has well-understood meaning and compilation for lazy evaluation
  with sharing, and an established body of work to draw on. It costs more to
  build than an interpreter over core.
- **A lossless tree.** One parser serves the compiler, the formatter and the
  editor, so they cannot disagree about the syntax.
- **Bytecode outside the heap.** The collector has less to scan, and the
  prelude can be stored ready to run.
- **A prelude in eucalypt.** The language is exercised by its own library, and
  the compiler needs no separate way to define library functions.

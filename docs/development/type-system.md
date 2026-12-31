# The type system as implemented

This page is for work on the type checker in `src/core/typecheck/`: how types
are represented, the grammar of annotations, where the check runs, what it
checks and what it does not. The
[type checking reference](../reference/type-checking.md) has the rules as a
user sees them, and this page does not repeat them.

## Principles

- **Never required.** Unannotated code runs, and is checked as far as types can
  be inferred. `any` is accepted everywhere, and accepts everything.
- **Warnings only.** The check never changes the output, and types are erased
  before execution. Nothing in the compiler relies on them. A mismatch stops a
  run only with `--strict`. An `s"…"` string that is not a type always does,
  since it is a value that cannot be made; a plain string that is not one gives a
  warning.
- **Structural.** Records are compared field by field. An alias is a name for a
  type, not a new type.
- **The prelude does most of the work.** Its annotations are what give types to
  unannotated programs, so a better signature there is worth more than a better
  rule in the checker.
- **Silence over noise.** Where the checker cannot tell, it says nothing.

## The modules

| File | Holds |
|---|---|
| `types.rs` | `Type`, `TypeScheme`, `Constraint`, `Kind`, and the constructors that keep types in one form |
| `parse.rs` | The parser of annotations |
| `aliases.rs` | Type aliases and the scopes that declare them |
| `names.rs` | Names in annotations that name no type |
| `subtype.rs` | Subtyping and consistency |
| `unify.rs` | Unification, and fresh variables for each use of a scheme |
| `check.rs` | The checker |
| `resolve_typedata.rs` | Aliases inside `s"…"` strings that are used as values |
| `error.rs` | `TypeWarning` |

`src/driver/check.rs` runs the checker, for a run and for `eu check`.

## How types are represented

`Type` has these forms:

| Form | For |
|---|---|
| `Number`, `String`, `Symbol`, `Bool`, `Null`, `DateTime` | Primitives |
| `Set`, `Vec`, `Array` | Collections whose elements are not tracked |
| `LiteralString`, `LiteralSymbol` | One string or symbol |
| `Any`, `Top`, `Never` | Unknown, anything, nothing |
| `ExecutionError` | A failure: `T!` is `T \| ExecutionError` |
| `Con`, `App` | A named constructor, and its application |
| `Tuple` | A list of fixed length |
| `PrefixList` | A list with a fixed start and any number of further items |
| `Record` | A block: its fields, whether it is open, and its row variables |
| `Function` | One parameter and a result, so functions are curried |
| `Union` | One of several types |
| `Var` | A type variable, with its kind |
| `Forall` | A type that is itself polymorphic, at any depth |
| `Mu` | A recursive type |
| `Lam` | A function on types, which only unification makes |

- `List`, `IO`, `block` and `NonEmpty` are constructors of one parameter, and
  `Lens`, `Traversal` and `dict` of two. `[number]` is
  `App(Con("List"), Number)`. So one rule covers them all, and a variable can
  stand for a constructor.
- Each type is kept in one form. A prefix list with no prefix is a list, a union
  drops what its other members cover, and unions are equal whatever their order.
  Use the constructor functions (`Type::list`, `Type::prefix_list` and the
  others) and not the variants.
- A field of a record is `Required` or `Optional`.
- Recursive types are equal to their unfolding. Comparison remembers the pairs
  it has assumed, so that it ends.
- A `TypeScheme` is a type with its variables and its constraints. A constraint,
  such as `<(a, a)`, says that a function or operator must accept those types.

## The grammar

```text
annotation  ::= '!'? scheme
scheme      ::= ( constraint ( ',' constraint )* '=>' )? type
constraint  ::= name '(' type ( ',' type )* ')'

type        ::= forall | union
forall      ::= 'forall' binder+ '.' type
binder      ::= IDENT | '(' IDENT '::' kind ')'
kind        ::= '*' | kind '->' kind | '(' kind ')'
union       ::= arrow ( '|' arrow )*
arrow       ::= application ( '->' arrow )?
application ::= primary ( primary | '?' | '!' )*

primary     ::= 'number' | 'string' | 'symbol' | 'bool' | 'null' | 'datetime'
              | 'any' | 'top' | 'never' | 'ExecutionError'
              | 'set' | 'vec' | 'array'
              | '"' text '"' | ':' name
              | '[' type ']'
              | '[' type ( ',' type )* '…' ']'
              | '(' type ')'
              | '(' type ',' ')'
              | '(' type ( ',' type )+ ','? ')'
              | '{' ( fields ','? | ( fields ',' )? rows )? '}'
              | 'block' ( '(' type ')' )?
              | 'dict' ( '(' type ',' type ')' )?
              | 'NonEmpty' '(' '[' type ']' ')'
              | 'IO' '(' type ')'
              | ( 'Lens' | 'Traversal' ) '(' type ',' type ')'
              | IDENT
fields      ::= field ( ',' field )*
field       ::= name '?'? ':' type
rows        ::= '..' | '..' IDENT ( ',' '..' IDENT )* ( ',' '..' )?
```

- `→` is the same as `->`, and `...` the same as `…`.
- An `IDENT` is a type variable or an alias. One with a capital letter is always
  an alias.
- `T?` is `T | null`, and `T!` is `T | ExecutionError`.
- `!` at the start says that the type is asserted: the body is not checked
  against it. An `s"…"` string does not take it, so write `"!number"`.
- `_` may stand for the last return type, only beside `result-def`, which then
  names the inferred type.
- `Dict(T)` is the old spelling of `block(T)`. It is accepted with a warning.

A type may nest 1,000 levels deep as written, and 2,000 with its aliases
expanded, when it may have 100,000 parts. The limits are in
`src/common/depth.rs`, and are lower in WebAssembly builds.

## Where annotations come from

| Metadata | What it does |
|---|---|
| `type:` | Gives the type of a declaration |
| `types:` | Declares aliases, for a file or a block |
| `type-def:` | Names the type of the declaration: by the string given, or by its own name if `true` |
| `result-def:` | Names a function's return type in the same way |
| `monad:` | On a monad's namespace, gives the type of its actions; on a block, names the namespace |

`` ` :type-def `` and `` ` :result-def `` are short for `true`. Aliases are
scoped as names are, and one that refers to itself becomes a `Mu`.

## Where the check runs

The checker takes its own copy of the program after operators are resolved
(`BEFORE_TYPE_CHECK` in `src/core/transform/passes.rs`) and before anything is hoisted or
inlined, so that a warning points at the code that was written. Evaluation goes
on separately, from its own copy.

- A **run** checks what the output reaches.
- **`eu check`** checks every declaration in the files named, and in the files
  of the user's own that they import. It also parses the annotations that the
  checker did not reach.
- The **language server** also asks for the types it found, for hovers and
  hints.

The compiled prelude carries the desugared core of its source, and the checker
reads that in place of the source itself.

`--suppress-type-warnings` skips the check, unless `--strict` needs it. When a
run fails, warnings about the same value are used to explain the error.

An `s"…"` string is a type as a value. Its aliases are resolved at compile time,
in the scope it is written in, which is what `validate` and `as-spec` then see.

## How it checks

The checker works in two directions. `synthesise` finds the type of an
expression, and `check_against` compares one with a type that is expected.

1. **A reference** to a declaration with a scheme gets fresh variables.
2. **A call** takes its arguments in order, with one substitution for all of
   them. Each argument is unified with the parameter, and if that fails,
   compared by `is_arg_subtype`.
3. **A union of functions** is a set of overloads. Every type that an argument
   may have must suit one.
4. **Constraints** are settled after the last argument. One that involves `any`
   or an unsolved variable is let through.
5. **An annotation** wins over the body: the body is compared with it by
   `is_consistent`, and uses see only the annotation. In the body, its type
   variables pass for `any`, except that one is not taken to include a failure.

A list has one form at run time and four types, from the most exact to the
least: `(T, T)`, `[T, T…]`, `NonEmpty([T])`, `[T]`. Each is a subtype of the
next. `ListShape` is the common view of them. A list of unknown length is
trusted to have the length that is wanted.

Some things have rules of their own, because no signature could express them:

- interpolated strings
- `if`, `then`, `and`, `or`, `cond`, and functions that only wrap one of them:
  the branches are joined, and a test such as `number?` narrows what it tests
- `lookup` with a literal key
- `head`, `tail`, `drop`, `!!` and functions built from them, on a tuple or
  prefix list
- `filter` with a type test
- monadic blocks
- an unannotated parameter that is used as a block, which gets a row variable

These look through the prelude's definitions, so rewriting one of those functions
in another shape can lose its precision. Comparison and unification have limits
on work and on unfolding, and past them the types are accepted.

## What is not checked

- **An unannotated parameter** is `any`, unless it is used as a block.
- **A field that may not be there**, read from an open record. The literal
  `{ a: 1 }` is one, so `{ a: 1 }.b` gives no warning, where a value annotated
  `{a: number}` does. Nor is there a warning for a field read from a value that
  is not a block, such as a number.
- **Type variables in a body.** A function annotated `a -> b -> a` may return its
  second argument without a warning.
- **An optional field** read as if it were always there (eu-j8pyr).
- **The length of a list** whose type does not give one.
- **The elements** of a `set`, a `vec` or an `array`.
- **Data that comes from outside.** Nothing checks at run time that a value has
  the type it was given. `validate` and `ensure` do that where they are called.
- **An action where its result is wanted**, when a field is read from it
  (eu-xind0.29).
- **Lenses that do not fit** when they are composed (eu-xind0.30).
- **Metadata**, which no type describes.

These are not in the language:

- aliases with parameters
- a way to name the type of a value, such as `typeof`
- annotations on an expression, as opposed to a declaration or block
- prefix lists that are inferred from literals, have the open part in the middle
  or have optional items
- type classes: constraints name functions instead

[The roadmap](https://github.com/curvelogic/eucalypt/blob/master/ROADMAP.md)
says what is planned.

## Changing it

- `tests/harness/typecheck/` has a file for each rule, with the warnings it
  should give. Add one for a rule that should warn, and one for the nearest code
  that should not.
- Check the prelude and `lib/` with `eu check --strict` after any change.
- Update the [reference](../reference/type-checking.md) when a rule changes, and
  this page when a form, the grammar or a limit does.
- The specs that the checker was built from are in the history. Comments cite
  them as "§A5" and the like, and `internal/README.md` in the repository says
  how to read them.

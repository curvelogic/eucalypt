# Destructuring declarations: evidence

Evidence for [the design study](2026-12-18-block-destructuring.md).
**master** is a release build of `master` at `70815a05`. **spike** is
the same commit with the throwaway patch in Appendix B applied. Every case
was run as `eu -I <file>` and `eu check <file>` under `timeout 20`,
with `NO_COLOR=1`.

## Appendix A: cases and outputs

### `dup.eu`

```eu,notest
a: 1
a: 2
```

master:

```text
$ eu dup.eu
---
a: 1
$ eu check dup.eu
```

spike:

```text
$ eu dup.eu
---
a: 1
$ eu check dup.eu
```

### `genlookup-block.eu`

```eu,notest
r: { name: "Ann" age: 30 }
out: r.{name age}
```

master:

```text
$ eu genlookup-block.eu
error: tried to call the number 30 as a function
  help: only functions and blocks can be called with arguments
  ┌─ genlookup-block.eu:2:14
  │
2 │ out: r.{name age}
  │              ^^^
  │
  = while evaluating (outermost first):
    - out at genlookup-block.eu:2:14

$ eu check genlookup-block.eu
```

spike:

```text
$ eu genlookup-block.eu
error: tried to call the number 30 as a function
  help: only functions and blocks can be called with arguments
  ┌─ genlookup-block.eu:2:14
  │
2 │ out: r.{name age}
  │              ^^^
  │
  = while evaluating (outermost first):
    - out at genlookup-block.eu:2:14

$ eu check genlookup-block.eu
```

### `juxtaposed-def.eu`

```eu,notest
f{x y}: x + y
g[a, b]: a * b
out: [f{x: 1 y: 2}, g[3, 4]]
```

master:

```text
$ eu juxtaposed-def.eu
---
out:
  - 3
  - 12
$ eu check juxtaposed-def.eu
```

spike:

```text
$ eu juxtaposed-def.eu
---
out:
  - 3
  - 12
$ eu check juxtaposed-def.eu
```

### `let-block.eu`

```eu,notest
r: { name: "Ann" age: 30 }
out: { :let n: r.name a: r.age }.("{n} is {a}")
```

master:

```text
$ eu let-block.eu
---
r:
  name: Ann
  age: 30
out: Ann is 30
$ eu check let-block.eu
```

spike:

```text
$ eu let-block.eu
---
r:
  name: Ann
  age: 30
out: Ann is 30
$ eu check let-block.eu
```

### `meta-head.eu`

```eu,notest
` "doc"
x: 1
```

master:

```text
$ eu meta-head.eu
---
x: 1
$ eu check meta-head.eu
```

spike:

```text
$ eu meta-head.eu
---
x: 1
$ eu check meta-head.eu
```

### `monadic-today.eu`

```eu,notest
a: { :for [k, v]: [[1, 2], [3, 4]] }.(k + v)
```

master:

```text
$ eu monadic-today.eu
error: malformed declaration head
  ┌─ monadic-today.eu:1:17
  │
1 │ a: { :for [k, v]: [[1, 2], [3, 4]] }.(k + v)
  │                 ^^^^^^^^^^^^^^^^^^

$ eu check monadic-today.eu
monadic-today.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ monadic-today.eu:1:17
  │
1 │ a: { :for [k, v]: [[1, 2], [3, 4]] }.(k + v)
  │                 ^^^^^^^^^^^^^^^^^^

```

spike:

```text
$ eu monadic-today.eu
---
a:
  - 3
  - 7
$ eu check monadic-today.eu
```

### `rename-trap-g.eu`

```eu,notest
g({y: height x}): height
b: g({ x: 1 y: 5 })
```

master:

```text
$ eu rename-trap-g.eu
error: unresolved variable 'height'
  ┌─ rename-trap-g.eu:1:19
  │
1 │ g({y: height x}): height
  │                   ^^^^^^
  │
  = check that the variable is defined and in scope

$ eu check rename-trap-g.eu
```

spike:

```text
$ eu rename-trap-g.eu
error: unresolved variable 'height'
  ┌─ rename-trap-g.eu:1:19
  │
1 │ g({y: height x}): height
  │                   ^^^^^^
  │
  = check that the variable is defined and in scope

$ eu check rename-trap-g.eu
```

### `rename-trap.eu`

```eu,notest
f({y: height x}): [y, x]
a: f({ x: 1 y: 5 })
```

master:

```text
$ eu rename-trap.eu
error: unresolved variable 'x'
  ┌─ rename-trap.eu:1:23
  │
1 │ f({y: height x}): [y, x]
  │                       ^
  │
  = check that the variable is defined and in scope

$ eu check rename-trap.eu
```

spike:

```text
$ eu rename-trap.eu
error: unresolved variable 'x'
  ┌─ rename-trap.eu:1:23
  │
1 │ f({y: height x}): [y, x]
  │                       ^
  │
  = check that the variable is defined and in scope

$ eu check rename-trap.eu
```

### `s-basic.eu`

```eu,notest
out: {
  r: { name: "Ann" age: 30 email: "a@example.org" }
  {name age}: r
  [h : t]: [1, 2, 3]
  greeting: "{name} is {age}"
}
```

master:

```text
$ eu s-basic.eu
error: malformed declaration head
  ┌─ s-basic.eu:3:13
  │
3 │     {name age}: r
  │ ╭─────────────^
4 │ │   [h : t]: [1, 2, 3]
  │ │          ----------- malformed declaration head
  │ ╰─────────^

$ eu check s-basic.eu
s-basic.eu: parse error: malformed declaration head
s-basic.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ s-basic.eu:3:13
  │
3 │     {name age}: r
  │ ╭─────────────^
4 │ │   [h : t]: [1, 2, 3]
  │ │          ----------- malformed declaration head
  │ ╰─────────^

```

spike:

```text
$ eu s-basic.eu
---
out:
  r:
    name: Ann
    age: 30
    email: a@example.org
  name: Ann
  age: 30
  h: 1
  t:
    - 2
    - 3
  greeting: Ann is 30
$ eu check s-basic.eu
```

### `s-io.eu`

```eu,notest
{ :io
  {stdout}: io.shell("echo hi")
}.(stdout)
```

master:

```text
$ eu s-io.eu
error: malformed declaration head
  ┌─ s-io.eu:2:11
  │
2 │   {stdout}: io.shell("echo hi")
  │           ^^^^^^^^^^^^^^^^^^^^^

$ eu check s-io.eu
s-io.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ s-io.eu:2:11
  │
2 │   {stdout}: io.shell("echo hi")
  │           ^^^^^^^^^^^^^^^^^^^^^

```

spike:

```text
$ eu s-io.eu
---
"hi\n"
$ eu check s-io.eu
```

### `s-juxt.eu`

```eu,notest
out: {
  a: 1 f[k, v]: k + v
}
```

master:

```text
$ eu s-juxt.eu
---
out:
  a: 1
$ eu check s-juxt.eu
```

spike:

```text
$ eu s-juxt.eu
---
out:
  a: 1
$ eu check s-juxt.eu
```

### `s-monadic-types.eu`

```eu,notest
` { type: "[(number, string)]" }
ps: [[1, "a"], [2, "b"]]
a: { :for [n, s]: ps }.(str.to-upper(n))
` { type: "[{{n: number, w: string}}]" }
rs: [{n: 1 w: "a"}]
b: { :for {n w}: rs }.(str.to-upper(n))
```

master:

```text
$ eu s-monadic-types.eu
error: malformed declaration head
  ┌─ s-monadic-types.eu:3:17
  │
3 │ a: { :for [n, s]: ps }.(str.to-upper(n))
  │                 ^^^^
  ·
6 │ b: { :for {n w}: rs }.(str.to-upper(n))
  │                ---- malformed declaration head

$ eu check s-monadic-types.eu
s-monadic-types.eu: parse error: malformed declaration head
s-monadic-types.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ s-monadic-types.eu:3:17
  │
3 │ a: { :for [n, s]: ps }.(str.to-upper(n))
  │                 ^^^^
  ·
6 │ b: { :for {n w}: rs }.(str.to-upper(n))
  │                ---- malformed declaration head

```

spike:

```text
$ eu s-monadic-types.eu
warning: argument type does not match function parameter
  ┌─ s-monadic-types.eu:3:38
  │
3 │ a: { :for [n, s]: ps }.(str.to-upper(n))
  │                                      ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ s-monadic-types.eu:6:37
  │
6 │ b: { :for {n w}: rs }.(str.to-upper(n))
  │                                     ^ expected string, found number

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
  ┌─ s-monadic-types.eu:3:25
  │
3 │ a: { :for [n, s]: ps }.(str.to-upper(n))
  │                         ^^^^^^^^^^^^^^^
  │                                      │
  │                                      expected string, found number
  │
  = to convert a number to a string, use 'str.of' or string interpolation

$ eu check s-monadic-types.eu
warning: argument type does not match function parameter
  ┌─ s-monadic-types.eu:3:38
  │
3 │ a: { :for [n, s]: ps }.(str.to-upper(n))
  │                                      ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ s-monadic-types.eu:6:37
  │
6 │ b: { :for {n w}: rs }.(str.to-upper(n))
  │                                     ^ expected string, found number

```

### `s-monadic.eu`

```eu,notest
pairs: [[1, 2], [3, 4]]
a: { :for [l, r]: pairs }.(l * r)
b: { :let [k, v]: [1, 2] }.(k + v)
c: { :for {n w}: [{n: 1 w: 2}, {n: 3 w: 4}] }.(n * w)
```

master:

```text
$ eu s-monadic.eu
error: malformed declaration head
  ┌─ s-monadic.eu:2:17
  │
2 │ a: { :for [l, r]: pairs }.(l * r)
  │                 ^^^^^^^
3 │ b: { :let [k, v]: [1, 2] }.(k + v)
  │                 -------- malformed declaration head
4 │ c: { :for {n w}: [{n: 1 w: 2}, {n: 3 w: 4}] }.(n * w)
  │                ---------------------------- malformed declaration head

$ eu check s-monadic.eu
s-monadic.eu: parse error: malformed declaration head
s-monadic.eu: parse error: malformed declaration head
s-monadic.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ s-monadic.eu:2:17
  │
2 │ a: { :for [l, r]: pairs }.(l * r)
  │                 ^^^^^^^
3 │ b: { :let [k, v]: [1, 2] }.(k + v)
  │                 -------- malformed declaration head
4 │ c: { :for {n w}: [{n: 1 w: 2}, {n: 3 w: 4}] }.(n * w)
  │                ---------------------------- malformed declaration head

```

spike:

```text
$ eu s-monadic.eu
---
pairs:
  - - 1
    - 2
  - - 3
    - 4
a:
  - 2
  - 12
b: 3
c:
  - 2
  - 12
$ eu check s-monadic.eu
```

### `s-nested.eu`

```eu,notest
out: {
  {x: [a, b]}: { x: [5, 6] }
}
```

master:

```text
$ eu s-nested.eu
error: malformed declaration head
  ┌─ s-nested.eu:2:14
  │
2 │   {x: [a, b]}: { x: [5, 6] }
  │              ^^^^^^^^^^^^^^^

$ eu check s-nested.eu
s-nested.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ s-nested.eu:2:14
  │
2 │   {x: [a, b]}: { x: [5, 6] }
  │              ^^^^^^^^^^^^^^^

```

spike:

```text
$ eu s-nested.eu
error: unexpected content in block pattern
  ┌─ s-nested.eu:2:3
  │
2 │   {x: [a, b]}: { x: [5, 6] }
  │   ^^^^^^^^^^^
  │
  = a block pattern holds only fields: shorthand names (`x`) and `field: pattern` declarations (`x: a`, `x: [a, b]`, `x: {a b}`)
  = literals, other expressions and function or operator declarations cannot appear in a block pattern

$ eu check s-nested.eu
eu check: error: could not check: unexpected content in block pattern
```

### `s-suppress.eu`

```eu,notest
out: {
  ` :suppress
  {name}: { name: "Ann" }
  shown: name
}
```

master:

```text
$ eu s-suppress.eu
error: malformed declaration head
  ┌─ s-suppress.eu:3:9
  │
3 │   {name}: { name: "Ann" }
  │         ^^^^^^^^^^^^^^^^^

$ eu check s-suppress.eu
s-suppress.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ s-suppress.eu:3:9
  │
3 │   {name}: { name: "Ann" }
  │         ^^^^^^^^^^^^^^^^^

```

spike:

```text
$ eu s-suppress.eu
---
out:
  name: Ann
  shown: Ann
$ eu check s-suppress.eu
```

### `s-types.eu`

```eu,notest
` { type: "symbol -> {{name: string, age: number}}" }
get-record(id): { name: "Ann" age: 30 }
out: {
  {name age}: get-record(:ann)
  bad1: str.to-upper(age)
  ok1: str.to-upper(name)
}
typo: {
  {naem}: get-record(:ann)
}
` { type: "(number, string)" }
t: [1, "a"]
pair: {
  [n, s]: t
  bad2: str.to-upper(n)
}
```

master:

```text
$ eu s-types.eu
error: malformed declaration head
   ┌─ s-types.eu:4:13
   │
 4 │   {name age}: get-record(:ann)
   │             ^^^^^^^^^^^^^^^^^^
   ·
 9 │   {naem}: get-record(:ann)
   │         ------------------ malformed declaration head
   ·
14 │   [n, s]: t
   │         --- malformed declaration head

$ eu check s-types.eu
s-types.eu: parse error: malformed declaration head
s-types.eu: parse error: malformed declaration head
s-types.eu: parse error: malformed declaration head
error: malformed declaration head
   ┌─ s-types.eu:4:13
   │
 4 │   {name age}: get-record(:ann)
   │             ^^^^^^^^^^^^^^^^^^
   ·
 9 │   {naem}: get-record(:ann)
   │         ------------------ malformed declaration head
   ·
14 │   [n, s]: t
   │         --- malformed declaration head

```

spike:

```text
$ eu s-types.eu
warning: argument type does not match function parameter
  ┌─ s-types.eu:5:22
  │
5 │   bad1: str.to-upper(age)
  │                      ^^^ expected string, found number

warning: field 'naem' not found in closed record type
  ┌─ s-types.eu:9:3
  │
9 │   {naem}: get-record(:ann)
  │   ^^^^^^^^^^^^^^^^^^^^^^^^ expected {age, name}, found .naem

warning: argument type does not match function parameter
   ┌─ s-types.eu:15:22
   │
15 │   bad2: str.to-upper(n)
   │                      ^ expected string, found number

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
  ┌─ s-types.eu:5:9
  │
2 │ get-record(id): { name: "Ann" age: 30 }
  │ --------------------------------------- called from here
  ·
5 │   bad1: str.to-upper(age)
  │         ^^^^^^^^^^^^^^^^^
  │                      │
  │                      expected string, found number
  │
  = to convert a number to a string, use 'str.of' or string interpolation
  = while evaluating (outermost first):
    - bad1 at s-types.eu:5:9

$ eu check s-types.eu
warning: argument type does not match function parameter
  ┌─ s-types.eu:5:22
  │
5 │   bad1: str.to-upper(age)
  │                      ^^^ expected string, found number

warning: field 'naem' not found in closed record type
  ┌─ s-types.eu:9:3
  │
9 │   {naem}: get-record(:ann)
  │   ^^^^^^^^^^^^^^^^^^^^^^^^ expected {age, name}, found .naem

warning: argument type does not match function parameter
   ┌─ s-types.eu:15:22
   │
15 │   bad2: str.to-upper(n)
   │                      ^ expected string, found number

```

### `s-unit.eu`

```eu,notest
r: { name: "Ann" age: 30 }
{name age}: r
```

master:

```text
$ eu s-unit.eu
error: malformed declaration head
  ┌─ s-unit.eu:2:11
  │
2 │ {name age}: r
  │           ^^^

$ eu check s-unit.eu
s-unit.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ s-unit.eu:2:11
  │
2 │ {name age}: r
  │           ^^^

```

spike:

```text
$ eu s-unit.eu
error: invalid embedding - malformed declaration head

$ eu check s-unit.eu
eu check: error: could not check: invalid embedding - malformed declaration head
```

### `tc-annot-value.eu`

```eu,notest
` { type: "number" }
x: "a"
` { type: "{{name: string, age: number}}" }
r: { name: "Ann" }
```

master:

```text
$ eu tc-annot-value.eu
warning: expression type does not match annotation
  ┌─ tc-annot-value.eu:2:1
  │
2 │ x: "a"
  │ ^^^^^^ expected number, found "a"

---
x: a
r:
  name: Ann
$ eu check tc-annot-value.eu
warning: expression type does not match annotation
  ┌─ tc-annot-value.eu:2:1
  │
2 │ x: "a"
  │ ^^^^^^ expected number, found "a"

```

spike:

```text
$ eu tc-annot-value.eu
warning: expression type does not match annotation
  ┌─ tc-annot-value.eu:2:1
  │
2 │ x: "a"
  │ ^^^^^^ expected number, found "a"

---
x: a
r:
  name: Ann
$ eu check tc-annot-value.eu
warning: expression type does not match annotation
  ┌─ tc-annot-value.eu:2:1
  │
2 │ x: "a"
  │ ^^^^^^ expected number, found "a"

```

### `tc-annotated.eu`

```eu,notest
` { type: "!{{name: string, age: number}}" }
r: { name: "Ann" age: 30 }
a: r.age
bad1: str.to-upper(a)
bad2: str.to-upper(lookup(:age, r))
bad3: str.to-upper(r.age)
bad4: lookup(:naem, r)
```

master:

```text
$ eu tc-annotated.eu
warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:4:20
  │
4 │ bad1: str.to-upper(a)
  │                    ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:5:20
  │
5 │ bad2: str.to-upper(lookup(:age, r))
  │                    ^^^^^^^^^^^^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:6:20
  │
6 │ bad3: str.to-upper(r.age)
  │                    ^ expected string, found number

warning: unknown record key :naem
  ┌─ tc-annotated.eu:7:14
  │
7 │ bad4: lookup(:naem, r)
  │              ^^^^^
  │
  = known fields: :age, :name

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
  ┌─ tc-annotated.eu:4:7
  │
3 │ a: r.age
  │    - called from here
4 │ bad1: str.to-upper(a)
  │       ^^^^^^^^^^^^^^^
  │                    │
  │                    expected string, found number
  │
  = to convert a number to a string, use 'str.of' or string interpolation
  = while evaluating (outermost first):
    - bad1 at tc-annotated.eu:4:7

$ eu check tc-annotated.eu
warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:4:20
  │
4 │ bad1: str.to-upper(a)
  │                    ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:5:20
  │
5 │ bad2: str.to-upper(lookup(:age, r))
  │                    ^^^^^^^^^^^^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:6:20
  │
6 │ bad3: str.to-upper(r.age)
  │                    ^ expected string, found number

warning: unknown record key :naem
  ┌─ tc-annotated.eu:7:14
  │
7 │ bad4: lookup(:naem, r)
  │              ^^^^^
  │
  = known fields: :age, :name

```

spike:

```text
$ eu tc-annotated.eu
warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:4:20
  │
4 │ bad1: str.to-upper(a)
  │                    ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:5:20
  │
5 │ bad2: str.to-upper(lookup(:age, r))
  │                    ^^^^^^^^^^^^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:6:20
  │
6 │ bad3: str.to-upper(r.age)
  │                    ^ expected string, found number

warning: unknown record key :naem
  ┌─ tc-annotated.eu:7:14
  │
7 │ bad4: lookup(:naem, r)
  │              ^^^^^
  │
  = known fields: :age, :name

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
  ┌─ tc-annotated.eu:4:7
  │
3 │ a: r.age
  │    - called from here
4 │ bad1: str.to-upper(a)
  │       ^^^^^^^^^^^^^^^
  │                    │
  │                    expected string, found number
  │
  = to convert a number to a string, use 'str.of' or string interpolation
  = while evaluating (outermost first):
    - bad1 at tc-annotated.eu:4:7

$ eu check tc-annotated.eu
warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:4:20
  │
4 │ bad1: str.to-upper(a)
  │                    ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:5:20
  │
5 │ bad2: str.to-upper(lookup(:age, r))
  │                    ^^^^^^^^^^^^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-annotated.eu:6:20
  │
6 │ bad3: str.to-upper(r.age)
  │                    ^ expected string, found number

warning: unknown record key :naem
  ┌─ tc-annotated.eu:7:14
  │
7 │ bad4: lookup(:naem, r)
  │              ^^^^^
  │
  = known fields: :age, :name

```

### `tc-handdesugar.eu`

```eu,notest
` { type: "symbol -> {{name: string, age: number}}" }
get-record(id): { name: "Ann" age: 30 }

# Hand-written form of `{name age}: get-record(:ann)`
` :suppress
d: get-record(:ann)
name: d.name
age: d.age

bad1: str.to-upper(age)
ok1: str.to-upper(name)
```

master:

```text
$ eu tc-handdesugar.eu
warning: argument type does not match function parameter
   ┌─ tc-handdesugar.eu:10:20
   │
10 │ bad1: str.to-upper(age)
   │                    ^^^ expected string, found number

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
   ┌─ tc-handdesugar.eu:10:7
   │
 2 │ get-record(id): { name: "Ann" age: 30 }
   │ --------------------------------------- called from here
   ·
10 │ bad1: str.to-upper(age)
   │       ^^^^^^^^^^^^^^^^^
   │                    │
   │                    expected string, found number
   │
   = to convert a number to a string, use 'str.of' or string interpolation
   = while evaluating (outermost first):
     - bad1 at tc-handdesugar.eu:10:7

$ eu check tc-handdesugar.eu
warning: argument type does not match function parameter
   ┌─ tc-handdesugar.eu:10:20
   │
10 │ bad1: str.to-upper(age)
   │                    ^^^ expected string, found number

```

spike:

```text
$ eu tc-handdesugar.eu
warning: argument type does not match function parameter
   ┌─ tc-handdesugar.eu:10:20
   │
10 │ bad1: str.to-upper(age)
   │                    ^^^ expected string, found number

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
   ┌─ tc-handdesugar.eu:10:7
   │
 2 │ get-record(id): { name: "Ann" age: 30 }
   │ --------------------------------------- called from here
   ·
10 │ bad1: str.to-upper(age)
   │       ^^^^^^^^^^^^^^^^^
   │                    │
   │                    expected string, found number
   │
   = to convert a number to a string, use 'str.of' or string interpolation
   = while evaluating (outermost first):
     - bad1 at tc-handdesugar.eu:10:7

$ eu check tc-handdesugar.eu
warning: argument type does not match function parameter
   ┌─ tc-handdesugar.eu:10:20
   │
10 │ bad1: str.to-upper(age)
   │                    ^^^ expected string, found number

```

### `tc-list.eu`

```eu,notest
` { type: "(number, string)" }
t: [1, "a"]
bad1: str.to-upper(t head)
bad2: str.to-upper(t first)
` { type: "(number, string) -> string" }
f([a, b]): str.to-upper(a)
` { type: "(number, string) -> string" }
g(p): str.to-upper(p head)
```

master:

```text
$ eu tc-list.eu
warning: argument type does not match function parameter
  ┌─ tc-list.eu:3:22
  │
3 │ bad1: str.to-upper(t head)
  │                      ^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:4:22
  │
4 │ bad2: str.to-upper(t first)
  │                      ^^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:6:25
  │
6 │ f([a, b]): str.to-upper(a)
  │                         ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:8:22
  │
8 │ g(p): str.to-upper(p head)
  │                      ^^^^ expected string, found number

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
  ┌─ tc-list.eu:3:7
  │
3 │ bad1: str.to-upper(t head)
  │       ^^^^^^^^^^^^^^^^^^^^
  │                      │
  │                      expected string, found number
  │
  = to convert a number to a string, use 'str.of' or string interpolation
  = while evaluating (outermost first):
    - bad1 at tc-list.eu:3:7

$ eu check tc-list.eu
warning: argument type does not match function parameter
  ┌─ tc-list.eu:3:22
  │
3 │ bad1: str.to-upper(t head)
  │                      ^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:4:22
  │
4 │ bad2: str.to-upper(t first)
  │                      ^^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:6:25
  │
6 │ f([a, b]): str.to-upper(a)
  │                         ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:8:22
  │
8 │ g(p): str.to-upper(p head)
  │                      ^^^^ expected string, found number

```

spike:

```text
$ eu tc-list.eu
warning: argument type does not match function parameter
  ┌─ tc-list.eu:3:22
  │
3 │ bad1: str.to-upper(t head)
  │                      ^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:4:22
  │
4 │ bad2: str.to-upper(t first)
  │                      ^^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:6:25
  │
6 │ f([a, b]): str.to-upper(a)
  │                         ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:8:22
  │
8 │ g(p): str.to-upper(p head)
  │                      ^^^^ expected string, found number

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
  ┌─ tc-list.eu:3:7
  │
3 │ bad1: str.to-upper(t head)
  │       ^^^^^^^^^^^^^^^^^^^^
  │                      │
  │                      expected string, found number
  │
  = to convert a number to a string, use 'str.of' or string interpolation
  = while evaluating (outermost first):
    - bad1 at tc-list.eu:3:7

$ eu check tc-list.eu
warning: argument type does not match function parameter
  ┌─ tc-list.eu:3:22
  │
3 │ bad1: str.to-upper(t head)
  │                      ^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:4:22
  │
4 │ bad2: str.to-upper(t first)
  │                      ^^^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:6:25
  │
6 │ f([a, b]): str.to-upper(a)
  │                         ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-list.eu:8:22
  │
8 │ g(p): str.to-upper(p head)
  │                      ^^^^ expected string, found number

```

### `tc-lookup.eu`

```eu,notest
r: { name: "Ann" age: 30 }
n: r.name
bad1: n + 1
bad2: lookup(:name, r) + 1
bad3: r.naem
```

master:

```text
$ eu tc-lookup.eu
error[EU-EVAL-TYPE]: type mismatch: expected number, found string "Ann"
  ┌─ tc-lookup.eu:3:9
  │
3 │ bad1: n + 1
  │         ^
  │
  = to convert a string to a number, use 'num', e.g. 's num'
  = to concatenate strings, use string interpolation or 'str.join-on' instead of '+'
  = while evaluating (outermost first):
    - bad1 at tc-lookup.eu:3:9

$ eu check tc-lookup.eu
```

spike:

```text
$ eu tc-lookup.eu
error[EU-EVAL-TYPE]: type mismatch: expected number, found string "Ann"
  ┌─ tc-lookup.eu:3:9
  │
3 │ bad1: n + 1
  │         ^
  │
  = to convert a string to a number, use 'num', e.g. 's num'
  = to concatenate strings, use string interpolation or 'str.join-on' instead of '+'
  = while evaluating (outermost first):
    - bad1 at tc-lookup.eu:3:9

$ eu check tc-lookup.eu
```

### `tc-param.eu`

```eu,notest
` { type: "{{name: string, age: number}} -> string" }
f({name age}): str.to-upper(age)
` { type: "{{name: string, age: number, ..}} -> string" }
g(p): str.to-upper(p.age)
` { type: "{{name: string, age: number}} -> string" }
h(p): str.to-upper(lookup(:age, p))
```

master:

```text
$ eu tc-param.eu
warning: argument type does not match function parameter
  ┌─ tc-param.eu:2:29
  │
2 │ f({name age}): str.to-upper(age)
  │                             ^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-param.eu:4:20
  │
4 │ g(p): str.to-upper(p.age)
  │                    ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-param.eu:6:20
  │
6 │ h(p): str.to-upper(lookup(:age, p))
  │                    ^^^^^^^^^^^^^^^ expected string, found number

---
{}
$ eu check tc-param.eu
warning: argument type does not match function parameter
  ┌─ tc-param.eu:2:29
  │
2 │ f({name age}): str.to-upper(age)
  │                             ^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-param.eu:4:20
  │
4 │ g(p): str.to-upper(p.age)
  │                    ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-param.eu:6:20
  │
6 │ h(p): str.to-upper(lookup(:age, p))
  │                    ^^^^^^^^^^^^^^^ expected string, found number

```

spike:

```text
$ eu tc-param.eu
warning: argument type does not match function parameter
  ┌─ tc-param.eu:2:29
  │
2 │ f({name age}): str.to-upper(age)
  │                             ^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-param.eu:4:20
  │
4 │ g(p): str.to-upper(p.age)
  │                    ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-param.eu:6:20
  │
6 │ h(p): str.to-upper(lookup(:age, p))
  │                    ^^^^^^^^^^^^^^^ expected string, found number

---
{}
$ eu check tc-param.eu
warning: argument type does not match function parameter
  ┌─ tc-param.eu:2:29
  │
2 │ f({name age}): str.to-upper(age)
  │                             ^^^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-param.eu:4:20
  │
4 │ g(p): str.to-upper(p.age)
  │                    ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-param.eu:6:20
  │
6 │ h(p): str.to-upper(lookup(:age, p))
  │                    ^^^^^^^^^^^^^^^ expected string, found number

```

### `tc-sanity.eu`

```eu,notest
a: str.to-upper(1)
r: { name: "Ann" age: 30 }
b: str.to-upper(r.age)
c: r.naem
```

master:

```text
$ eu tc-sanity.eu
warning: argument type does not match function parameter
  ┌─ tc-sanity.eu:1:17
  │
1 │ a: str.to-upper(1)
  │                 ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-sanity.eu:3:17
  │
3 │ b: str.to-upper(r.age)
  │                 ^ expected string, found number

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
  ┌─ tc-sanity.eu:1:4
  │
1 │ a: str.to-upper(1)
  │    ^^^^^^^^^^^^^^^
  │                 │
  │                 expected string, found number
  │
  = to convert a number to a string, use 'str.of' or string interpolation
  = while evaluating (outermost first):
    - a at tc-sanity.eu:1:4

$ eu check tc-sanity.eu
warning: argument type does not match function parameter
  ┌─ tc-sanity.eu:1:17
  │
1 │ a: str.to-upper(1)
  │                 ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-sanity.eu:3:17
  │
3 │ b: str.to-upper(r.age)
  │                 ^ expected string, found number

```

spike:

```text
$ eu tc-sanity.eu
warning: argument type does not match function parameter
  ┌─ tc-sanity.eu:1:17
  │
1 │ a: str.to-upper(1)
  │                 ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-sanity.eu:3:17
  │
3 │ b: str.to-upper(r.age)
  │                 ^ expected string, found number

error[EU-EVAL-TYPE]: type mismatch: expected string, found number
  ┌─ tc-sanity.eu:1:4
  │
1 │ a: str.to-upper(1)
  │    ^^^^^^^^^^^^^^^
  │                 │
  │                 expected string, found number
  │
  = to convert a number to a string, use 'str.of' or string interpolation
  = while evaluating (outermost first):
    - a at tc-sanity.eu:1:4

$ eu check tc-sanity.eu
warning: argument type does not match function parameter
  ┌─ tc-sanity.eu:1:17
  │
1 │ a: str.to-upper(1)
  │                 ^ expected string, found number

warning: argument type does not match function parameter
  ┌─ tc-sanity.eu:3:17
  │
3 │ b: str.to-upper(r.age)
  │                 ^ expected string, found number

```

### `today-inner.eu`

```eu,notest
out: {
  {name age}: { name: "Ann" age: 30 }
  greeting: "{name} is {age}"
}
```

master:

```text
$ eu today-inner.eu
error: malformed declaration head
  ┌─ today-inner.eu:2:13
  │
2 │   {name age}: { name: "Ann" age: 30 }
  │             ^^^^^^^^^^^^^^^^^^^^^^^^^

$ eu check today-inner.eu
today-inner.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ today-inner.eu:2:13
  │
2 │   {name age}: { name: "Ann" age: 30 }
  │             ^^^^^^^^^^^^^^^^^^^^^^^^^

```

spike:

```text
$ eu today-inner.eu
---
out:
  name: Ann
  age: 30
  greeting: Ann is 30
$ eu check today-inner.eu
```

### `today-list.eu`

```eu,notest
xs: [1, 2]
[a, b]: xs
```

master:

```text
$ eu today-list.eu
error: malformed declaration head
  ┌─ today-list.eu:2:7
  │
2 │ [a, b]: xs
  │       ^^^^

$ eu check today-list.eu
today-list.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ today-list.eu:2:7
  │
2 │ [a, b]: xs
  │       ^^^^

```

spike:

```text
$ eu today-list.eu
error: invalid embedding - malformed declaration head

$ eu check today-list.eu
eu check: error: could not check: invalid embedding - malformed declaration head
```

### `today-top.eu`

```eu,notest
r: { name: "Ann" age: 30 }
{name age}: r
```

master:

```text
$ eu today-top.eu
error: malformed declaration head
  ┌─ today-top.eu:2:11
  │
2 │ {name age}: r
  │           ^^^

$ eu check today-top.eu
today-top.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ today-top.eu:2:11
  │
2 │ {name age}: r
  │           ^^^

```

spike:

```text
$ eu today-top.eu
error: invalid embedding - malformed declaration head

$ eu check today-top.eu
eu check: error: could not check: invalid embedding - malformed declaration head
```

### `workarounds.eu`

```eu,notest
r: { name: "Ann" age: 30 email: "a@example.org" }
# 1. one declaration per field
` :suppress
name: r.name
# 2. generalised lookup: evaluate an expression in r's scope
a: r.("{name} is {age}")
# 3. a block as a let, with a destructuring helper
b: { f({name age}): "{name} is {age}" }.f(r)
```

master:

```text
$ eu workarounds.eu
---
r:
  name: Ann
  age: 30
  email: a@example.org
a: Ann is 30
b: Ann is 30
$ eu check workarounds.eu
```

spike:

```text
$ eu workarounds.eu
---
r:
  name: Ann
  age: 30
  email: a@example.org
a: Ann is 30
b: Ann is 30
$ eu check workarounds.eu
```

### `s-clashes.eu`

```eu,notest
r: { name: "Ann" age: 30 }
xs: [1, 2]
m: { {doc: "m"} {name}: r }
after: { a: 1  [k, v]: xs }
looked: { [k, v]: xs }.k
ignore: { [_, n]: xs }
```

master:

```text
$ eu s-clashes.eu
error: malformed declaration head
  ┌─ s-clashes.eu:3:23
  │
3 │ m: { {doc: "m"} {name}: r }
  │                       ^^^
4 │ after: { a: 1  [k, v]: xs }
  │                      ---- malformed declaration head
5 │ looked: { [k, v]: xs }.k
  │                 ---- malformed declaration head
6 │ ignore: { [_, n]: xs }
  │                 ---- malformed declaration head

$ eu check s-clashes.eu
s-clashes.eu: parse error: malformed declaration head
s-clashes.eu: parse error: malformed declaration head
s-clashes.eu: parse error: malformed declaration head
s-clashes.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ s-clashes.eu:3:23
  │
3 │ m: { {doc: "m"} {name}: r }
  │                       ^^^
4 │ after: { a: 1  [k, v]: xs }
  │                      ---- malformed declaration head
5 │ looked: { [k, v]: xs }.k
  │                 ---- malformed declaration head
6 │ ignore: { [_, n]: xs }
  │                 ---- malformed declaration head

```

spike:

```text
$ eu s-clashes.eu
---
r:
  name: Ann
  age: 30
xs:
  - 1
  - 2
m:
  name: Ann
after:
  a: 1
  k: 1
  v: 2
looked: 1
ignore:
  n: 2
$ eu check s-clashes.eu
```

### `s-genlookup-head.eu`

```eu,notest
r: { name: "Ann" age: 30 }
out: { x: r.{name age}: 1 }
```

master:

```text
$ eu s-genlookup-head.eu
error: malformed declaration head
  ┌─ s-genlookup-head.eu:2:23
  │
2 │ out: { x: r.{name age}: 1 }
  │                       ^^^

$ eu check s-genlookup-head.eu
s-genlookup-head.eu: parse error: malformed declaration head
error: malformed declaration head
  ┌─ s-genlookup-head.eu:2:23
  │
2 │ out: { x: r.{name age}: 1 }
  │                       ^^^

```

spike:

```text
$ eu s-genlookup-head.eu
error: invalid block key: dotted names are not allowed as block keys
 = block keys must be simple names (e.g. `x`), not dotted paths (e.g. `x.y`)
 = example of valid metadata: `` ` { x: val } `` — use 'x', not 'x.y' as the key
 = if you need nested metadata, use nested blocks: `` ` { x: { y: val } } ``

$ eu check s-genlookup-head.eu
eu check: error: could not check: invalid block key: dotted names are not allowed as block keys
```

## Appendix B: the spike patch

Throwaway; not for merging. It applies to `master` at `70815a05`.
It accepts list and block heads in `split_off_head`, adds
`DeclarationHead::destructure_pattern()`, skips head validation for
them, and desugars flat patterns in plain and monadic blocks. It does
not handle units, nesting, metadata or tooling.

```diff
diff --git a/src/core/desugar/rowan_ast.rs b/src/core/desugar/rowan_ast.rs
index 11058944..ce3c5574 100644
--- a/src/core/desugar/rowan_ast.rs
+++ b/src/core/desugar/rowan_ast.rs
@@ -1238,15 +1238,38 @@ fn desugar_monadic_block(
     // We need to push all bind-names into the environment before desugaring
     // any bodies, so that later bodies can reference earlier names.
     // All declaration names become bind names (the return expr is separate).
+    // SPIKE (block-key destructuring): a `[a, b]: ma` bind step binds a
+    // synthetic name and destructures it inside the bind lambda.
+    let mut spike_counter = 0usize;
+    let spike_plans: Vec<Option<SpikeDestructure>> = decls
+        .iter()
+        .map(|d| spike_plan_destructure(d, desugarer, &mut spike_counter))
+        .collect::<Result<Vec<_>, CoreError>>()?;
     let bind_names: Vec<String> = decls
         .iter()
-        .map(extract_declaration_name)
+        .zip(spike_plans.iter())
+        .map(|(d, plan)| match plan {
+            Some(plan) => Ok(plan.synthetic.clone()),
+            None => extract_declaration_name(d),
+        })
         .collect::<Result<Vec<_>, CoreError>>()?;
+    let spike_names: Vec<String> = spike_plans
+        .iter()
+        .flatten()
+        .flat_map(|p| p.accessors.iter().map(|(n, _)| n.clone()))
+        .collect();
 
     // Push bind names into environment so bodies can reference earlier bindings
     if !bind_names.is_empty() {
-        desugarer.env_mut().push_keys(bind_names.iter().cloned());
+        desugarer
+            .env_mut()
+            .push_keys(bind_names.iter().cloned().chain(spike_names.iter().cloned()));
     }
+    // SPIKE: free vars of the destructured names, while in scope
+    let spike_fvs: std::collections::HashMap<String, String> = spike_names
+        .iter()
+        .map(|n| (n.clone(), desugarer.env().get(n).unwrap().clone()))
+        .collect();
 
     // Collect bind var names while names are in scope
     let bind_vars: Vec<String> = bind_names
@@ -1323,7 +1346,15 @@ fn desugar_monadic_block(
     // Build bind chain from right-to-left using all pairs.
     // Each lambda gets the individual declaration's Smid so that
     // lambda_params in the type checker can be keyed uniquely.
-    for ((_, value, decl_smid), bind_var) in name_value_pairs.into_iter().zip(bind_vars).rev() {
+    for (((_, value, decl_smid), bind_var), plan) in name_value_pairs
+        .into_iter()
+        .zip(bind_vars)
+        .zip(spike_plans.iter())
+        .rev()
+    {
+        if let Some(plan) = plan {
+            result = spike_wrap_destructure(decl_smid, plan, &bind_var, &spike_fvs, result);
+        }
         let lambda = core::lam(decl_smid, vec![bind_var], result);
         result = match spec {
             MonadSpec::Explicit { bind_name, .. } => {
@@ -1368,14 +1399,37 @@ fn desugar_monadic_block_implicit(
     }
 
     // Push all bind names into scope first.
+    // SPIKE (block-key destructuring): a `[a, b]: ma` bind step binds a
+    // synthetic name and destructures it inside the bind lambda.
+    let mut spike_counter = 0usize;
+    let spike_plans: Vec<Option<SpikeDestructure>> = decls
+        .iter()
+        .map(|d| spike_plan_destructure(d, desugarer, &mut spike_counter))
+        .collect::<Result<Vec<_>, CoreError>>()?;
     let bind_names: Vec<String> = decls
         .iter()
-        .map(extract_declaration_name)
+        .zip(spike_plans.iter())
+        .map(|(d, plan)| match plan {
+            Some(plan) => Ok(plan.synthetic.clone()),
+            None => extract_declaration_name(d),
+        })
         .collect::<Result<Vec<_>, CoreError>>()?;
+    let spike_names: Vec<String> = spike_plans
+        .iter()
+        .flatten()
+        .flat_map(|p| p.accessors.iter().map(|(n, _)| n.clone()))
+        .collect();
 
     if !bind_names.is_empty() {
-        desugarer.env_mut().push_keys(bind_names.iter().cloned());
+        desugarer
+            .env_mut()
+            .push_keys(bind_names.iter().cloned().chain(spike_names.iter().cloned()));
     }
+    // SPIKE: free vars of the destructured names, while in scope
+    let spike_fvs: std::collections::HashMap<String, String> = spike_names
+        .iter()
+        .map(|n| (n.clone(), desugarer.env().get(n).unwrap().clone()))
+        .collect();
 
     // Collect the bind var names while names are in scope.
     let bind_vars: Vec<String> = bind_names
@@ -1430,11 +1484,25 @@ fn desugar_monadic_block_implicit(
     // lambda-bound FreeVars (NOT closed over the Let's names).  The Block body
     // references the Let bindings via BoundVar(scope=0).  This way the Let
     // captures the lambda vars, and the Block reads from the Let.
-    let non_underscore: Vec<(String, String)> = bind_names
+    // SPIKE: a destructured name's return value is its accessor on the
+    // synthetic lambda parameter (not its let-bound name, which the
+    // return block's own let would capture).
+    let non_underscore: Vec<(String, RcExpr)> = bind_names
         .iter()
         .zip(bind_vars.iter())
+        .zip(spike_plans.iter())
+        .flat_map(|((name, fv), plan)| match plan {
+            Some(plan) => plan
+                .accessors
+                .iter()
+                .map(|(n, access)| {
+                    let v = RcExpr::from(Expr::Var(smid, Var::Free(fv.clone())));
+                    (n.clone(), spike_access(smid, v, access))
+                })
+                .collect::<Vec<_>>(),
+            None => vec![(name.clone(), core::var(smid, fv.clone()))],
+        })
         .filter(|(name, _)| name.as_str() != "_")
-        .map(|(name, fv)| (name.clone(), fv.clone()))
         .collect();
 
     let return_expr = if non_underscore.is_empty() {
@@ -1444,7 +1512,7 @@ fn desugar_monadic_block_implicit(
         // These must NOT be closed over the Let's own names.
         let let_bindings: Vec<CoreBinding<RcExpr>> = non_underscore
             .iter()
-            .map(|(name, fv)| CoreBinding::new(name.clone(), core::var(smid, fv.clone())))
+            .map(|(name, e)| CoreBinding::new(name.clone(), e.clone()))
             .collect();
 
         // Body: Block where each key reads from the Let (BoundVar scope=0).
@@ -1499,7 +1567,15 @@ fn desugar_monadic_block_implicit(
         }
     };
 
-    for ((_, value, decl_smid), bind_var) in name_value_pairs.into_iter().zip(bind_vars).rev() {
+    for (((_, value, decl_smid), bind_var), plan) in name_value_pairs
+        .into_iter()
+        .zip(bind_vars)
+        .zip(spike_plans.iter())
+        .rev()
+    {
+        if let Some(plan) = plan {
+            result = spike_wrap_destructure(decl_smid, plan, &bind_var, &spike_fvs, result);
+        }
         let lambda = core::lam(decl_smid, vec![bind_var], result);
         result = match spec {
             MonadSpec::Explicit { bind_name, .. } => {
@@ -3008,6 +3084,32 @@ impl Desugarable for rowan_ast::Block {
             }
         }
 
+        // SPIKE (block-key destructuring): plan each `[a, b]: e` or
+        // `{x y}: e` declaration as a hidden synthetic binding holding `e`
+        // plus one block key per bound name.
+        let mut spike_plans: Vec<Option<SpikeDestructure>> = Vec::new();
+        let mut spike_counter = 0usize;
+        for decl in self.declarations() {
+            spike_plans.push(spike_plan_destructure(
+                &decl,
+                desugarer,
+                &mut spike_counter,
+            )?);
+        }
+        let spike_keys: Vec<String> = spike_plans
+            .iter()
+            .flatten()
+            .flat_map(|p| {
+                std::iter::once(p.synthetic.clone())
+                    .chain(p.accessors.iter().map(|(n, _)| n.clone()))
+            })
+            .collect();
+        let spike_hidden: std::collections::HashSet<String> = spike_plans
+            .iter()
+            .flatten()
+            .map(|p| p.synthetic.clone())
+            .collect();
+
         // Collect declaration names for environment
         let keys: Vec<_> = self
             .declarations()
@@ -3041,15 +3143,19 @@ impl Desugarable for rowan_ast::Block {
                     None
                 }
             })
+            .chain(spike_keys)
             .collect();
 
         desugarer.env_mut().push_keys(keys);
 
         // Convert declarations to bindings
-        let bindings = self
-            .declarations()
-            .map(|decl| rowan_declaration_to_binding(&decl, desugarer))
-            .collect::<Result<Vec<_>, CoreError>>()?;
+        let mut bindings = Vec::new();
+        for (decl, plan) in self.declarations().zip(spike_plans.iter()) {
+            match plan {
+                None => bindings.push(rowan_declaration_to_binding(&decl, desugarer)?),
+                Some(plan) => bindings.extend(spike_destructure_bindings(&decl, plan, desugarer)?),
+            }
+        }
 
         // Create block body mapping names to variables.
         // Internal bindings (export: :internal) are excluded from the block-value
@@ -3057,6 +3163,7 @@ impl Desugarable for rowan_ast::Block {
         // They remain in the let scope so that sibling bindings can still use them.
         let body_elements: BlockMap<RcExpr> = bindings
             .iter()
+            .filter(|(name, _)| !spike_hidden.contains(name))
             .filter(|(_, expr)| !has_internal_export(expr))
             .map(|(name, expr)| (name.clone(), core::var(expr.smid(), name.clone())))
             .collect();
@@ -3098,6 +3205,166 @@ impl Desugarable for rowan_ast::Block {
     }
 }
 
+/// SPIKE (block-key destructuring): how one destructuring declaration binds.
+struct SpikeDestructure {
+    /// Hidden binding holding the declaration's value (`__d'N`)
+    synthetic: String,
+    /// `(name, accessor)`: each bound name and how to reach it from the value
+    accessors: Vec<(String, SpikeAccess)>,
+}
+
+enum SpikeAccess {
+    /// List element at an index: `HEAD(TAIL^i(v))`
+    Nth(usize),
+    /// List tail after n heads: `TAIL^n(v)`
+    Drop(usize),
+    /// Block field: `v.field`
+    Field(String),
+}
+
+/// SPIKE: plan a declaration whose head is a flat list or block pattern.
+/// Nested patterns are out of the spike's scope and are reported.
+fn spike_plan_destructure(
+    decl: &rowan_ast::Declaration,
+    desugarer: &mut Desugarer,
+    counter: &mut usize,
+) -> Result<Option<SpikeDestructure>, CoreError> {
+    let head = match decl.head() {
+        Some(h) => h,
+        None => return Ok(None),
+    };
+    let element = match head.destructure_pattern() {
+        Some(e) => e,
+        None => return Ok(None),
+    };
+    let range = head.syntax().text_range();
+    let bad = |desugarer: &mut Desugarer| {
+        CoreError::InvalidBlockPatternContent(desugarer.new_smid(text_range_to_span(range)))
+    };
+    let mut accessors = Vec::new();
+    match element {
+        rowan_ast::Element::List(list) => {
+            let (heads, tail) = match parse_list_pattern(&list, desugarer)? {
+                Some(p) => p,
+                None => return Err(bad(desugarer)),
+            };
+            let n = heads.len();
+            for (i, p) in heads.into_iter().enumerate() {
+                match p {
+                    ParamPattern::Simple(name) if name == "_" => {}
+                    ParamPattern::Simple(name) => accessors.push((name, SpikeAccess::Nth(i))),
+                    _ => return Err(bad(desugarer)),
+                }
+            }
+            if let Some(t) = tail {
+                if t != "_" {
+                    accessors.push((t, SpikeAccess::Drop(n)));
+                }
+            }
+        }
+        rowan_ast::Element::Block(block) => {
+            for (field, p) in parse_block_pattern(&block, desugarer)? {
+                match p {
+                    ParamPattern::Simple(name) => {
+                        accessors.push((name, SpikeAccess::Field(field)))
+                    }
+                    _ => return Err(bad(desugarer)),
+                }
+            }
+        }
+        _ => return Ok(None),
+    }
+    let synthetic = format!("__d'{}", *counter);
+    *counter += 1;
+    Ok(Some(SpikeDestructure {
+        synthetic,
+        accessors,
+    }))
+}
+
+/// SPIKE: wrap a bind lambda's body in the lets that destructure its
+/// synthetic parameter.
+fn spike_wrap_destructure(
+    smid: Smid,
+    plan: &SpikeDestructure,
+    synthetic_fv: &str,
+    fvs: &std::collections::HashMap<String, String>,
+    body: RcExpr,
+) -> RcExpr {
+    let bindings: Vec<(String, RcExpr)> = plan
+        .accessors
+        .iter()
+        .map(|(name, access)| {
+            let v = RcExpr::from(Expr::Var(smid, Var::Free(synthetic_fv.to_string())));
+            (fvs[name].clone(), spike_access(smid, v, access))
+        })
+        .collect();
+    RcExpr::from(Expr::Let(
+        smid,
+        close_let_scope(bindings, body),
+        LetType::DestructureListLet,
+    ))
+}
+
+fn spike_access(smid: Smid, v: RcExpr, access: &SpikeAccess) -> RcExpr {
+    match access {
+        SpikeAccess::Nth(i) => {
+            let mut e = v;
+            for _ in 0..*i {
+                e = core::app(smid, core::bif(smid, "TAIL"), vec![e]);
+            }
+            core::app(smid, core::bif(smid, "HEAD"), vec![e])
+        }
+        SpikeAccess::Drop(n) => {
+            let mut e = v;
+            for _ in 0..*n {
+                e = core::app(smid, core::bif(smid, "TAIL"), vec![e]);
+            }
+            e
+        }
+        SpikeAccess::Field(f) => RcExpr::from(Expr::Lookup(smid, v, f.clone(), None)),
+    }
+}
+
+/// SPIKE: the bindings for one destructuring declaration.
+fn spike_destructure_bindings(
+    decl: &rowan_ast::Declaration,
+    plan: &SpikeDestructure,
+    desugarer: &mut Desugarer,
+) -> Result<Vec<(String, RcExpr)>, CoreError> {
+    let span = text_range_to_span(decl.syntax().text_range());
+    let smid = desugarer.new_smid(span);
+    let body = decl
+        .body()
+        .and_then(|b| b.soup())
+        .ok_or_else(|| CoreError::InvalidEmbedding("missing declaration body".to_string(), smid))?
+        .desugar(desugarer)?;
+    let body = desugarer.varify(body);
+    let mut out = vec![(plan.synthetic.clone(), body)];
+    for (name, access) in &plan.accessors {
+        let v = core::var(smid, plan.synthetic.clone());
+        let expr = match access {
+            SpikeAccess::Nth(i) => {
+                let mut e = v;
+                for _ in 0..*i {
+                    e = core::app(smid, core::bif(smid, "TAIL"), vec![e]);
+                }
+                core::app(smid, core::bif(smid, "HEAD"), vec![e])
+            }
+            SpikeAccess::Drop(n) => {
+                let mut e = v;
+                for _ in 0..*n {
+                    e = core::app(smid, core::bif(smid, "TAIL"), vec![e]);
+                }
+                e
+            }
+            SpikeAccess::Field(f) => RcExpr::from(Expr::Lookup(smid, v, f.clone(), None)),
+        };
+        out.push((name.clone(), expr));
+    }
+    Ok(out)
+}
+
 /// Return true if the raw metadata soup of a `Unit` begins with a block-like
 /// element (`Block`, `BracketBlock`, or `ParenExpr`).
 ///
diff --git a/src/syntax/rowan/ast.rs b/src/syntax/rowan/ast.rs
index ddf12321..1dd07d80 100644
--- a/src/syntax/rowan/ast.rs
+++ b/src/syntax/rowan/ast.rs
@@ -870,6 +870,23 @@ fn classify_operator(pe: ParenExpr) -> DeclarationKind {
 }
 
 impl DeclarationHead {
+    /// SPIKE (block-key destructuring): the head's single list or block
+    /// pattern, if the head is `[a, b]` or `{x y}`.
+    pub fn destructure_pattern(&self) -> Option<Element> {
+        let items: Vec<_> = self
+            .syntax()
+            .children()
+            .filter(|e| e.kind() != SyntaxKind::COMMENT && e.kind() != SyntaxKind::WHITESPACE)
+            .collect();
+        if items.len() != 1 {
+            return None;
+        }
+        match Element::cast(items[0].clone()) {
+            Some(e @ Element::List(_)) | Some(e @ Element::Block(_)) => Some(e),
+            _ => None,
+        }
+    }
+
     /// Classify a DeclarationHead into a DeclarationKind
     pub fn classify_declaration(&self) -> DeclarationKind {
         let items: Vec<_> = self
diff --git a/src/syntax/rowan/parse.rs b/src/syntax/rowan/parse.rs
index 66951a75..522cdc07 100644
--- a/src/syntax/rowan/parse.rs
+++ b/src/syntax/rowan/parse.rs
@@ -1692,7 +1692,11 @@ impl BlockEventSink {
                 }
                 ParseEvent::StartNode(PAREN_EXPR)
                 | ParseEvent::StartNode(NAME)
-                | ParseEvent::StartNode(BRACKET_EXPR) => {
+                | ParseEvent::StartNode(BRACKET_EXPR)
+                // SPIKE (block-key destructuring): a list or block
+                // pattern may head a declaration: `[k, v]: e`, `{x y}: e`
+                | ParseEvent::StartNode(LIST)
+                | ParseEvent::StartNode(BLOCK) => {
                     break;
                 }
                 ParseEvent::StartNode(ARG_TUPLE) => {
diff --git a/src/syntax/rowan/validate.rs b/src/syntax/rowan/validate.rs
index eb8f2316..c6b657b9 100644
--- a/src/syntax/rowan/validate.rs
+++ b/src/syntax/rowan/validate.rs
@@ -263,9 +263,12 @@ impl Validatable for DeclarationMetadata {
 
 impl Validatable for DeclarationHead {
     fn validate(&self, errors: &mut Vec<ParseError>) {
-        let mut dk = self.classify_declaration();
-        if let DeclarationKind::MalformedHead(ref mut es) = dk {
-            errors.append(es);
+        // SPIKE: a destructuring head is validated by the desugarer
+        if self.destructure_pattern().is_none() {
+            let mut dk = self.classify_declaration();
+            if let DeclarationKind::MalformedHead(ref mut es) = dk {
+                errors.append(es);
+            }
         }
 
         support::no_error_children(self.syntax(), errors);
```

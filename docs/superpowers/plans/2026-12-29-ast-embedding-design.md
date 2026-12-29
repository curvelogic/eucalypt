# The AST embedding: design

- **Status:** Agreed 2026-12-29: the owner accepted every recommendation in §9.
  To be built in 0.18
- **Date:** 2026-12-29
- **Bead:** eu-xind0.16. Decisions: §9
- **Background:** ROADMAP, *EC-embed*; `docs/development/embed-format.md`

"[ran]" marks what was run, on `f66dd281`. The format was tried with a
throwaway reader and writer, which are not part of this change (§8).

## 1. Summary

The AST embedding is a syntax tree written as ordinary eucalypt data. A
program can then build source code, or take source code apart.

- **A tree is made of tagged lists,** as in the core embedding: `x + 1` is
  `[:a-soup, [:a-name, "x"], [:a-op, "+"], [:a-lit, 1]]`.
- **A new format, `code`, converts both ways.** `code@lib.eu` and
  `parse-as(:code, text)` give the tree of some source. `-x code` and
  `render-as(:code, tree)` write a tree as source, laid out by `eu fmt`.
- **`` ` { quote: :ast } ``** on a declaration makes its value the tree of its
  body.
- **Program meaning survives a round trip.** Comments and layout do not.

Today none of this works: `eu dump ast --embed` says that it is not supported
yet, `quote:` is ignored and `code@` is an unknown format [ran].

## 2. The format

**Every node is a list that starts with its tag.** Nothing else is a node, so
`"x"` where an expression belongs is an error, not a guess between a name and
a string. A reader, writer or macro can always look at the first item.

The source comments in `src/syntax/rowan/ast.rs` already sketch `a-*` tags.
Nothing has ever read or written them. This design keeps their approach and
drops the layers that carry no meaning: `[:a-lit [:a-num 42]]` becomes
`[:a-lit, 42]`. In the tables, *e* is any expression and `…` means any number.

### Expressions

| Node | Source |
|------|--------|
| `[:a-lit, value]` | a literal: `42`, `"text"`, `:sym` |
| `[:a-name, "x"]` | a name, quoted when written if it has to be: `x`, `'a b'` |
| `[:a-op, "+"]` | an operator |
| `[:a-soup, e, …]` | items in a row, precedence not yet applied: `x + 1` |
| `[:a-paren, e]` | `(e)` |
| `[:a-args, e, …]` | the arguments of the item before: `(1, 2)` in `f(1, 2)`. `f[1, 2]` is the same as `f([1, 2])`: one argument, an `a-list` |
| `[:a-list, e, …]` | `[1, 2]` |
| `[:a-block, item, …]` | `{ … }`; the items are below |
| `[:a-string, part, …]` | a string with interpolation; a part is a string or an `a-interp` |
| `[:a-interp, target, "%d"]` | `{x:%d}`; the target is a name, a dotted lookup (`a-soup`), a number for `{0}`, or `null` for `{}`; the format is optional |
| `[:a-time, "2026-12-29"]` | `t"2026-12-29"` |
| `[:a-type, "number → string"]` | `s"number → string"` |
| `[:a-bracket, "⟦", e]` | `⟦ e ⟧` |
| `[:a-bracket-block, "⌈", item, …]` | `⌈ x: a  y: b ⌉` |

### Units, blocks and declarations

| Node | Source |
|------|--------|
| `[:a-unit, item, …]` | a whole file |
| `[:a-meta, e]` | metadata of the unit or block: its first item, if there |
| `[:a-decl, head, e]` | `head: e` |
| `[:a-decl, head, e, meta]` | the same, with `` ` meta `` before it |
| `[:a-comment, "text"]` | `# text` on its own line; for writing only (§4) |

| Head | Source |
|------|--------|
| `[:a-decl-prop, "x"]` | `x:` |
| `[:a-decl-func, "f", p, …]` | `f(p, …):` |
| `[:a-decl-binary, "x", "+", "y"]` | `(x + y):` |
| `[:a-decl-prefix, "!", "x"]`, `[:a-decl-postfix, "x", "!"]` | `(! x):`, `(x !):` |
| `[:a-decl-nullary, "∅"]` | `(∅):` |
| `[:a-decl-bracket, "⟦", p]` | `⟦ p ⟧:`; *p* is `[:a-block]` for a monadic bracket |

### Parameter patterns

A parameter *p* is an `a-name`, an `a-list` of patterns, or one of:

| Node | Source |
|------|--------|
| `[:a-cons-pattern, p, …, tail]` | `[h : t]` |
| `[:a-block-pattern, field, …]` | `{x, y: b}` |
| `[:a-field, "x"]`, `[:a-field, "y", p]` | one field, with its own name or a pattern |

Block patterns need their own tags. To the parser, `{k: a, m}` is a block with
left-over content, and a version of the trial that read it as a block lost `m`
without any error [ran].

### Two rules for the writer

- **Parentheses go in where they are needed.** An `a-soup` inside an `a-soup`
  is written in parentheses, so a program that puts `w + 1` into `_ * h` gets
  `(w + 1) * h`. Nobody building a tree has to think about precedence.
- **`a-lit` takes any data,** lists and blocks included, and writes what
  `-x eu` would. A program can put a whole table into generated source without
  building its tree. A tree that was read has only single values in `a-lit`.

## 3. Worked example

This file [ran]:

```eu,notest
{ title: "Services" }

# Ports are offset by service
` "The port of service `n`"
port(n): 8000 + n * 10

api: { url: "http://localhost:{p}/v1" p: port(2) tags: [:web, "x"] }
```

is this tree:

```eu,notest
[:a-unit,
 [:a-meta, [:a-block, [:a-decl, [:a-decl-prop, "title"], [:a-lit, "Services"]]]],
 [:a-decl,
  [:a-decl-func, "port", [:a-name, "n"]],
  [:a-soup, [:a-lit, 8000], [:a-op, "+"], [:a-name, "n"], [:a-op, "*"], [:a-lit, 10]],
  [:a-lit, "The port of service `n`"]],
 [:a-decl,
  [:a-decl-prop, "api"],
  [:a-block,
   [:a-decl,
    [:a-decl-prop, "url"],
    [:a-string, "http://localhost:", [:a-interp, [:a-name, "p"]], "/v1"]],
   [:a-decl, [:a-decl-prop, "p"], [:a-soup, [:a-name, "port"], [:a-args, [:a-lit, 2]]]],
   [:a-decl, [:a-decl-prop, "tags"], [:a-list, [:a-lit, :web], [:a-lit, "x"]]]]]]
```

and is written back as the same file, without the comment and with commas in
the last block.

**Source from data.** This program builds a function for each service [ran]:

```eu,notest
services: { api: { port: 8080 path: "/v1" } web: { port: 80 path: "/" } }

accessor[k, v]: [:a-decl,
  [:a-decl-func, "{k}-url", [:a-name, "host"]],
  [:a-string, "http://", [:a-interp, [:a-name, "host"]], ":{v.port}{v.path}"],
  [:a-lit, "The address of `{k}` on `host`"]]

` :target
code: [:a-unit, [:a-comment, "Generated from services.yaml: do not edit"]]
  ++ (services elements map(accessor))
  ++ [[:a-decl, [:a-decl-prop, "table"], [:a-lit, services]]]
```

`eu gen.eu -t code -x code` would write:

```eu,notest
# Generated from services.yaml: do not edit

` "The address of `api` on `host`"
api-url(host): "http://{host}:8080/v1"

` "The address of `web` on `host`"
web-url(host): "http://{host}:80/"

table: {
  api: { port: 8080, path: "/v1" }
  web: { port: 80, path: "/" }
}
```

## 4. What survives a round trip

| Kept | Lost |
|------|------|
| Every name, operator, value, parenthesis and declaration, in order | Spacing and line breaks: the writer uses the `eu fmt --reformat` layout |
| Metadata, and so documentation and types | `#` comments, when reading |
| Which names are quoted, if they need it | The kind of string: `r"a\b"` comes back as `c"a\\b"` |
| `'+'` and `+` as different nodes | `f[x]` against `f([x])`, and `1.50` against `1.5` |

- **Comments.** A program that walks a tree would have to skip comment nodes
  everywhere, so reading leaves them out. Writing accepts `a-comment` between
  declarations, because generated files need a header.
- **Source locations** are left out of the first version. There is a place for
  them: a value carries its own metadata through lists and functions, and `=`
  ignores it [ran]. A later version can put `{ line: 3 }` on each node without
  breaking any program.

## 5. Reading and writing

| To | Write |
|----|-------|
| read a file as a tree | `lib=code@lib.eu`, as an input or in `import:` |
| read some text | `"x + 1" parse-as(:code)` |
| write a program's result as source | `eu gen.eu -x code` |
| write source to a string | `tree render-as(:code)` |
| look at the tree of a file | `eu dump ast --embed lib.eu`, or `eu code@lib.eu -x eu` |

`code` joins the formats that these commands already take, and reading it runs
nothing, as with any other data. An import needs its name (`lib=`), because a
tree is a list, and a list imported without a name is dropped today [ran].
`eu dump ast --embed` writes the trees of the files named and not of the
prelude, whose tree is 620 kB [ran].

**A file is always a unit; text is an expression if it can be.** The parser
accepts `x + 1` as a unit too, one with metadata and no declarations, so
`parse-as(:code)` tries an expression first:

| Text | Tree |
|------|------|
| `x + 1` | an `a-soup` |
| `{ a: 1 }` | an `a-block` |
| `a: 1` | an `a-unit`, as it is not an expression |
| nothing, or only comments | `[:a-unit]` |

So text that holds only a unit's metadata is read as that expression. A program
that needs a unit in every case can read a file with `code@`. If the text is
neither, the error is the one for a unit.

**The result is checked before it is written.** The writer parses its own
output and compares the trees, as `eu fmt` does, allowing for the two rules in
§2 and for comments. A fault in the writer, or a name that cannot be written,
is an error and never wrong source.

**No `parse-embed: :AST` in the first version.** `parse-embed: :CORE` reads
tagged lists from the text of the file. It cannot see a value that a program
computes: `x: mk`, where `mk` holds a core list, is refused as "not a list"
[ran]. For core that is still useful, as there is no other way to write core.
A syntax tree typed out by hand is only a longer way to write source. What
matters is trees that a program computes, which `-x code` serves.

### Beside the other formats

- **Core embedding (`c-*`):** the program after desugaring, with names
  resolved. It stays as it is, and stays the base for macros in ROADMAP. The
  AST embedding is the program as written.
- **`-x eu`:** writes a value as source, and has no way to write a function or
  an operator. It equals `-x code` of `[:a-lit, value]`, and both will use the
  same code. `-x eu` of a tree prints the lists of the tree.
- **`eu fmt`:** gives `-x code` its layout. It keeps comments, so it stays the
  tool for reformatting a file.

## 6. Quoting

```eu,notest
` { quote: :ast }
area: (w + 1) * h
```

`area` is the tree of `(w + 1) * h`. The names in it are not looked up and
the type checker does not check inside it. This is the reverse of
`embedding: :core`, which says that a body is written as an embedding.

It is metadata, so the parser, formatter and editors need no change. A string
with `parse-as(:code)` would also do, but its braces must be doubled, editors
treat it as text, and an error in it shows up only when the program runs.

**Only a declaration without parameters can be quoted at first.** On a
function, `quote:` is an error that says it is not supported yet. That keeps
the obvious next step free: the parameters become holes, so with

```eu,notest
` { quote: :ast }
double(e): e * 2
```

`double(tree)` would be the tree of `tree * 2`. That needs rules for a hole
under a declaration of the same name, or in a string, so it is left out.

## 7. Errors

- **Source that does not parse** gives the usual error, at its place in the
  file, for `code@`, `quote:` and `parse-as` alike.
- **Source that the format cannot hold** is an error too. The reader refuses
  any syntax node that it doesn't know, and never skips one.
- **A malformed tree** is a value, which may have been built anywhere, so
  there is often no line to point at. The error gives the path instead, and
  `render-as` also marks the call:

  ```text
  error: this is not a syntax tree: expected an expression, found the string "x"
    = at declaration 'port' > body > item 3 of a-soup
    = help: a name is written [:a-name, "x"], and a string [:a-lit, "x"]
  ```

- **An unknown tag, or the wrong number of items,** is an error that names the
  tag. Nothing is ignored, so an extra item can be given a meaning later.

## 8. Checks, stability and macros

**What the trial showed** [ran]. The throwaway reader and writer were run over
all 1,237 `.eu` files in the repository.

- 39 do not parse. Of the other 1,198, 1,194 came back as the same tree. The
  remaining 4 are tests of errors, and hold syntax that is wrong on purpose.
- The rewritten top-level harness programs were then run with `eu test`: 220 of
  222 pass. The other two behave the same before they are rewritten: one fails
  here, and one takes over the 20 seconds allowed.
- **Comparing trees is not enough.** The first version of the trial passed that
  comparison and still broke three programs, by losing the fields in §2. So the
  tests must also run the programs.
- A tree is about three times the size of its source.

**Tests to build:** the round trip over the harness programs, and a run of the
rewritten programs, in the conformance suite; a property test over generated
trees; and one error fixture for each error in §7.

**Stability.** The tables in §2 move to `docs/development/embed-format.md`, at
the *Experimental* tier at first. New syntax adds tags, or allows a node in a
new place, and existing nodes keep their meaning. Two known cases fit:
destructuring declarations (eu-jnam) allow a pattern as the head of an
`a-decl`, and explicit lambdas (eu-r94dv) add one tag.

**Macros stay deferred.** This is what they would need, and the format leaves
room for each:

| Need | Room for it |
|------|-------------|
| Run a function on trees while compiling, and compile the result | A tree is plain data, and becomes source text the compiler already reads |
| Keep a macro's own names apart from its caller's | Marks in the metadata of a name node |
| Point an error at the code that called the macro | Locations in the metadata of any node |
| Templates with holes | `quote:` on a function (§6) |

## 9. Decisions

The owner accepted all five recommendations on 2026-12-29.

1. **The format in §2:** tagged lists, with a tag on every node.
   *Recommended: yes.* The alternatives are bare values for literals (`42` for
   `[:a-lit, 42]`), which is shorter but turns a forgotten tag into a string,
   and blocks (`{ tag: :name, name: "x" }`), which are longer and unlike the
   other embeddings.
2. **One new format, `code`, for reading and writing (§5),** and no
   `parse-embed: :AST` in the first version. `parse-as(:code)` reads text as an
   expression if it can, and as a unit if not. *Recommended: yes.* The
   alternative for text is two formats, one for each.
3. **Comments, spacing and locations are lost on reading (§4).**
   *Recommended: yes.* Locations can be added later without breaking anything.
   Keeping comments later would add nodes that programs must skip.
4. **Quoting with `` ` { quote: :ast } ``,** on declarations without
   parameters (§6). *Recommended: yes.* The alternative is no quoting at first,
   only `code@` and `parse-as(:code)`.
5. **When to build it.** *Recommended: 0.18.* Nothing in 0.17 needs it, and
   destructuring in 0.17 changes the declaration heads that it has to read.

## 10. Building it

Three beads for 0.18, in this order, each a PR:

1. **Write trees:** `-x code` and `render-as(:code, …)`, the errors in §7, and
   the format reference. The writer checks its output by reading it back, so
   this builds the reader too, inside `eu` only. It fills in the stubs in
   `src/syntax/export/embed.rs` and `pretty.rs`.
2. **Let programs read trees:** `code@`, `parse-as(:code, …)` and
   `eu dump ast --embed`, the conformance tests, and a guide page with the
   examples in §3.
3. **`quote: :ast`** on a declaration.

Steps 2 and 3 are what eu-qvk (*Quote-embed inputs*) asks for, so it closes
with them.

Left out of the first version, with no bead until someone needs them: holes in
quoted functions, locations on nodes, comments when reading,
`parse-embed: :AST`, helper functions for building trees, and macros.

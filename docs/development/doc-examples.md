# Examples in the documentation

`scripts/test-doc-examples.py` runs the examples in every page under
`docs/`, and CI fails if one is wrong. It leaves out `docs/superpowers/`,
and the prelude supplements, which it reads in the pages generated from
them. Run it on the pages you change:

```sh
python3 scripts/test-doc-examples.py docs/guide/lenses.md
```

`scripts/doc-examples-test.py` tests the script itself.

## Which fence to use

Every block needs a fence name. The script knows these:

| Fence | What the script does |
|---|---|
| `eu` | Runs it. It must succeed, without warnings |
| `sh` | Runs it, if every command in it is `eu`, `echo`, `printf` or `cat`; otherwise skips it, as it does one with backticks, `$'…'`, `${…}` or a here-document |
| `console` | Runs each line that starts with `$ `, and compares what follows it, messages included |
| `yaml`, `json`, `toml`, `edn`, `html` | Compares it with the output of the example above it |
| `csv`, `xml`, `jsonl` | A file for another example to read |
| `text` | Compares it with the text output, or with the messages of an example marked `fails` or `warns`. With no example above it, it is not checked |
| `rust`, `js`, `elisp`, `lua`, `markdown` | Not checked |

A data or `text` block belongs to the last `eu` or `sh` block above it, as
long as no heading comes between them. An example may have several, in
different formats. The comparison is exact, layout and quotes included,
except for a leading `---`. A line of `...` stands for any lines at all.

## Showing a value

Put `# =>` after a declaration or an expression, on the same line or the
next. The value is written in eucalypt, and compared with `=`:

```eu
scores: [82, 95, 78]
scores count     # => 3
best: scores max-of  # => 95
```

Expressions may stand among declarations like this only in the
documentation. In a file, `scores count` would be read as part of the
declaration before it, so the script evaluates each by itself.

## Options

Options follow the fence name, separated by commas and without spaces:

| Option | Meaning |
|---|---|
| `fails` | The example must fail |
| `warns` | The example must print a warning |
| `seed=42` | Run with `--seed 42` |
| `io` | Run with `--allow-io` |
| `continues` | The names in the `eu` block above are available |
| `file=data.yaml` | Save the block, so that later examples can read it |
| `notest` | Don't run it: a reason must stand above it |

## Comments

These do not appear in the book.

A reason for a block that cannot run stands directly above it:

```markdown
<!-- notest: needs an AWS account -->
```

Definitions that the examples need, but the page need not show, last until
the next such comment, or until `<!-- doctest setup none -->`:

```markdown
<!-- doctest setup
{ import: "lens.eu" }
config: { port: 8080 }
-->
```

A file that the page need not show:

```markdown
<!-- doctest file=data.yaml
port: 8080
-->
```

An example that fails because eucalypt is wrong is a bug to report, not an
example to rewrite.

## Pages not yet converted

An `eu` block with a declaration must run on these pages (or fail, if it is
marked `fails`), unless it is marked `notest`. Every block and comment must
be closed. Nothing else is enforced. `--problems` shows what is left to do.
Take a page off the list when it has none; the script says when. Don't add
to the list.

- `docs/appendices/cheat-sheet.md`
- `docs/appendices/syntax-gotchas.md`
- `docs/architecture.md`
- `docs/development/debugging.md`
- `docs/development/embed-format.md`
- `docs/development/gc-implementation.md`
- `docs/development/gc-verification-spec.md`
- `docs/development/gradual-typing-spec.md`
- `docs/development/type-alias-shorthand-spec.md`
- `docs/development/type-system-evolution.md`
- `docs/development/unified-streams-spec.md`
- `docs/eucalypt-style.md`
- `docs/faq.md`
- `docs/guide/advanced-topics.md`
- `docs/guide/advent-of-code.md`
- `docs/guide/anaphora.md`
- `docs/guide/block-manipulation.md`
- `docs/guide/blocks-and-declarations.md`
- `docs/guide/command-line.md`
- `docs/guide/contracts.md`
- `docs/guide/date-time-random.md`
- `docs/guide/expressions-and-pipelines.md`
- `docs/guide/functions-and-combinators.md`
- `docs/guide/imports-and-modules.md`
- `docs/guide/io.md`
- `docs/guide/lenses.md`
- `docs/guide/lists-and-transformations.md`
- `docs/guide/monads.md`
- `docs/guide/navigating-nested-data.md`
- `docs/guide/operators.md`
- `docs/guide/parallelism.md`
- `docs/guide/state-monad.md`
- `docs/guide/string-interpolation.md`
- `docs/guide/testing.md`
- `docs/guide/type-checking.md`
- `docs/guide/wasm.md`
- `docs/guide/working-with-data.md`
- `docs/guide/yaml-embedding.md`
- `docs/reference/agent-reference.md`
- `docs/reference/cli.md`
- `docs/reference/error-codes.md`
- `docs/reference/error-messages.md`
- `docs/reference/export-formats.md`
- `docs/reference/import-formats.md`
- `docs/reference/operators-and-identifiers.md`
- `docs/reference/prelude/blocks.md`
- `docs/reference/prelude/random.md`
- `docs/reference/syntax.md`
- `docs/welcome/by-example.md`
- `docs/welcome/index.md`
- `docs/welcome/quick-start.md`

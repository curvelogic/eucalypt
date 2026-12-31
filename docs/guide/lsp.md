# Language Server Protocol (LSP) Support

<!-- description: Editor setup, diagnostics, hover, completion, go-to-definition, inlay hints, and code actions provided by `eu lsp` -->

Eucalypt includes a built-in LSP server for editor integration.
Start it with `eu lsp`.

## Editor Setup

### Emacs (eglot)

Add to your eucalypt-mode configuration:

```elisp
(add-to-list 'eglot-server-programs '(eucalypt-mode "eu" "lsp"))
```

### VS Code

Install the eucalypt VS Code extension, which configures the
language server automatically.

## Features

### Diagnostics

- Parse errors appear as you type
- Type warnings from `eu check` appear after a short debounce
  (300ms after the last keystroke)
- Pipeline errors (e.g. invalid monad spec) surface as warnings
  with source locations
- A file is checked against the files it imports as they are in the
  editor, saved or not, and again when one of them changes or is saved,
  directly or through another import

Opening a file loads its imports, but does not fetch a
[git import](../reference/import-formats.md#git-imports) from its
repository. If one is not in the cache, a diagnostic says so: run
`eu check` on the file to fetch it.

### Hover

- Declaration names show documentation and type annotations
- Prelude functions show their type signatures
- Monad tags (`:for`, `:io`) show monad description and binding
  type
- Bracket pair delimiters show pair name, mode, and documentation

### Completion

- Names from the current file, prelude, and imported files
- Monad tag completion after `{ :`
- Dotted access completion (e.g. `str.` offers string functions)

### Go-to-definition

- Jump to what a name refers to where it is written: the nearest
  declaration, parameter, part of a pattern, or field of a block that is
  written out, also from an interpolation such as `"{x}"`
- Jump into imported files, and from `lib` to the import that names it
  (`"lib=lib.eu"`)
- Jump to a type alias from a type string
- Jump to prelude source (via temp file)
- Jump to bracket pair definitions from bracket delimiters

### Inlay Hints

- Monadic block binding types (e.g. `x: number` for
  `{ :for x: [1,2,3] }`)
- Operator fixity on operator declarations
- Parameter names at multi-argument call sites; a destructured
  parameter is labelled with its pattern (e.g. `[i, j]:`)

### Code Actions

- **Wrap as namespace** — turn `x: 1` into `x: { value: 1 }`, and the
  uses of `x` in the file into `x.value`. Its metadata stays on `x`
- **Wrap selection into namespace** — put the selected declarations in a
  new namespace, and its name before their uses in the rest of the file
- **Promote metadata** — expand shortcut form to block
  (e.g. `` ` "doc" `` → `` ` { doc: "doc" } ``)
- **Demote metadata** — collapse single-field block to shortcut
- **Add metadata field** — add type, doc, target, export, monad,
  format, or type-def metadata, where the declaration does not have it
- **Let-block toggle** — convert between `{ x: 1 }` and
  `{ :let x: 1 }`, for a block that means the same either way: each
  field uses only the ones before it, and none is a function or has
  metadata of its own
- **Qualify name** — suggest `str.letters` for `letters`, if nothing
  defines `letters`
- **Replace a deprecated name** — with the one its `replaced-by:` gives

The two that wrap change the same places that references finds. They are
not offered where a use cannot be told from another name.

### Other

- Document symbols (outline)
- Folding ranges
- Semantic tokens (syntax highlighting)
- Document highlight (matching bracket pairs)
- Find references, within one file: the uses of the same declaration or
  parameter, and not other names that are spelt the same
- Rename symbol, within one file. It changes the same places that
  references finds. A rename that could change what a name refers to, or
  miss a use, is refused with the reason: for example, when `x` in
  `p.(x + 1)` might be a field of the parameter `p`, or when the new name
  is a parameter where the old one is used. The same goes for `x` in
  `io.(x + 1)`, and after any other name whose fields are not all written
  out in one block. Only the names in the
  file itself are looked at. It does not see a use in another file that
  imports this one, a field that a library function reads by its name, or
  that a block is compared or merged with one that has the same field
- Selection range
- Formatting

## Architecture

The LSP server uses a two-tier architecture:

1. **AST-level** (immediate): parse errors, completion, hover,
   semantic tokens — works on every keystroke, even on broken
   input
2. **Pipeline-level** (debounced): type checking, import
   resolution, monadic binding types — runs the full
   desugarer/type checker pipeline after 300ms of no changes
